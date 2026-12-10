package skotare.core

import cats.effect.*
import sbirds.net.NetGuard
import sbirds.net.NetGuard.{Policy, Rejected}
import skotare.shared.*

import com.comcast.ip4s.IpAddress
import fs2.io.net.Network
import org.http4s.*
import org.http4s.client.Client
import org.http4s.ember.client.EmberClientBuilder
import org.typelevel.ci.*
import scodec.bits.ByteVector

import java.net.{InetAddress, InetSocketAddress, Socket, URI}
import java.nio.charset.StandardCharsets.UTF_8
import java.security.cert.X509Certificate
import java.time.{Duration as JDuration, Instant}
import javax.net.ssl.{SSLContext, SSLSocket}
import java.util.Hashtable
import javax.naming.directory.InitialDirContext
import scala.concurrent.duration.*
import scala.jdk.CollectionConverters.*
import scala.util.Try

/** 1回の確認の結果. latencyMs は応答までの時間（取れなければ None）. */
final case class ProbeResult(ok: Boolean, latencyMs: Option[Int], message: String)

/**
 * 監視の確かめ方（HTTP(S)・TCP・DNS・PING）. どれも timeout を超えたら失敗にする.
 * 宛先はつなぐ前に policy で確かめる（sbirds.net.NetGuard. 既定は外のアドレスだけ.
 * 内部のアドレスは、管理者が PROBE_ALLOW_INTERNAL で許したホスト・範囲だけ）.
 * どの種類も、名前は1回だけ引いて確かめ、確かめたアドレスにそのままつなぐ（DNS の再束縛で内部へ向けさせない）.
 * HTTP はリダイレクトのたびに行き先を確かめる. DNS は、ノードのリゾルバーで内部の名前の中身を読ませない.
 */
object Probe {

  val UserAgent = "skotare/1.0 (uptime monitor)"

  /** 本文はこの大きさまで読んで確かめる. */
  val MaxBody = 1024 * 1024

  /** 正規表現で照らし合わせる本文の上限と、照合にかけてよい時間（破滅的なバックトラックでスレッドを占めないように）. */
  val MaxRegexBody = 64 * 1024
  val RegexBudget: FiniteDuration = 500.millis

  /**
   * basic は BASIC 認証の (ユーザー名, パスワード)（HTTP のときだけ使う）. 復号したパスワードを渡す
   * （暗号化したまま保存しているので、復号は呼ぶ側で行う）.
   */
  def run(kind: String,
          cfg: MonitorConfig,
          timeout: FiniteDuration,
          policy: Policy = Policy.publicOnly,
          basic: Option[(String, String)] = None,
          lookup: Lookup = systemLookup): IO[ProbeResult] = {
    val io = kind match {
      case Kind.Http => http(cfg, timeout, policy, basic, lookup)
      case Kind.Tcp => tcp(cfg.host, cfg.port, timeout, policy, lookup)
      case Kind.Dns => dns(cfg, timeout, policy, lookup)
      case Kind.Ping => ping(cfg.host, timeout, policy, lookup)
      case k => IO.pure(ProbeResult(false, None, s"未対応の種類: $k"))
    }
    // 各方式の時間切れに加えて、全体にも上限を付ける（固まったままにしない）
    io.timeoutTo(timeout + 2.seconds, IO.pure(ProbeResult(false, None, s"${timeout.toMillis}ms 以内に応答がありません")))
      .handleError(e => ProbeResult(false, None, describe(e)))
  }

  /** 例外を、画面に出す短い説明にする. */
  def describe(e: Throwable): String = e match {
    case Rejected.Internal(h) => s"内部のアドレス（$h）は監視できません（管理者が PROBE_ALLOW_INTERNAL で許したホストだけ監視できます）"
    case r: Rejected => r.message
    case _: TooManyRedirects => s"リダイレクトが多すぎます（${MaxRedirects}回まで）"
    case _: java.util.concurrent.TimeoutException | _: java.net.SocketTimeoutException => "時間内に応答がありません"
    case _: java.net.UnknownHostException => s"ホストが見つかりません（${e.getMessage}）"
    case _: java.net.ConnectException => s"接続できません（${Option(e.getMessage).getOrElse("接続を拒否されました")}）"
    case _: javax.net.ssl.SSLException => s"TLS のエラー: ${e.getMessage}"
    case _: javax.naming.NameNotFoundException => "名前が見つかりません（NXDOMAIN）"
    case _ => Option(
        e.getMessage
      ).filter(_.nonEmpty).map(m => s"${e.getClass.getSimpleName}: $m").getOrElse(e.getClass.getSimpleName)
  }

  private def elapsed(start: Long): Int = ((System.nanoTime() - start) / 1000000L).toInt

  // ------------------------------------------------------------------ 宛先の確認

  /** 名前を引く（テストでは差し替える. 既定はシステムのリゾルバー）. */
  type Lookup = String => IO[List[InetAddress]]

  val systemLookup: Lookup = h => IO.blocking(InetAddress.getAllByName(h).toList)

  private def bare(host: String): String = host.stripPrefix("[").stripSuffix("]").toLowerCase

  /**
   * 名前を1回だけ引いて policy で確かめ、つないでよいアドレスを返す（だめなら Rejected で失敗）.
   * つなぐときは、このアドレスにそのままつなぐ（名前を引き直すと、確かめた後に向き先を変えられる. DNS の再束縛）.
   */
  private def target(host: String, policy: Policy, lookup: Lookup): IO[InetAddress] =
    lookup(bare(host)).attempt.flatMap {
      case Left(_) => IO.raiseError(Rejected.Unresolvable(host))
      case Right(as) => IO.fromEither(NetGuard.pick(host, as, policy))
    }

  // ------------------------------------------------------------------ HTTP(S)

  /** たどるリダイレクトの回数の上限. */
  val MaxRedirects = 5

  private final class TooManyRedirects extends RuntimeException("too many redirects", null, false, false)

  /** リダイレクトでほかのオリジンへ移ったときにも送るヘッダー（認証の値・Cookie などは送らない）. */
  val CrossOriginHeaders: Set[String] =
    Set("accept", "accept-language", "cache-control", "pragma", "content-type", "user-agent")

  /** 応答のヘッダーの大きさの上限（バイト）. */
  private val MaxResponseHeader = 64 * 1024

  /**
   * ip にだけつなぐ HTTP クライアント（1回の要求ごとに作る. つなぎ直しても名前を引き直さない. TLS の検証と SNI は URL のホスト名で行う）.
   * リダイレクトは自分でたどり、送り直しもしない（監視の結果をそのまま見るため）.
   */
  private def pinned(ip: InetAddress, timeout: FiniteDuration): Resource[IO, Client[IO]] = {
    given org.typelevel.log4cats.LoggerFactory[IO] = org.typelevel.log4cats.noop.NoOpFactory[IO]
    val base = Network[IO]
    def build(using Network[IO]) =
      EmberClientBuilder.default[IO].withTimeout(timeout).withMaxResponseHeaderSize(MaxResponseHeader)
        .withRetryPolicy((_, _, _) => None).build
    build(using new fs2.io.net.PinnedNetwork(base, _ => IO.pure(IpAddress.fromInetAddress(ip))))
  }

  /**
   * リダイレクトの行き先（たどらないときは None）. https から http へはたどらない.
   * 301・302 の POST と 303 は GET にして本文を送らない. 307・308 は同じメソッドと本文.
   */
  private def redirect(from: URI, method: String, code: Int, location: Option[String]): Option[(URI, String)] =
    Option.when(Set(301, 302, 303, 307, 308).contains(code))(()).flatMap(_ => location)
      .flatMap(l => Try(from.resolve(l.trim)).toOption).filter(to =>
        Option(to.getScheme).map(_.toLowerCase).exists(s =>
          s == "https" || (s == "http" && from.getScheme.equalsIgnoreCase("http"))
        )
      ).map { to =>
        val m = code match {
          case 301 | 302 if method == "POST" => "GET"
          case 303 if method != "HEAD" => "GET"
          case _ => method
        }
        to -> m
      }

  /** オリジン（スキーム・ホスト・ポート）. ポートを省いたときは、スキームの既定のポートにする. */
  def origin(uri: URI): Option[(String, String, Int)] =
    (Option(uri.getScheme).map(_.toLowerCase), Option(uri.getHost).map(_.toLowerCase)) match {
      case (Some(s), Some(h)) =>
        Some((s, h, if uri.getPort >= 0 then uri.getPort else if s == "https" then 443 else 80))
      case _ => None
    }

  /** BASIC 認証の Authorization ヘッダーの値（ユーザー名とパスワードは UTF-8. RFC 7617）. */
  def basicHeader(user: String, password: String): String =
    "Basic " + java.util.Base64.getEncoder.encodeToString(
      s"$user:$password".getBytes(java.nio.charset.StandardCharsets.UTF_8)
    )

  /** 応答と、それを返した相手（最後にたどった URL と、つないだアドレス）. */
  private final case class Hop(res: Response[IO], uri: URI, ip: InetAddress)

  /** 1回の要求の中身. home は最初の URL のオリジン（利用者のヘッダーと認証の情報は、ここへの要求にだけ付ける）. */
  private def request(c: MonitorConfig,
                      uri: URI,
                      method: String,
                      home: Option[(String, String, Int)],
                      auth: Option[String]): IO[Request[IO]] =
    IO.fromEither(Uri.fromString(uri.toASCIIString)).map { u =>
      val same = origin(uri) == home
      val body = if c.body.isEmpty || method != c.method then Array.emptyByteArray else c.body.getBytes(UTF_8)
      val user = c.headers.filterNot(h => MonitorCheck.RestrictedHeaders.contains(h.name.toLowerCase))
        .filter(h => same || CrossOriginHeaders.contains(h.name.toLowerCase))
      val length = Option.when(body.nonEmpty || Set("POST", "PUT", "PATCH").contains(method))(
        Header.Raw(ci"Content-Length", body.length.toString)
      )
      Request[IO](
        Method.fromString(method).getOrElse(Method.GET),
        u,
        headers = Headers(Header.Raw(ci"User-Agent", UserAgent)) ++ Headers(user.map(h =>
          Header.Raw(CIString(h.name), h.value)
        )) ++ Headers(length.toList ++ auth.filter(_ => same).map(Header.Raw(ci"Authorization", _)).toList),
        entity = if body.isEmpty then Entity.empty else Entity.strict(ByteVector(body))
      )
    }

  /**
   * 要求を送る. followRedirects なら、行き先を確かめながら MaxRedirects 回までたどる. 各段で名前を1回だけ引いて確かめ、確かめたアドレスにつなぐ.
   * auth は BASIC 認証の Authorization の値. 認証の情報と利用者が決めたヘッダーは、最初の URL と同じオリジンへの要求にだけ付ける
   * （リダイレクトでほかのホストへ移ったら付けない. 相手に渡さないため. CrossOriginHeaders だけは送る）.
   */
  private def send(c: MonitorConfig,
                   uri: URI,
                   method: String,
                   timeout: FiniteDuration,
                   policy: Policy,
                   lookup: Lookup,
                   left: Int,
                   home: Option[(String, String, Int)],
                   auth: Option[String]): Resource[IO, Hop] =
    Resource.eval(guard(uri, policy, lookup)).flatMap { ip =>
      Resource.eval(request(c, uri, method, home, auth)).flatMap(req =>
        pinned(ip, timeout).flatMap(_.run(req))
      ).flatMap { res =>
        val to =
          if c.followRedirects then
            redirect(uri, method, res.status.code, res.headers.get(ci"Location").map(_.head.value))
          else None
        to match {
          case None => Resource.pure(Hop(res, uri, ip))
          case Some((next, m)) =>
            if left <= 0 then Resource.raiseError[IO, Hop, Throwable](new TooManyRedirects)
            else send(c, next, m, timeout, policy, lookup, left - 1, home, auth)
        }
      }
    }

  /** 宛先のスキーム（http・https だけ）とホストを確かめ、つなぐアドレスを返す. */
  private def guard(uri: URI, policy: Policy, lookup: Lookup): IO[InetAddress] =
    (Option(uri.getScheme).map(_.toLowerCase), Option(uri.getHost).filter(_.nonEmpty)) match {
      case (Some("http" | "https"), Some(host)) => target(host, policy, lookup)
      case (Some("http" | "https"), None) => IO.raiseError(Rejected.InvalidUrl)
      case _ => IO.raiseError(Rejected.BadScheme)
    }

  /**
   * 証明書の期限（確かめたアドレスへ TLS の握手だけを行って読む. SNI とホスト名の検証は URL のホスト名）.
   * 要求そのものは ember のクライアントで送るので、証明書は別に読む（certExpiryDays を決めた監視だけ）.
   */
  private def peerCertExpiry(uri: URI, ip: InetAddress, timeout: FiniteDuration): IO[Option[Instant]] =
    IO.interruptible {
      val port = if uri.getPort >= 0 then uri.getPort else 443
      val ms = timeout.toMillis.toInt
      val raw = new Socket()
      try {
        raw.connect(new InetSocketAddress(ip, port), ms)
        raw.setSoTimeout(ms)
        val ssl = SSLContext.getDefault.getSocketFactory.createSocket(raw, bare(uri.getHost), port, false)
          .asInstanceOf[SSLSocket]
        try {
          val p = ssl.getSSLParameters
          p.setEndpointIdentificationAlgorithm("HTTPS")
          ssl.setSSLParameters(p)
          ssl.startHandshake()
          ssl.getSession.getPeerCertificates.headOption.collect { case x: X509Certificate =>
            x.getNotAfter.toInstant
          }
        } finally ssl.close()
      } finally raw.close()
    }

  def http(c: MonitorConfig,
           timeout: FiniteDuration,
           policy: Policy = Policy.publicOnly,
           basic: Option[(String, String)] = None,
           lookup: Lookup = systemLookup): IO[ProbeResult] =
    IO.defer {
      val start = System.nanoTime()
      val uri = URI.create(c.url)
      val auth = basic.map((u, p) => basicHeader(u, p))
      // 本文は上限まで読む（大きな本文で記憶を使い切らない）. 本文を見ない設定なら読まずに閉じる.
      // 時間切れで中断したら、Resource が接続を閉じる（少しずつしか返さない相手でも、接続を残さない）
      send(c, uri, c.method, timeout, policy, lookup, MaxRedirects, origin(uri), auth).use { hop =>
        val needBody = c.bodyContains.nonEmpty || c.bodyNotContains.nonEmpty || c.bodyRegex.nonEmpty
        for {
          bytes <-
            if needBody then hop.res.body.take(MaxBody.toLong).compile.to(ByteVector).map(_.toArray)
            else IO.pure(Array.emptyByteArray)
          ms = elapsed(start)
          cert <-
            if c.certExpiryDays > 0 && hop.uri.getScheme.equalsIgnoreCase("https") then
              peerCertExpiry(hop.uri, hop.ip, timeout)
            else IO.pure(None)
          // 照らし合わせ（正規表現を含む）は中断できるスレッドで行う
          r <- IO.interruptible(checkHttp(c, hop.res.status.code, new String(bytes, UTF_8), cert, Instant.now()))
        } yield r.fold(m => ProbeResult(false, Some(ms), m), m => ProbeResult(true, Some(ms), m))
      }
    }

  /** 応答を設定と照らし合わせる（Right は成功の説明、Left は失敗の理由）. */
  def checkHttp(c: MonitorConfig,
                code: Int,
                body: String,
                certNotAfter: Option[Instant],
                now: Instant): Either[String, String] = {
    val ranges = StatusMatcher.parse(c.expectStatus).getOrElse(List(200 -> 299))
    val certDays = certNotAfter.map(t => JDuration.between(now, t).toDays)
    for {
      _ <- Either.cond(StatusMatcher.matches(ranges, code), (), s"応答コード $code（期待 ${c.expectStatus}）")
      _ <- Either.cond(
        c.bodyContains.isEmpty || body.contains(c.bodyContains),
        (),
        s"本文に「${c.bodyContains.take(80)}」がありません"
      )
      _ <- Either.cond(
        c.bodyNotContains.isEmpty || !body.contains(c.bodyNotContains),
        (),
        s"本文に「${c.bodyNotContains.take(80)}」があります"
      )
      _ <- if c.bodyRegex.isEmpty then Right(())
      else
        regexFind(c.bodyRegex, body).flatMap(found =>
          Either.cond(found, (), s"本文が正規表現 /${c.bodyRegex.take(80)}/ に合いません")
        )
      _ <- (certNotAfter, certDays, c.certExpiryDays) match {
        case (Some(t), _, n) if n > 0 && t.isBefore(now) => Left("証明書の期限が切れています")
        case (_, Some(d), n) if n > 0 && d < n => Left(s"証明書の期限まで残り ${d} 日です（${n} 日を切りました）")
        case _ => Right(())
      }
    } yield s"$code" + certDays.filter(_ => c.certExpiryDays > 0).fold("")(d => s"（証明書の残り ${d} 日）")
  }

  /** 照合の時間切れ（スタックトレースは作らない）. */
  private final class RegexTimeout extends RuntimeException("regex timeout", null, false, false)

  /** 文字を読むたびに期限を確かめる（java.util.regex は中断できないため、期限を過ぎたら例外で抜ける）. */
  private final class Deadline(s: CharSequence, until: Long) extends CharSequence {
    def length: Int = s.length
    def charAt(i: Int): Char = {
      if System.nanoTime() > until then throw new RegexTimeout
      s.charAt(i)
    }
    def subSequence(a: Int, b: Int): CharSequence = new Deadline(s.subSequence(a, b), until)
    override def toString: String = s.toString
  }

  /** 本文（先頭 MaxRegexBody 文字）に正規表現が見つかるか. 時間がかかりすぎる・深くなりすぎる正規表現は失敗にする. */
  def regexFind(re: String, body: String): Either[String, Boolean] =
    try Right(java.util.regex.Pattern.compile(re).matcher(new Deadline(
        body.take(MaxRegexBody),
        System.nanoTime() + RegexBudget.toNanos
      )).find())
    catch {
      case _: java.util.regex.PatternSyntaxException => Left("本文の正規表現が正しくありません")
      case _: RegexTimeout => Left("本文の正規表現の照合に時間がかかりすぎます（正規表現を見直してください）")
      case _: StackOverflowError => Left("本文の正規表現の照合が深くなりすぎました（正規表現を見直してください）")
    }

  // ------------------------------------------------------------------ TCP

  def tcp(host: String,
          port: Int,
          timeout: FiniteDuration,
          policy: Policy = Policy.publicOnly,
          lookup: Lookup = systemLookup): IO[ProbeResult] =
    IO.defer {
      val start = System.nanoTime()
      // 確かめたアドレスにそのままつなぐ（名前を引き直さない）
      target(host, policy, lookup).flatMap(addr =>
        IO.interruptible {
          val s = new Socket()
          try {
            s.connect(new InetSocketAddress(addr, port), timeout.toMillis.toInt)
            ProbeResult(true, Some(elapsed(start)), s"$host:$port に接続できました")
          } finally s.close()
        }
      )
    }

  // ------------------------------------------------------------------ DNS

  /**
   * 問い合わせ先の DNS サーバー（dnsServer）を指定したときは、そのアドレスを確かめ、確かめたアドレスに問い合わせる.
   * 指定しないとき（ノードのリゾルバーに問い合わせる）は、内部の名前の中身を読ませない:
   * 引く名前が内部のアドレスを指していれば断り（dnsGuard）、A・AAAA の答えに内部のアドレスが混ざっていても断る（答えは出さない）.
   */
  def dns(c: MonitorConfig,
          timeout: FiniteDuration,
          policy: Policy = Policy.publicOnly,
          lookup: Lookup = systemLookup): IO[ProbeResult] =
    if c.dnsServer.isEmpty then
      dnsGuard(c.host, policy, lookup) *> dnsQuery(c, timeout, "dns:", internalAnswer(c, policy))
    else
      target(c.dnsServer, policy, lookup).map {
        case a: java.net.Inet6Address => s"dns://[${a.getHostAddress.takeWhile(_ != '%')}]"
        case a => s"dns://${a.getHostAddress}"
      }.flatMap(provider => dnsQuery(c, timeout, provider, _ => false))

  /** 許可リストの名前・どこでも許す設定のほかは、引く名前が内部のアドレスを指していれば断る（引けない名前・外の名前はそのまま問い合わせる）. */
  private def dnsGuard(host: String, policy: Policy, lookup: Lookup): IO[Unit] =
    if policy.allow == NetGuard.Allow.All || policy.hosts.contains(bare(host)) then IO.unit
    else
      lookup(bare(host)).attempt.flatMap {
        case Right(as) if as.exists(a => !NetGuard.allowed(a, policy)) => IO.raiseError(Rejected.Internal(host))
        case _ => IO.unit
      }

  /** A・AAAA の答えのうち、policy で許されないアドレス（内部のアドレス）があるか. */
  private[core] def internalAnswer(c: MonitorConfig, policy: Policy)(answers: List[String]): Boolean =
    Set("A", "AAAA").contains(c.recordType) && !policy.hosts.contains(bare(c.host)) && answers.exists(a =>
      Try(InetAddress.ofLiteral(a.trim)).toOption.forall(!NetGuard.allowed(_, policy))
    )

  private def dnsQuery(c: MonitorConfig,
                       timeout: FiniteDuration,
                       provider: String,
                       internal: List[String] => Boolean): IO[ProbeResult] =
    IO.interruptible {
      val env = new Hashtable[String, String]()
      env.put("java.naming.factory.initial", "com.sun.jndi.dns.DnsContextFactory")
      env.put("java.naming.provider.url", provider)
      // 1回目を timeout の 1/3 にし、2回目は倍になるので、合わせて timeout に収める
      env.put("com.sun.jndi.dns.timeout.initial", math.max(timeout.toMillis / 3, 300).toString)
      env.put("com.sun.jndi.dns.timeout.retries", "2")
      val start = System.nanoTime()
      val ctx = new InitialDirContext(env)
      try {
        val attr = Option(ctx.getAttributes(c.host, Array(c.recordType)).get(c.recordType))
        val answers = attr.toList.flatMap(a => a.getAll.asScala.map(_.toString).toList)
        val ms = Some(elapsed(start))
        if internal(answers) then ProbeResult(false, ms, describe(Rejected.Internal(c.host)))
        else checkDns(c, answers).fold(m => ProbeResult(false, ms, m), m => ProbeResult(true, ms, m))
      } finally ctx.close()
    }

  /** 答えを期待する値と照らし合わせる（末尾の「.」と大文字・小文字の違いは見ない）. */
  def checkDns(c: MonitorConfig, answers: List[String]): Either[String, String] = {
    val norm = (s: String) => s.trim.stripSuffix(".").toLowerCase
    val shown = answers.take(5).mkString(", ")
    if answers.isEmpty then Left(s"${c.recordType} レコードがありません")
    else if c.expect.nonEmpty && !answers.exists(a => norm(a).contains(norm(c.expect))) then
      Left(s"答えに「${c.expect}」がありません（$shown）")
    else Right(shown)
  }

  // ------------------------------------------------------------------ PING

  private val timeRe = "time[=<]\\s*([0-9.]+)\\s*ms".r

  /**
   * ping コマンドを1回だけ送る（ICMP は特権が要るため OS のコマンドに任せる）. ホスト名は MonitorCheck.host で確かめたもの.
   * ping コマンドがなければ InetAddress.isReachable（ICMP が使えなければ TCP の echo）で代わりに確かめる.
   */
  def ping(host: String,
           timeout: FiniteDuration,
           policy: Policy = Policy.publicOnly,
           lookup: Lookup = systemLookup): IO[ProbeResult] =
    target(host, policy, lookup).flatMap(addr => pingAddr(host, addr, timeout))

  /** addr は確かめたアドレス（ping にはこのアドレスを渡し、名前を引き直させない）. */
  private def pingAddr(host: String, addr: InetAddress, timeout: FiniteDuration): IO[ProbeResult] = {
    val mac = sys.props.get("os.name").exists(_.toLowerCase.contains("mac"))
    // -W は macOS ではミリ秒、Linux（iputils・busybox）では秒
    val wait = if mac then timeout.toMillis.toString else math.max(1L, timeout.toSeconds).toString
    val cmd = List("ping", "-c", "1", "-W", wait, addr.getHostAddress)
    IO.interruptible {
      val start = System.nanoTime()
      Try(new ProcessBuilder(cmd*).redirectErrorStream(true).start()).toOption match {
        case Some(p) =>
          // 中断されても、ping のプロセスを残さない
          val (out, code) =
            try (new String(p.getInputStream.readNBytes(64 * 1024), "UTF-8"), p.waitFor())
            finally p.destroyForcibly()
          val ms = timeRe.findFirstMatchIn(out).flatMap(m => m.group(1).toDoubleOption).map(d => math.round(d).toInt)
          if code == 0 then ProbeResult(true, ms.orElse(Some(elapsed(start))), s"$host から応答がありました")
          else
            ProbeResult(
              false,
              None,
              out.linesIterator.map(_.trim).filter(_.nonEmpty).toList.lastOption.map(l =>
                s"応答がありません（${l.take(160)}）"
              ).getOrElse("応答がありません")
            )
        case None =>
          val ok = addr.isReachable(timeout.toMillis.toInt)
          ProbeResult(ok, Option.when(ok)(elapsed(start)), if ok then s"$host から応答がありました" else "応答がありません")
      }
    }
  }
}
