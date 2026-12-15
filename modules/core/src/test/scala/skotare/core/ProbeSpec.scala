package skotare.core

import cats.effect.*
import cats.syntax.all.*
import skotare.shared.*

import java.time.Instant
import scala.concurrent.duration.*

class ProbeSpec extends munit.CatsEffectSuite {

  private val now = Instant.parse("2026-11-17T00:00:00Z")
  private def http(f: MonitorConfig => MonitorConfig) = f(MonitorConfig(url = "https://example.com"))

  test("期待する応答コードの書き方") {
    assertEquals(StatusMatcher.parse("200-299,301"), Right(List(200 -> 299, 301 -> 301)))
    assert(StatusMatcher.parse("").isLeft)
    assert(StatusMatcher.parse("299-200").isLeft)
    assert(StatusMatcher.parse("700").isLeft)
    assert(StatusMatcher.matches(List(200 -> 299, 301 -> 301), 301))
    assert(!StatusMatcher.matches(List(200 -> 299), 302))
  }

  test("HTTP の応答を、コード・本文・正規表現・証明書の期限で確かめる") {
    assert(Probe.checkHttp(http(identity), 200, "", None, now).isRight)
    assertEquals(Probe.checkHttp(http(identity), 500, "", None, now), Left("応答コード 500（期待 200-299）"))
    assert(Probe.checkHttp(http(_.copy(bodyContains = "ok")), 200, "status: ok", None, now).isRight)
    assert(Probe.checkHttp(http(_.copy(bodyContains = "ok")), 200, "ng", None, now).isLeft)
    assert(Probe.checkHttp(http(_.copy(bodyNotContains = "error")), 200, "fatal error", None, now).isLeft)
    assert(Probe.checkHttp(
      http(_.copy(bodyRegex = "\"status\":\\s*\"ok\"")),
      200,
      """{"status": "ok"}""",
      None,
      now
    ).isRight)
    assert(Probe.checkHttp(http(_.copy(bodyRegex = "(")), 200, "", None, now).isLeft)
    val cert = Some(now.plusSeconds(5L * 86400))
    assert(Probe.checkHttp(http(_.copy(certExpiryDays = 14)), 200, "", cert, now).left.exists(_.contains("残り 5 日")))
    assert(Probe.checkHttp(http(_.copy(certExpiryDays = 3)), 200, "", cert, now).isRight)
    assert(Probe.checkHttp(
      http(_.copy(certExpiryDays = 3)),
      200,
      "",
      Some(now.minusSeconds(3600)),
      now
    ).left.exists(_.contains("切れて")))
  }

  test("本文の正規表現: 時間がかかりすぎる・深くなりすぎるものは失敗にする（スレッドを占めない）") {
    val body = "a" * 60000 + "!"
    val t0 = System.nanoTime()
    assert(Probe.regexFind("(a+)+$", body).left.exists(_.contains("時間がかかりすぎ")))
    assert((System.nanoTime() - t0) / 1000000 < 3000, "時間切れで抜ける")
    assert(Probe.regexFind("(a|b)*c", body).isLeft)
    assertEquals(Probe.regexFind("a{3}!", body), Right(true))
    assert(Probe.regexFind("(", body).left.exists(_.contains("正しくありません")))
  }

  test("一覧・通知・ログに出す相手から、URL の利用者名・パスワードとクエリを除く") {
    assertEquals(
      MonitorConfig.shownUrl("https://user:pass@example.com/health?token=abc"),
      "https://example.com/health?…"
    )
    assertEquals(MonitorConfig.shownUrl("https://example.com/a@b"), "https://example.com/a@b")
    assertEquals(MonitorConfig(url = "http://u@h:8080/x#f").target(Kind.Http), "GET http://h:8080/x?…")
  }

  test("DNS の答えを期待する値と照らし合わせる（末尾の . と大文字・小文字は見ない）") {
    val c = MonitorConfig(host = "example.com", recordType = "MX", expect = "Mail.Example.com")
    assert(Probe.checkDns(c, List("10 mail.example.com.")).isRight)
    assert(Probe.checkDns(c, List("10 other.example.net.")).isLeft)
    assert(Probe.checkDns(c.copy(expect = ""), Nil).isLeft)
  }

  test("入力の確かめ: ホスト名にコマンドを混ぜられない") {
    assert(MonitorCheck.validate(Kind.Ping, MonitorConfig(host = "example.com")).isRight)
    assert(MonitorCheck.validate(Kind.Ping, MonitorConfig(host = "2001:db8::1")).isRight)
    assert(MonitorCheck.validate(Kind.Ping, MonitorConfig(host = "-c 1000 example.com")).isLeft)
    assert(MonitorCheck.validate(Kind.Ping, MonitorConfig(host = "example.com;reboot")).isLeft)
    assert(MonitorCheck.validate(
      Kind.Http,
      MonitorConfig(url = "https://x", headers = List(KeyValue("X-A", "1\r\nEvil: 1")))
    ).isLeft)
    assertEquals(
      MonitorCheck.validate(Kind.Dns, MonitorConfig(host = "example.com", recordType = "aaaa")).map(_.recordType),
      Right("AAAA")
    )
  }

  /** 手元（127.0.0.1）だけ許す（PROBE_ALLOW_INTERNAL=127.0.0.1 に当たる）. */
  private val loopback = sbirds.net.NetGuard.Policy.allowList(List("127.0.0.1")).toOption.get

  test("TCP: 開いているポートは成功、閉じているポートは失敗") {
    Resource.make(IO.blocking(new java.net.ServerSocket(0)))(s => IO.blocking(s.close())).use { s =>
      for {
        ok <- Probe.run(Kind.Tcp, MonitorConfig(host = "127.0.0.1", port = s.getLocalPort), 2.seconds, loopback)
        _ = assert(ok.ok, ok.message)
        ng <- Probe.run(Kind.Tcp, MonitorConfig(host = "127.0.0.1", port = 1), 2.seconds, loopback)
        _ = assert(!ng.ok)
      } yield ()
    }
  }

  test("内部のアドレスは、許したものだけ監視できる（HTTP・TCP・PING・DNS のサーバー）") {
    Resource.make(IO.blocking(new java.net.ServerSocket(0)))(s => IO.blocking(s.close())).use { s =>
      val port = s.getLocalPort
      def refused(r: ProbeResult) = assert(!r.ok && r.message.contains("内部のアドレス"), r.message)
      for {
        // 既定（許可リストなし）では、ループバック・プライベート・メタデータのどれも断る（つなぎに行かない）
        tcp <- Probe.run(Kind.Tcp, MonitorConfig(host = "127.0.0.1", port = port), 2.seconds)
        http <- Probe.run(Kind.Http, MonitorConfig(url = s"http://127.0.0.1:$port/"), 2.seconds)
        meta <- Probe.run(Kind.Http, MonitorConfig(url = "http://169.254.169.254/latest/meta-data"), 2.seconds)
        v6 <- Probe.run(Kind.Http, MonitorConfig(url = s"http://[::1]:$port/"), 2.seconds)
        ping <- Probe.run(Kind.Ping, MonitorConfig(host = "10.0.0.1"), 2.seconds)
        dns <- Probe.run(Kind.Dns, MonitorConfig(host = "example.com", dnsServer = "192.168.0.1"), 2.seconds)
        // 許可リストにあっても、ほかの内部のアドレスは断る
        other <- Probe.run(Kind.Tcp, MonitorConfig(host = "127.0.0.2", port = port), 2.seconds, loopback)
      } yield List(tcp, http, meta, v6, ping, dns, other).foreach(refused)
    }
  }

  /** 手元の HTTP サーバー（/ok は 200、/to?u=… はその URL へ 302、/loop は自分へ 302）. */
  private def httpServer: Resource[IO, Int] =
    Resource.make(IO.blocking {
      val srv = com.sun.net.httpserver.HttpServer.create(new java.net.InetSocketAddress("127.0.0.1", 0), 0)
      def reply(x: com.sun.net.httpserver.HttpExchange, code: Int, location: Option[String]): Unit = {
        location.foreach(l => x.getResponseHeaders.add("Location", l))
        val body = "ok".getBytes
        x.sendResponseHeaders(code, body.length.toLong)
        x.getResponseBody.write(body)
        x.close()
      }
      srv.createContext("/ok", x => reply(x, 200, None))
      srv.createContext("/to", x => reply(x, 302, Some(x.getRequestURI.getRawQuery.stripPrefix("u="))))
      srv.createContext("/loop", x => reply(x, 302, Some("/loop")))
      // /auth は BASIC 認証（user・pässwörd）が合えば 200、なければ 401. /echo は受け取った Authorization を本文で返す
      srv.createContext(
        "/auth",
        x =>
          reply(
            x,
            if Option(x.getRequestHeaders.getFirst("Authorization")).contains(Probe.basicHeader("user", "pässwörd"))
            then 200
            else 401,
            None
          )
      )
      srv.createContext(
        "/echo",
        x => {
          val body = Option(x.getRequestHeaders.getFirst("Authorization")).getOrElse("none").getBytes
          x.sendResponseHeaders(200, body.length.toLong); x.getResponseBody.write(body); x.close()
        }
      )
      // /hdr は受け取ったヘッダー（Host・Authorization・Cookie・Accept）を、/body はメソッドと本文の長さと本文を返す
      def text(x: com.sun.net.httpserver.HttpExchange, s: String): Unit = {
        val b = s.getBytes("UTF-8")
        if x.getRequestMethod == "HEAD" then x.sendResponseHeaders(200, -1)
        else { x.sendResponseHeaders(200, b.length.toLong); x.getResponseBody.write(b) }
        x.close()
      }
      srv.createContext(
        "/hdr",
        x => {
          val h = (n: String) => Option(x.getRequestHeaders.getFirst(n)).getOrElse("-")
          text(x, s"host=${h("Host")} auth=${h("Authorization")} cookie=${h("Cookie")} accept=${h("Accept")}")
        }
      )
      srv.createContext(
        "/body",
        x => {
          val b = new String(x.getRequestBody.readAllBytes(), "UTF-8")
          text(
            x,
            s"${x.getRequestMethod} len=${Option(x.getRequestHeaders.getFirst("Content-Length")).getOrElse("-")} $b"
          )
        }
      )
      srv.start()
      srv
    })(s => IO.blocking(s.stop(0))).map(_.getAddress.getPort)

  test("HTTP: リダイレクトは行き先を確かめながらたどり、内部のアドレスへはたどらない") {
    httpServer.use { port =>
      val base = s"http://127.0.0.1:$port"
      def run(c: MonitorConfig) = Probe.run(Kind.Http, c, 3.seconds, loopback)
      for {
        ok <- run(MonitorConfig(url = s"$base/ok", bodyContains = "ok"))
        _ = assert(ok.ok, ok.message)
        // 許した相手へのリダイレクトはたどる（相対の Location も）
        followed <- run(MonitorConfig(url = s"$base/to?u=/ok"))
        _ = assert(followed.ok, followed.message)
        // たどらない設定なら 302 のまま
        stay <- run(MonitorConfig(url = s"$base/to?u=/ok", followRedirects = false, expectStatus = "302"))
        _ = assert(stay.ok, stay.message)
        // 許していない内部のアドレスへのリダイレクトは断る（メタデータ・ほかのループバック）
        meta <- run(MonitorConfig(url = s"$base/to?u=http://169.254.169.254/latest/meta-data"))
        // 断った文言には行き先のアドレスを入れない
        _ = assert(!meta.ok && meta.message.contains("内部のアドレス") && !meta.message.contains("169.254"), meta.message)
        lo <- run(MonitorConfig(url = s"$base/to?u=http://127.0.0.2:$port/ok"))
        _ = assert(!lo.ok && lo.message.contains("内部のアドレス"), lo.message)
        // http・https 以外へはたどらない（302 のまま）
        file <- run(MonitorConfig(url = s"$base/to?u=file:///etc/passwd", expectStatus = "302"))
        _ = assert(file.ok, file.message)
        loop <- run(MonitorConfig(url = s"$base/loop"))
        _ = assert(!loop.ok && loop.message.contains("リダイレクトが多すぎます"), loop.message)
      } yield ()
    }
  }

  test("HTTP: BASIC 認証の情報を送る. リダイレクトでほかのオリジンへ移ったら送らない") {
    (httpServer, httpServer).tupled.use { (port, other) =>
      val base = s"http://127.0.0.1:$port"
      val basic = Some("user" -> "pässwörd")
      def run(c: MonitorConfig, b: Option[(String, String)] = basic) = Probe.run(Kind.Http, c, 3.seconds, loopback, b)
      for {
        ok <- run(MonitorConfig(url = s"$base/auth"))
        _ = assert(ok.ok, ok.message)
        none <- run(MonitorConfig(url = s"$base/auth"), None)
        _ = assert(!none.ok && none.message.contains("401"), none.message)
        wrong <- run(MonitorConfig(url = s"$base/auth"), Some("user" -> "x"))
        _ = assert(!wrong.ok, wrong.message)
        // 同じオリジンへのリダイレクトでは送る
        same <- run(MonitorConfig(url = s"$base/to?u=/auth"))
        _ = assert(same.ok, same.message)
        // ほかのオリジン（ポートが違う）へのリダイレクトでは送らない
        away <- run(MonitorConfig(url = s"$base/to?u=http://127.0.0.1:$other/echo", bodyContains = "none"))
        _ = assert(away.ok, away.message)
      } yield ()
    }
  }

  test("HTTP: 名前は1回だけ引いて確かめ、確かめたアドレスにつなぐ（DNS の再束縛で内部へ向けさせない）") {
    httpServer.use { port =>
      // 1回目は許したアドレス（手元のサーバー）、2回目からは許していない内部のアドレスを返す名前
      Ref[IO].of(0).flatMap { n =>
        val rebind: Probe.Lookup = {
          case "rebind.test" =>
            n.getAndUpdate(_ + 1).map(i =>
              List(java.net.InetAddress.getByName(if i == 0 then "127.0.0.1" else "169.254.169.254"))
            )
          case h => Probe.systemLookup(h)
        }
        for {
          r <- Probe.run(
            Kind.Http,
            MonitorConfig(url = s"http://rebind.test:$port/hdr", bodyContains = s"host=rebind.test:$port"),
            3.seconds,
            loopback,
            lookup = rebind
          )
          _ = assert(r.ok, r.message)
          // つなぐときに名前を引き直していない（システムのリゾルバーは rebind.test を知らないので、引き直せば失敗する）
          calls <- n.get
          _ = assertEquals(calls, 1)
          // 2回目の答え（内部のアドレス）では断る
          again <- Probe.run(
            Kind.Http,
            MonitorConfig(url = s"http://rebind.test:$port/ok"),
            3.seconds,
            loopback,
            lookup = rebind
          )
          _ = assert(!again.ok && again.message.contains("内部のアドレス"), again.message)
          // TCP・PING も同じ引き方で確かめる
          tcp <-
            Probe.run(Kind.Tcp, MonitorConfig(host = "rebind.test", port = port), 2.seconds, loopback, lookup = rebind)
          _ = assert(!tcp.ok && tcp.message.contains("内部のアドレス"), tcp.message)
        } yield ()
      }
    }
  }

  test("HTTP: ほかのオリジンへのリダイレクトでは、利用者が決めた認証の値・Cookie を送らない") {
    (httpServer, httpServer).tupled.use { (port, other) =>
      val headers =
        List(KeyValue("Authorization", "Bearer secret"), KeyValue("Cookie", "s=1"), KeyValue("Accept", "text/plain"))
      def run(url: String, expect: String) =
        Probe.run(Kind.Http, MonitorConfig(url = url, headers = headers, bodyContains = expect), 3.seconds, loopback)
      for {
        same <- run(s"http://127.0.0.1:$port/to?u=/hdr", "auth=Bearer secret cookie=s=1 accept=text/plain")
        _ = assert(same.ok, same.message)
        away <- run(s"http://127.0.0.1:$port/to?u=http://127.0.0.1:$other/hdr", "auth=- cookie=- accept=text/plain")
        _ = assert(away.ok, away.message)
      } yield ()
    }
  }

  test("HTTP: メソッド・本文を送る（HEAD は本文なし）") {
    httpServer.use { port =>
      def run(c: MonitorConfig) = Probe.run(Kind.Http, c, 3.seconds, loopback)
      for {
        post <- run(MonitorConfig(
          url = s"http://127.0.0.1:$port/body",
          method = "POST",
          body = "a=1",
          bodyContains = "POST len=3 a=1"
        ))
        _ = assert(post.ok, post.message)
        empty <- run(MonitorConfig(url = s"http://127.0.0.1:$port/body", method = "POST", bodyContains = "POST len=0"))
        _ = assert(empty.ok, empty.message)
        head <- run(MonitorConfig(url = s"http://127.0.0.1:$port/body", method = "HEAD"))
        _ = assert(head.ok, head.message)
        // GET には本文も長さも付けない
        get <- run(MonitorConfig(url = s"http://127.0.0.1:$port/body", method = "GET", bodyContains = "GET len=-"))
        _ = assert(get.ok, get.message)
      } yield ()
    }
  }

  test("DNS: ノードのリゾルバーでは、内部のアドレスを指す名前を引かせない") {
    val internal: Probe.Lookup = {
      case "db.internal" => IO.pure(List(java.net.InetAddress.getByName("10.0.0.5")))
      case h => IO.raiseError(new java.net.UnknownHostException(h))
    }
    val c = MonitorConfig(host = "db.internal", recordType = "TXT")
    for {
      r <- Probe.run(Kind.Dns, c, 2.seconds, lookup = internal)
      // 断った文言には宛先の名前を入れない
      _ = assert(!r.ok && r.message.contains("内部のアドレス") && !r.message.contains("db.internal"), r.message)
      // 許可リストの範囲なら引ける（答えの確かめも通る）
      allowed = sbirds.net.NetGuard.Policy.allowList(List("10.0.0.0/8")).toOption.get
      _ = assert(!Probe.internalAnswer(c.copy(recordType = "A"), allowed)(List("10.0.0.5")))
    } yield {
      // A・AAAA の答えに内部のアドレスが混ざっていれば断る
      val a = c.copy(host = "example.com", recordType = "A")
      assert(Probe.internalAnswer(a, sbirds.net.NetGuard.Policy.publicOnly)(List("93.184.215.14", "10.1.2.3")))
      assert(Probe.internalAnswer(a.copy(recordType = "AAAA"), sbirds.net.NetGuard.Policy.publicOnly)(List("::1")))
      assert(!Probe.internalAnswer(a, sbirds.net.NetGuard.Policy.publicOnly)(List("93.184.215.14")))
      // A・AAAA 以外の答えは名前で確かめる（dnsGuard）
      assert(!Probe.internalAnswer(a.copy(recordType = "TXT"), sbirds.net.NetGuard.Policy.publicOnly)(List("10.1.2.3")))
    }
  }

  test("入力の確かめ: 接続・宛先を決めるヘッダーは入れられない") {
    val c = MonitorConfig(url = "https://example.com")
    assert(MonitorCheck.validate(Kind.Http, c.copy(headers = List(KeyValue("Host", "internal")))).isLeft)
    assert(MonitorCheck.validate(Kind.Http, c.copy(headers = List(KeyValue("transfer-encoding", "chunked")))).isLeft)
    assert(MonitorCheck.validate(Kind.Http, c.copy(headers = List(KeyValue("X-Api-Key", "k")))).isRight)
  }

  test("BASIC 認証の入力の確かめ") {
    val c = MonitorConfig(url = "https://example.com", basicUser = " user ", basicPassword = "pw")
    assertEquals(MonitorCheck.validate(Kind.Http, c).map(x => x.basicUser -> x.basicPassword), Right("user" -> "pw"))
    assert(MonitorCheck.validate(Kind.Http, c.copy(basicUser = "a:b")).isLeft)
    assert(MonitorCheck.validate(Kind.Http, c.copy(basicPassword = "a\nb")).isLeft)
    assert(MonitorCheck.validate(Kind.Http, c.copy(headers = List(KeyValue("authorization", "Bearer x")))).isLeft)
    // ユーザー名が空なら、パスワードは捨てる
    assertEquals(MonitorCheck.validate(Kind.Http, c.copy(basicUser = "")).map(_.basicPassword), Right(""))
    assertEquals(Probe.basicHeader("Aladdin", "open sesame"), "Basic QWxhZGRpbjpvcGVuIHNlc2FtZQ==")
  }

  test("API の要求は、省いた項目を既定の値で読む") {
    val r = io.circe.parser.decode[MonitorReq]("""{"name": "x", "kind": "tcp", "config": {"host": "h", "port": 1}}""")
    assertEquals(
      r.map(x => (x.intervalSec, x.timeoutMs, x.retries, x.enabled, x.config.expectStatus)),
      Right((60, 10000, 1, true, "200-299"))
    )
    assertEquals(io.circe.parser.decode[StatusPageReq]("""{"slug": "a1", "title": "t"}""").map(_.public), Right(true))
  }
}
