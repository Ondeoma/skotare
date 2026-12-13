package skotare.api

import cats.effect.*
import cats.syntax.all.*
import org.http4s.*
import org.http4s.circe.CirceEntityCodec.*
import sbirds.http.Errors
import sbirds.shared.AppError
import skotare.auth.SecretBox
import skotare.core.ErrorCode
import skotare.db.*
import skotare.shared.*

import java.util.UUID

/**
 * 通知先（stui のチャンネル・stui の受信 Webhook・skereru・汎用の Webhook）.
 * stui のチャンネルを新しく選ぶ・替える（投稿する人が変わる・受信 Webhook を作る）のは画面（Cookie のセッション）からだけ
 * （API トークン・OAuth の連携先に、持ち主の stui の連携を使わせない）. 同じチャンネルのまま名前・監視の選択を変えるのはトークンでもできる.
 */
final class NotifierRoutes(notifiers: NotifierStore,
                           senders: Senders,
                           box: Option[SecretBox],
                           val sessions: SessionAuth,
                           stui: Option[StuiLink] = None) extends RouteSupport {

  val routes: HttpRoutes[IO] = HttpRoutes.of[IO] {
    case req @ GET -> Root / "api" / "notifiers" => getNotifiers(req)
    case req @ POST -> Root / "api" / "notifiers" => postNotifiers(req)
    case req @ PUT -> Root / "api" / "notifiers" / UuidVar(id) => putNotifier(req, id)
    case req @ DELETE -> Root / "api" / "notifiers" / UuidVar(id) => deleteNotifier(req, id)
    case req @ POST -> Root / "api" / "notifiers" / UuidVar(id) / "test" => postNotifierTest(req, id)
  }

  private def getNotifiers(req: Request[IO]): IO[Response[IO]] =
    authed(req)(_ => notifiers.list.flatMap(ns => Ok(ns.map(_.dto))))

  private def postNotifiers(req: Request[IO]): IO[Response[IO]] =
    authedFrom(req)((u, screen) =>
      body[NotifierReq](req)(r =>
        IO(UUID.randomUUID()).flatMap(id =>
          prepare(u, screen, id, None, r).flatMap(done(_)((n, s) =>
            notifiers.save(id, create = true, n, s).flatMap(x => Created(x.get.dto))
          ))
        )
      )
    )

  private def putNotifier(req: Request[IO], id: UUID): IO[Response[IO]] =
    authedFrom(req)((u, screen) =>
      notifiers.find(id).flatMap {
        case None => err(ErrorCode.NotifierNotFound)
        case cur => body[NotifierReq](req)(r =>
            prepare(u, screen, id, cur, r).flatMap(done(_)((n, s) =>
              notifiers.save(id, create = false, n, s).flatMap(_.fold(err(ErrorCode.NotifierNotFound))(x =>
                dropHook(u, cur, Some(x.config)) *> Ok(x.dto)
              ))
            ))
          )
      }
    )

  private def deleteNotifier(req: Request[IO], id: UUID): IO[Response[IO]] =
    authed(req)(u =>
      notifiers.find(id).flatMap(cur =>
        notifiers.delete(id).ifM(dropHook(u, cur, None) *> NoContent(), err(ErrorCode.NotifierNotFound))
      )
    )

  /** 試しに送る（全ノードで、通知先ごとに10秒に1回まで. 宛先へ大量に送らせない）. */
  private def postNotifierTest(req: Request[IO], id: UUID): IO[Response[IO]] =
    authed(req)(_ =>
      notifiers.find(id).flatMap {
        case None => err(ErrorCode.NotifierNotFound)
        case Some(n) =>
          notifiers.tryTest(id).ifM(
            senders.send(n, senders.testPayload(n)).attempt.flatMap {
              case Right(_) => NoContent()
              case Left(e) => err(ErrorCode.NotifierTestSendFailed, s"送れませんでした: ${Senders.describe(e)}")
            },
            err(ErrorCode.NotifierTestTooFrequent)
          )
      }
    )

  // ------------------------------------------------------------------ 入力の確かめ

  /** 入力の誤り（400）. */
  private def invalid(m: String): AppError = AppError(ErrorCode.InvalidInput, Some(m))

  /** 結果が Right なら f、Left ならそのエラー. */
  private def done[A](e: Either[AppError, A])(f: A => IO[Response[IO]]): IO[Response[IO]] =
    e.fold(Errors.respond(_), f)

  /**
   * 通知先の入力を確かめ、秘密の値を暗号化する（None なら今のまま）. current は変える前の通知先（作るときは None）.
   * 種類や skereru の URL を変えるときは、秘密の値を入れ直してもらう（今の API キー・URL を別の送り先へ送らせないため）.
   */
  private def validNotifier(id: UUID,
                            r: NotifierReq,
                            current: Option[NotifierRow]): Either[String, (NotifierReq, Option[String])] = {
    val secret = r.secret.map(_.trim).filter(_.nonEmpty)
    for {
      name <- Check.name(r.name)
      _ <- Either.cond(r.monitorIds.size <= 1000, (), "選べる監視は1000件までです")
      _ <- Either.cond(NotifierKind.all.contains(r.kind), (), s"種類は ${NotifierKind.all.mkString("・")} のどれかです")
      // stui のチャンネル: トークンで投稿するなら秘密の値は使わない（前の受信 Webhook の URL は消す）. 投稿する人・作る Webhook は prepare で決める
      stuiCh = r.kind == NotifierKind.Stui && r.config.channelId.isDefined
      res <- if stuiCh then Right((NotifierConfig(channelId = r.config.channelId), Option.unless(r.hook)("")))
      else secretNotifier(id, r, current, secret)
    } yield (r.copy(name = name, config = res._1, secret = None), res._2)
  }

  /** 秘密の値（受信 Webhook の URL・skereru の API キー・Webhook の URL）で送る通知先. */
  private def secretNotifier(id: UUID,
                             r: NotifierReq,
                             current: Option[NotifierRow],
                             secret: Option[String]): Either[String, (NotifierConfig, Option[String])] =
    for {
      _ <- if r.kind == NotifierKind.Skereru then secret.traverse_(s => Either.cond(s.length <= 500, (), "APIキーが長すぎます"))
      else secret.traverse_(Check.httpUrl(_, NotifierKind.secretLabel(r.kind)))
      cfg <- if r.kind != NotifierKind.Skereru then Right(NotifierConfig())
      else
        for {
          base <- Check.httpUrl(r.config.baseUrl, "skereru の URL")
          from <- Either.cond(r.config.from.contains("@"), r.config.from.trim, "差出人のメールアドレスを入れてください")
          to = r.config.to.map(_.trim).filter(_.nonEmpty).distinct
          _ <- Either.cond(to.nonEmpty && to.size <= 50 && to.forall(_.contains("@")), (), "宛先のメールアドレスを入れてください（50件まで）")
        } yield NotifierConfig(base.stripSuffix("/"), from, to)
      keep = current.exists(c => c.kind == r.kind && c.config.baseUrl == cfg.baseUrl && c.secret.nonEmpty)
      _ <- Either.cond(
        secret.isDefined || keep,
        (),
        if current.isEmpty then s"${NotifierKind.secretLabel(r.kind)}を入れてください"
        else s"種類や送り先を変えるときは、${NotifierKind.secretLabel(r.kind)}も入れ直してください"
      )
      enc <- secret.traverse(s => box.toRight(NotifierRoutes.NoSecret).map(_.encrypt(s, SecretBox.notifier(id))))
    } yield (cfg, enc)

  /**
   * 通知先の入力を確かめ、stui のチャンネルなら投稿する人・受信 Webhook を決める. (保存する内容, 秘密の値（None なら今のまま）).
   * screen は画面（Cookie のセッション）からの要求か.
   */
  private def prepare(u: User,
                      screen: Boolean,
                      id: UUID,
                      current: Option[NotifierRow],
                      r: NotifierReq): IO[Either[AppError, (NotifierReq, Option[String])]] =
    validNotifier(id, r, current) match {
      case Left(e) => IO.pure(Left(invalid(e)))
      case Right((n, enc)) => n.config.channelId match {
          case None => IO.pure(Right((n, enc)))
          case Some(ch) if r.hook => stuiHook(u, screen, id, current, n, ch)
          case Some(_) => stuiOwner(u, screen, current, n).map(_.map(_ -> enc))
        }
    }

  /** stui のチャンネルを新しく選ぶ・替えるのは、画面からだけ. */
  private def fromScreen[A](screen: Boolean)(io: => IO[Either[AppError, A]]): IO[Either[AppError, A]] =
    if screen then io else IO.pure(Left(AppError(ErrorCode.StuiChannelNotFromScreen, None)))

  private val NotSelectable = "そのチャンネルは選べません（stui で参加しているチャンネルから選んでください）"

  /**
   * stui のチャンネルに、受信 Webhook を作って送る通知先. 前と同じチャンネルの Webhook なら、そのまま使う.
   * 作れるのは、変えた人がそのチャンネルの管理者のときだけ（stui も確かめる）. 作った URL は秘密の値として暗号化して保存する.
   */
  private def stuiHook(u: User,
                       screen: Boolean,
                       id: UUID,
                       current: Option[NotifierRow],
                       n: NotifierReq,
                       ch: UUID): IO[Either[AppError, (NotifierReq, Option[String])]] =
    current.filter(c =>
      c.kind == NotifierKind.Stui && c.config.stuiHook && c.config.channelId.contains(ch) && c.secret.nonEmpty
    ) match {
      case Some(c) => IO.pure(Right((n.copy(config = c.config), None)))
      case None =>
        fromScreen(screen) {
          (stui, box) match {
            case (None, _) => IO.pure(Left(invalid("stui との連携が設定されていません")))
            case (_, None) => IO.pure(Left(invalid(NotifierRoutes.NoSecret)))
            case (Some(s), Some(b)) =>
              s.channels(u.id).flatMap {
                case Left(e) => IO.pure(Left(invalid(e)))
                case Right(cs) => cs.find(_.id == ch) match {
                    case None => IO.pure(Left(invalid(NotSelectable)))
                    case Some(c) if !c.admin => IO.pure(Left(invalid("受信 Webhook を作れるのは、チャンネルの管理者だけです")))
                    case Some(c) => s.createHook(u.id, ch, n.name).map(_.bimap(
                        invalid,
                        (hookId, url) =>
                          (
                            n.copy(config =
                              NotifierConfig(channelId = Some(ch), channelName = c.name, hookId = Some(hookId))
                            ),
                            Some(b.encrypt(url, SecretBox.notifier(id)))
                          )
                      ))
                  }
              }
          }
        }
    }

  /** 前に作った受信 Webhook を、使わなくなったら消す（消した人がチャンネルの管理者のときだけ消せる. 消せなくても続ける）. */
  private def dropHook(u: User, before: Option[NotifierRow], after: Option[NotifierConfig]): IO[Unit] =
    (stui, before.flatMap(_.config.hookId).filterNot(h => after.exists(_.hookId.contains(h)))).tupled.traverse_(
      (s, h) => s.deleteHook(u.id, h)
    )

  /**
   * stui のチャンネルを選んだ通知先の、投稿する人（connectedBy）とチャンネルの名前を決める.
   * 前と同じチャンネルで、前に選んだ人がまだ連携していれば、その人のまま（ほかの人が監視の選択だけを変えられるように）.
   * そうでなければ、変えた人が連携していて、そのチャンネルに参加している必要がある（その人のトークンで投稿する. 画面からだけ）.
   */
  private def stuiOwner(u: User,
                        screen: Boolean,
                        current: Option[NotifierRow],
                        n: NotifierReq): IO[Either[AppError, NotifierReq]] =
    n.config.channelId match {
      case None => IO.pure(Right(n))
      case Some(ch) =>
        val prev = current.filter(c => c.kind == NotifierKind.Stui && c.config.channelId.contains(ch)).flatMap(c =>
          c.config.connectedBy.map(_ -> c.config)
        )
        (stui, prev).tupled.fold(IO.pure(false))((s, p) => s.connected(p._1)).flatMap {
          case true => IO.pure(Right(n.copy(config = prev.get._2)))
          case false =>
            fromScreen(screen) {
              stui.fold(IO.pure(Left("stui との連携が設定されていません")))(_.channels(u.id)).map(_.flatMap(cs =>
                cs.find(_.id == ch).toRight(NotSelectable).map(c =>
                  n.copy(config =
                    NotifierConfig(channelId = Some(c.id), channelName = c.name, connectedBy = Some(u.id))
                  )
                )
              ).leftMap(invalid))
            }
        }
    }
}

object NotifierRoutes {
  val NoSecret: String = AppSecret.required("通知先の秘密の値を保存する")
}
