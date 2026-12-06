package spiwakawaka.web

import org.scalajs.dom

import scala.concurrent.Future
import scala.scalajs.concurrent.JSExecutionContext.Implicits.queue
import scala.scalajs.js
import scala.scalajs.js.JSConverters.*

/** コードのシンタックスハイライト（frontend/src/highlight.js が置く window.spwHighlight を使う）. */
object Highlight {

  // main.js が置くので、window のプロパティとして読む
  private def lib: Option[js.Dynamic] =
    dom.window.asInstanceOf[js.Dynamic].spwHighlight.asInstanceOf[js.UndefOr[js.Dynamic]].toOption

  /** 行ごとに色を付けた HTML（言語が分からない・大きすぎるときは None. そのときは [[escape]] で出す）. */
  def lines(lang: Option[String], texts: Seq[String]): Future[Option[Vector[String]]] =
    (lang, lib) match {
      case (Some(l), Some(h)) if texts.nonEmpty =>
        h.lines(l, texts.toJSArray).asInstanceOf[js.Promise[js.Any]].toFuture
          .map(r => Option(r).filterNot(js.isUndefined).map(_.asInstanceOf[js.Array[String]].toVector))
          .recover { case _ => None }
      case _ => Future.successful(None)
    }

  def escape(s: String): String = s.replace("&", "&amp;").replace("<", "&lt;").replace(">", "&gt;")
}
