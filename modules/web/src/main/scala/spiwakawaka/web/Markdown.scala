package spiwakawaka.web

import io.github.ondeoma.scalactive.routes.Router
import io.github.ondeoma.scalactive.components.ComponentManager.Directive
import org.scalajs.dom
import spiwakawaka.shared.*

import scala.scalajs.js

/**
 * Markdown の表示（frontend/src/markdown.js が置く window.spwMarkdown を使う. HTML は DOMPurify で消毒したもの）.
 * `<div class="md-body" v-html="html" v-markdown="html"></div>` のように付けると、コードブロックに色を付け、
 * リポジトリの中へのリンクを画面の中の移動にする.
 */
object Markdown {

  private def lib: Option[js.Dynamic] =
    dom.window.asInstanceOf[js.Dynamic].spwMarkdown.asInstanceOf[js.UndefOr[js.Dynamic]].toOption

  /**
   * text を HTML にする. file は Markdown のファイルのパス（相対パスの基準）. 相対のリンクはファイル・ディレクトリの画面へ、
   * 画像はそのままの中身（raw）へ向ける. 読み込み前なら、文字をそのまま出す.
   */
  def render(text: String, full: String, ref: String, file: String): String = lib match {
    case Some(m) =>
      val resolve: js.Function2[String, Boolean, String] = (rel, image) => {
        val (path, frag) =
          rel.span(c => c != '#' && c != '?') match { case (p, f) => (p, if (f.startsWith("#")) f else "") }
        val target = resolvePath(file, path)
        if (image) Api.rawUrl(full, ref, target)
        else if (path.endsWith("/") || !target.split('/').lastOption.exists(_.contains('.')))
          Paths.tree(full, ref, target) + frag
        else Paths.blob(full, ref, target) + frag
      }
      m.render(text, resolve).asInstanceOf[String]
    case None => "<pre>" + sbirds.shared.Html.escape(text) + "</pre>"
  }

  /** file と同じディレクトリを基準に rel を解き、リポジトリの中のパスにする（.. で上へ. 外へは出ない）. */
  def resolvePath(file: String, rel: String): String = {
    val base = file.split('/').filter(_.nonEmpty).dropRight(1).toList
    rel.split('/').foldLeft(base) {
      case (acc, "" | ".") => acc
      case (acc, "..") => acc.dropRight(1)
      case (acc, p) => acc :+ Paths.dec(p)
    }.mkString("/")
  }

  /** 描いた後の処理: コードブロックの色付けと、自分のサイトの中のリンクを画面の中で開くこと. */
  val directive: Directive[Any] = Directive((el, _) => {
    lib.foreach(_.highlightIn(el))
    val e = el.asInstanceOf[dom.html.Element]
    if (e.dataset.get("mdLinks").isEmpty) {
      e.dataset.update("mdLinks", "1")
      e.addEventListener(
        "click",
        (ev: dom.MouseEvent) => {
          val a = ev.target.asInstanceOf[dom.Element].closest("a[href]")
          if (a != null && !ev.ctrlKey && !ev.metaKey && !ev.shiftKey && ev.button == 0) {
            val url = new dom.URL(a.getAttribute("href"), dom.window.location.href)
            if (
              url.origin == dom.window.location.origin && a.getAttribute("target") == null &&
              !a.getAttribute("href").startsWith("#")
            ) {
              ev.preventDefault()
              Router.go(url.pathname + url.search + url.hash)
            }
          }
        }
      )
    }
  })
}

/** テンプレートの v-markdown. */
val markdown: Directive[Any] = Markdown.directive
