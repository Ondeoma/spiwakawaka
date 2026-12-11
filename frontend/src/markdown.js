// Markdown の表示（README・.md のファイル）。リポジトリの中身は書き込みの権限があれば誰でも書けるので、
// marked で HTML にした後、DOMPurify でスクリプト・イベント属性などを取り除いてから画面に出す。
// Scala.js の画面（Markdown.scala）が window.spwMarkdown を使う。
import { marked } from 'marked'
import DOMPurify from 'dompurify'
import { highlightLines } from './highlight.js'

const external = (h) => /^[a-z][a-z0-9+.-]*:/i.test(h) || h.startsWith('//')

/**
 * text を HTML にする。resolve(相対パス, 画像か) は、リポジトリの中の相対パスを画面の URL にする（呼び出し側が決める）。
 * 見出しには、GitHub と同じ形の id を付ける（#使い方 のリンクで移れるように）。
 */
function render(text, resolve) {
  const html = marked.parse(text, { gfm: true, async: false })
  const frag = DOMPurify.sanitize(html, { RETURN_DOM_FRAGMENT: true })
  frag.querySelectorAll('a[href]').forEach((a) => {
    const h = a.getAttribute('href')
    if (external(h)) {
      a.setAttribute('target', '_blank')
      a.setAttribute('rel', 'noopener noreferrer')
    } else if (!h.startsWith('#') && !h.startsWith('/')) a.setAttribute('href', resolve(h, false))
  })
  frag.querySelectorAll('img[src]').forEach((img) => {
    const s = img.getAttribute('src')
    if (!external(s) && !s.startsWith('/') && !s.startsWith('data:')) img.setAttribute('src', resolve(s, true))
    img.setAttribute('loading', 'lazy')
  })
  const used = new Map()
  frag.querySelectorAll('h1, h2, h3, h4, h5, h6').forEach((h) => {
    const base = h.textContent.trim().toLowerCase().replace(/[^\p{L}\p{N}\s_-]/gu, '').replace(/\s+/g, '-')
    const n = used.get(base) ?? 0
    used.set(base, n + 1)
    h.id = n ? `${base}-${n}` : base
  })
  const div = document.createElement('div')
  div.appendChild(frag)
  return div.innerHTML
}

/** el の中のコードブロック（```言語）に色を付ける。 */
async function highlightIn(el) {
  for (const code of el.querySelectorAll('pre > code[class*="language-"]')) {
    if (code.dataset.hl) continue
    code.dataset.hl = '1'
    const lang = [...code.classList].find((c) => c.startsWith('language-'))?.slice(9)
    const out = await highlightLines(lang, code.textContent.replace(/\n$/, '').split('\n'))
    if (out) code.innerHTML = out.join('\n')
  }
}

window.spwMarkdown = { render, highlightIn }
