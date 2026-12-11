// コードのシンタックスハイライト（lowlight = highlight.js）。言語定義は大きいので、初めて使うときに別のファイルとして読み込む。
// Scala.js の画面（parts/Highlight.scala）が window.spwHighlight を使う。
import { createLowlight } from 'lowlight'

const lowlight = createLowlight()
let loading = null

const load = () => (loading ??= import('./langs.js').then((m) => lowlight.register(m.grammars)))

const esc = (s) => s.replace(/[&<>"]/g, (c) => ({ '&': '&amp;', '<': '&lt;', '>': '&gt;', '"': '&quot;' })[c])

/**
 * lowlight の結果（hast）を行ごとの HTML にする。行をまたぐ要素（複数行のコメント・文字列）は、行ごとに閉じて開き直す。
 */
function toLines(tree) {
  const lines = []
  let cur = ''
  const open = [] // 今開いている span のクラス
  const startLine = () => { cur = open.map((c) => `<span class="${c}">`).join('') }
  const endLine = () => { lines.push(cur + '</span>'.repeat(open.length)) }
  const walk = (n) => {
    if (n.type === 'text') {
      const parts = n.value.split('\n')
      parts.forEach((p, i) => {
        if (i > 0) { endLine(); startLine() }
        cur += esc(p)
      })
    } else {
      const cls = esc([].concat(n.properties?.className ?? []).join(' '))
      if (cls) { open.push(cls); cur += `<span class="${cls}">` }
      ;(n.children ?? []).forEach(walk)
      if (cls) { open.pop(); cur += '</span>' }
    }
  }
  startLine()
  tree.children.forEach(walk)
  endLine()
  return lines
}

/** 色を付けるのはこの大きさまで（大きいファイルは画面が重くなるので、そのまま出す）。 */
const MaxChars = 1_000_000

/**
 * lines（行の配列）を、言語 lang として色を付けた行ごとの HTML にする。
 * 言語が分からない・大きすぎる・失敗したときは null（呼び出し側はそのまま出す）。
 */
export async function highlightLines(lang, lines) {
  if (!lang) return null
  const text = lines.join('\n')
  if (text.length > MaxChars) return null
  await load()
  if (!lowlight.registered(lang)) return null
  try {
    const out = toLines(lowlight.highlight(lang, text))
    return out.length === lines.length ? out : null
  } catch {
    return null
  }
}

window.spwHighlight = { lines: highlightLines }
