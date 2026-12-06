package spiwakawaka.web

/**
 * 直前の 1 つだけを覚える計算（部品ごとに State に持たせる）。同じもの（eq）を渡されたら計算し直さない。
 * 画面の関数は描き直しのたびに呼ばれるので、一覧の索引づくりや本文の解析を繰り返さないために使う。
 */
final class Memo[K <: AnyRef, V](f: K => V) {
  private var key: Option[K] = None
  private var value: Option[V] = None

  def apply(k: K): V = (key, value) match {
    case (Some(x), Some(v)) if x eq k => v
    case _ =>
      val v = f(k)
      key = Some(k)
      value = Some(v)
      v
  }
}
