package spiwakawaka.shared

import io.circe.{Decoder, Encoder}

// 横断のコード検索（docs/design.md の 15 章）

/** 結果の 1 行。hit は合った行（ほかは前後の行）、marks は合ったところ（text の中の [始め, 終わり)）。 */
final case class CodeLineDto(line: Int, text: String, hit: Boolean, marks: List[(Int, Int)]) derives Encoder.AsObject,
    Decoder

/** 合ったファイル。hits は合った行の数、more はそのうち返さなかった行の数。 */
final case class CodeHitDto(repo: String,
                            branch: String,
                            path: String,
                            lang: String,
                            lines: List[CodeLineDto],
                            hits: Int,
                            more: Int) derives Encoder.AsObject, Decoder

/** リポジトリごとの、合ったファイルの数と合った数。 */
final case class RepoHitsDto(repo: String, files: Int, hits: Int) derives Encoder.AsObject, Decoder

/** 定義（シンボル）。container は入れ物（class・object など）。 */
final case class SymbolDto(repo: String,
                           branch: String,
                           path: String,
                           line: Int,
                           name: String,
                           kind: String,
                           container: Option[String],
                           lang: String,
                           text: String) derives Encoder.AsObject, Decoder

/**
 * 文字列・使用箇所の検索の結果。files は合ったファイルの数（capped なら上限で数えるのをやめた）、page・more はページ送り、
 * repos はリポジトリごとの数、definitions は使用箇所の検索で探した名前の定義、pending は索引をまだ作っていない・作り直している
 * リポジトリ（結果に入らないか古いことがある）、scanned は索引を使わずにツリーをたどった（索引の無いブランチ）。
 */
final case class CodeSearchDto(query: String,
                               files: Int,
                               capped: Boolean,
                               page: Int,
                               more: Boolean,
                               hits: List[CodeHitDto],
                               repos: List[RepoHitsDto],
                               definitions: List[SymbolDto],
                               pending: List[String],
                               notes: List[String],
                               scanned: Boolean) derives Encoder.AsObject, Decoder

/** 定義の検索の結果。 */
final case class SymbolSearchDto(query: String,
                                 symbols: List[SymbolDto],
                                 page: Int,
                                 more: Boolean,
                                 pending: List[String])
  derives Encoder.AsObject, Decoder

/** 索引にしたブランチの状態（state は ready・pending〈まだ〉・indexing〈作っている〉・error）。 */
final case class SearchRefDto(branch: String,
                              sha: Option[String],
                              indexedAt: Option[Timestamp],
                              files: Int,
                              bytes: Long,
                              skipped: Int,
                              symbols: Int,
                              state: String,
                              error: Option[String]) derives Encoder.AsObject, Decoder

/** リポジトリの索引の設定（既定のブランチのほかに索引にするブランチ）と状態。 */
final case class SearchIndexDto(branches: List[String], refs: List[SearchRefDto]) derives Encoder.AsObject, Decoder

final case class SearchSettingsReq(branches: List[String]) derives Encoder.AsObject, Decoder
