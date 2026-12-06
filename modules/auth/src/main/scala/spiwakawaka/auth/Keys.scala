package spiwakawaka.auth

/** spiwakawaka のアクセストークン（Git の操作のパスワードを兼ねる. spw_ で始まる）. */
object ApiKeys extends sbirds.auth.ApiKeys("spw_")

/** CI のジョブのトークン（ジョブの実行中だけ有効. spwj_ で始まる）. */
object JobTokens extends sbirds.auth.ApiKeys("spwj_")

/** ランナーのトークン（登録の後にランナーが使う. spwr_ で始まる）と、登録トークン（spwreg_）. */
object RunnerTokens extends sbirds.auth.ApiKeys("spwr_")
object RunnerRegTokens extends sbirds.auth.ApiKeys("spwreg_")
