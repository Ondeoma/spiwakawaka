<script lang="scala">
import spiwakawaka.web.*
import spiwakawaka.web.parts.*
import spiwakawaka.shared.*

// リポジトリに結び付いたパッケージ（このリポジトリの CI が publish したもの、設定で結び付けたもの）
case class Props(full: String)

case class State(packages: RV[List[PackageDto]] = RV(Nil))

def initState() = State()

def mounted(s: State, props: Props): Unit = {
  pageTitle("パッケージ")
  Toasts.report(Api.repoPackages(props.full))(s.packages := _)
}
</script>

<template>
  <PackageList :packages="s.packages.mapC(identity)" empty="このリポジトリに結び付いたパッケージはありません（CI のジョブのトークンで publish すると結び付きます）" />
</template>
