<script lang="scala">
import spiwakawaka.web.*

// 見つからないページ（ルートに合わないパス）
case class Props(home: String = "/")

def mounted(props: Props): Unit = pageTitle("見つかりません")
</script>

<template>
  <div class="empty notfound">
    <p>ページが見つかりません。</p>
    <RouterLink :to="props.home">戻る</RouterLink>
  </div>
</template>

<style scoped>
.notfound { padding: 3rem 1rem; text-align: center; }
</style>
