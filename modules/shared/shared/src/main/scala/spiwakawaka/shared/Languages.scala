package spiwakawaka.shared

/**
 * ファイルの名前からシンタックスハイライトの言語（highlight.js の名前）を決める。
 * サーバー（ファイルの DTO）と画面（差分）で使う。言語定義は frontend/src/langs.js に揃える。
 */
object Languages {
  private val byExt = Map(
    "scala" -> "scala",
    "sc" -> "scala",
    "sbt" -> "scala",
    "java" -> "java",
    "kt" -> "kotlin",
    "kts" -> "kotlin",
    "groovy" -> "groovy",
    "gradle" -> "groovy",
    "js" -> "javascript",
    "mjs" -> "javascript",
    "cjs" -> "javascript",
    "jsx" -> "javascript",
    "ts" -> "typescript",
    "tsx" -> "typescript",
    "mts" -> "typescript",
    "json" -> "json",
    "yml" -> "yaml",
    "yaml" -> "yaml",
    "md" -> "markdown",
    "markdown" -> "markdown",
    "html" -> "xml",
    "htm" -> "xml",
    "xml" -> "xml",
    "svg" -> "xml",
    "st" -> "xml",
    "vue" -> "xml",
    "css" -> "css",
    "scss" -> "scss",
    "less" -> "less",
    "sql" -> "sql",
    "graphql" -> "graphql",
    "gql" -> "graphql",
    "sh" -> "bash",
    "bash" -> "bash",
    "zsh" -> "bash",
    "ps1" -> "powershell",
    "py" -> "python",
    "rb" -> "ruby",
    "pl" -> "perl",
    "lua" -> "lua",
    "r" -> "r",
    "go" -> "go",
    "rs" -> "rust",
    "c" -> "c",
    "h" -> "c",
    "cpp" -> "cpp",
    "cc" -> "cpp",
    "hpp" -> "cpp",
    "m" -> "objectivec",
    "cs" -> "csharp",
    "vb" -> "vbnet",
    "php" -> "php",
    "swift" -> "swift",
    "dart" -> "dart",
    "ex" -> "elixir",
    "exs" -> "elixir",
    "hs" -> "haskell",
    "proto" -> "protobuf",
    "toml" -> "ini",
    "ini" -> "ini",
    "conf" -> "ini",
    "cfg" -> "ini",
    "properties" -> "properties",
    "diff" -> "diff",
    "patch" -> "diff",
    "mk" -> "makefile"
  )

  def of(path: String): Option[String] = {
    val name = path.split('/').last.toLowerCase
    if (name == "dockerfile" || name.startsWith("dockerfile.") || name.endsWith(".dockerfile")) Some("dockerfile")
    else if (name == "makefile" || name == "gnumakefile") Some("makefile")
    else name.split('.').lastOption.filter(_ => name.contains('.')).flatMap(byExt.get)
  }
}
