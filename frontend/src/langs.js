// ハイライトの言語定義（lowlight の common に、よく使うものを足す）。名前は spiwakawaka.shared.Languages と合わせる。
import { common } from 'lowlight'
import scala from 'highlight.js/lib/languages/scala'
import dockerfile from 'highlight.js/lib/languages/dockerfile'
import groovy from 'highlight.js/lib/languages/groovy'
import properties from 'highlight.js/lib/languages/properties'
import protobuf from 'highlight.js/lib/languages/protobuf'
import dart from 'highlight.js/lib/languages/dart'
import elixir from 'highlight.js/lib/languages/elixir'
import haskell from 'highlight.js/lib/languages/haskell'
import powershell from 'highlight.js/lib/languages/powershell'

export const grammars = { ...common, scala, dockerfile, groovy, properties, protobuf, dart, elixir, haskell, powershell }
