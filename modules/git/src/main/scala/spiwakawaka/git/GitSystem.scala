package spiwakawaka.git

import org.eclipse.jgit.lib.Config
import org.eclipse.jgit.storage.file.FileBasedConfig
import org.eclipse.jgit.util.{FS, SystemReader}

/**
 * JGit がサーバーの環境（/etc/gitconfig・~/.gitconfig）を読まないようにする。
 * 読むと、サーバーの設定でふるまいが変わるうえ、システムの設定の場所を調べるために git コマンドを起動してしまう。
 */
object GitSystem {

  @volatile private var done = false

  def isolate(): Unit = synchronized {
    if !done then {
      SystemReader.setInstance(new SystemReader.Delegate(SystemReader.getInstance()) {
        override def openSystemConfig(parent: Config, fs: FS): FileBasedConfig = empty(parent, fs)
        override def openUserConfig(parent: Config, fs: FS): FileBasedConfig = empty(parent, fs)
        override def openJGitConfig(parent: Config, fs: FS): FileBasedConfig = empty(parent, fs)
      })
      done = true
    }
  }

  private def empty(parent: Config, fs: FS): FileBasedConfig =
    new FileBasedConfig(parent, null, fs) {
      override def load(): Unit = ()
      override def save(): Unit = ()
      override def isOutdated(): Boolean = false
      override def toString: String = "空の設定"
    }
}
