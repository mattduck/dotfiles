"""Run the public commands in disposable homes, never against the active checkout."""

import fcntl
import os
from pathlib import Path
import shutil
import socket
import subprocess
import tempfile
import unittest


def write(path, text="default"):
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_text(text)
    return path


class Home(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        self.base = Path(tmp.name).resolve()
        self.home = self.base / "home/example"
        self.home.mkdir(parents=True)
        self.repo = self.home / "src/config"
        self.local = self.home / ".dotfiles-local"
        self.state = self.home / ".local/state/dotfiles"
        self.env = {
            "HOME": str(self.home),
            "PATH": os.environ["PATH"],
            "DOTFILES": str(self.repo),
            "GIT_CONFIG_GLOBAL": os.devnull,
            "GIT_CONFIG_NOSYSTEM": "1",
            "XDG_CONFIG_HOME": str(self.home / ".config"),
            "XDG_STATE_HOME": str(self.home / ".local/state"),
            "TMPDIR": str(self.base),
        }
        (self.repo / "bin").mkdir(parents=True)
        for name in (
            "dotfiles.py",
            ",dotfiles-install",
            ",dotfiles-add",
            ",dotfiles-combine",
        ):
            shutil.copy2(
                Path(__file__).resolve().parents[1] / "bin" / name, self.repo / "bin"
            )
        write(self.repo / "vim/vimrc.symlink")
        write(self.repo / "vim/vim.symlink/inner.symlink")
        write(self.repo / "emacs.2023.symlink/init.el")
        write(self.repo / "emacs.d.symlink/init.el")
        self.config = self.repo / "config.symlink"
        self.markers = self.repo / "config.symlink-root"
        for root, name, marker in (
            ("claude", "settings.json", "settings.symlink.json"),
            ("codex", "config.toml", "config.symlink.toml"),
            ("config", "pep8", "pep8.symlink"),
            ("config", "one/config", "one/config.symlink"),
            ("config", "two/config", "two/config.symlink"),
        ):
            source = write(self.repo / (root + ".symlink-root") / marker)
            source.chmod(0o750)
            old = self.repo / (root + ".symlink") / name
            old.parent.mkdir(parents=True, exist_ok=True)
            old.symlink_to(os.path.relpath(source, old.parent))
        (self.config / "flake8").symlink_to("pep8")
        (self.markers / "flake8.symlink").symlink_to("pep8.symlink")
        for name in ("md-commit", "md-squash"):
            write(self.repo / "agents/skills" / name / "SKILL.md")
            (self.repo / "claude.symlink/skills").mkdir(exist_ok=True)
            (self.repo / "claude.symlink/skills" / name).symlink_to(
                "../../agents/skills/" + name
            )
        self.git("init", "-q")
        self.git("add", ".")
        write(self.repo / ".gitignore", "config.symlink/*\n")
        self.git("add", ".gitignore")
        self.commit()
        self.live = self.home / ".config"

    def git(self, *args):
        return subprocess.check_output(
            ["git", "-C", self.repo, *args], env=self.env
        ).decode()

    def commit(self):
        self.git(
            "-c",
            "user.name=Example",
            "-c",
            "user.email=test@example.org",
            "commit",
            "-qm",
            "fixture",
        )

    def command(self, *args, tool="install", fails=False):
        result = subprocess.run(
            [self.repo / "bin" / (",dotfiles-" + tool), *args],
            cwd=self.home,
            env=self.env,
            capture_output=True,
            text=True,
        )
        self.assertEqual(bool(result.returncode), fails, result.stdout + result.stderr)
        return result.stdout + result.stderr

    def inject(self, code):
        write(self.base / "sitecustomize.py", "import os, pathlib\n" + code)
        self.env["PYTHONPATH"] = str(self.base)

    def test_markers_ignore_tracking_and_editor_files(self):
        root = self.repo / "nested/example.symlink-root"
        source = write(root / "deep/init.symlink.vim")
        suffix = write(root / "deep/other.vim.symlink")
        top = write(self.repo / "misc/top.symlink.conf")
        write(root / "tracked")
        self.git("add", "nested/example.symlink-root/tracked")
        write(root / "whole.symlink/inside.symlink")
        for name in (
            "#init.symlink.vim#",
            ".#init.symlink.vim",
            "init.symlink.vim~",
            ".init.symlink.vim.swp",
            "init.symlink.vim.bak",
            "init.symlink.vim.tmp",
        ):
            write(root / "deep" / name)
        self.command()
        live = self.home / ".example"
        self.assertEqual((live / "deep/init.vim").resolve(), source)
        self.assertEqual((live / "deep/other.vim").resolve(), suffix)
        self.assertEqual((self.home / ".top.conf").resolve(), top)
        self.assertEqual(len(list((live / "deep").iterdir())), 2)
        self.assertFalse((live / "tracked").exists())
        self.assertTrue((live / "whole").is_symlink())
        self.assertFalse((self.home / ".inside").exists())
        extra = write(live / "deep/file.tar.gz")
        self.command(extra, tool="add")
        self.assertEqual(extra.resolve(), root / "deep/file.tar.symlink.gz")
        self.command("--check")

    def test_invalid_markers(self):
        invalid = write(self.markers / "init.symlink.symlink.vim")
        self.assertIn("Multiple symlink markers", self.command(fails=True))
        invalid.unlink()
        write(self.markers / "init.symlink.vim")
        write(self.markers / "init.vim.symlink")
        self.assertIn("Duplicate", self.command(fails=True))
        self.assertFalse(self.live.exists())

    def test_previous_individual_link(self):
        self.live.mkdir()
        (self.live / "pep8").symlink_to(self.config / "pep8")
        self.command()
        self.assertEqual((self.live / "pep8").readlink(), self.markers / "pep8.symlink")
        self.command("--check")

    def test_preview(self):
        self.live.symlink_to(self.config)
        original = write(self.home / ".vimrc", "private")
        write(self.repo / "agents/instructions.md", "do not print this")
        preview = self.command("--dry-run")
        self.assertIn("Migrate", preview)
        self.assertIn("Estimated staging space", preview)
        self.assertIn("Back up", preview)
        self.assertIn("dotfiles_backup/", preview)
        self.assertIn("Include", preview)
        self.assertNotIn("do not print this", preview)
        self.assertEqual(original.read_text(), "private")
        self.assertTrue(self.live.is_symlink())
        self.assertFalse(self.state.exists())
        self.assertFalse((self.home / "dotfiles_backup").exists())
        self.assertFalse(self.local.exists())
        self.command("--check", "--dry-run", fails=True)
        self.command()
        journal = (self.state / "journal.json").stat()
        self.assertIn("Dry run complete", self.command("--dry-run"))
        self.assertEqual(journal, (self.state / "journal.json").stat())

    def test_preview_lists_all_special_files(self):
        self.live.symlink_to(self.config)
        # Use short relative bind addresses even with long macOS temp paths.
        before = Path.cwd()
        try:
            os.chdir(self.config)
            with socket.socket(socket.AF_UNIX) as sock:
                sock.bind("active.sock")
                sock.listen()
                with socket.socket(socket.AF_UNIX) as stale:
                    stale.bind("stale.sock")
                os.mkfifo("pipe")
                report = self.command("--dry-run", fails=True)
                for name in ("active.sock", "stale.sock", "pipe"):
                    self.assertIn(name, report)
                    self.assertTrue(Path(name).exists())
                self.assertIn("active or unverified Unix socket", report)
                self.assertIn("Omit stale Unix socket", report)
                self.assertTrue(self.live.is_symlink())
                self.assertFalse(self.state.exists())
        finally:
            os.chdir(before)

    def test_socket_migration(self):
        self.live.symlink_to(self.config)
        folder = self.config / ("long-path-" * 12)
        folder.mkdir()
        write(folder / "-odd\nname", "keep").chmod(0o640)
        (folder / "alias").symlink_to("-odd\nname")
        before = Path.cwd()
        try:
            os.chdir(folder)
            for kind in (socket.SOCK_DGRAM, socket.SOCK_STREAM):
                with socket.socket(socket.AF_UNIX, kind) as sock:
                    sock.bind(kind.name)
                    self.assertIn(
                        "blocks migration", self.command("--dry-run", fails=True)
                    )
                    self.assertIn("blocks migration", self.command(fails=True))
                    self.assertTrue(self.live.is_symlink())
                    self.assertTrue(Path(kind.name).is_socket())
            preview = self.command("--dry-run")
            self.assertEqual(preview.count("Omit stale Unix socket"), 2)
            self.assertTrue(self.live.is_symlink())
            self.command()
            self.command("--check")
            dest = self.live / folder.name
            for name in ("SOCK_DGRAM", "SOCK_STREAM"):
                self.assertTrue(Path(name).is_socket())
                self.assertFalse((dest / name).exists())
            self.assertEqual((dest / "alias").read_text(), "keep")
            self.assertEqual((dest / "alias").stat().st_mode & 0o777, 0o640)
            with socket.socket(socket.AF_UNIX) as restarted:
                os.chdir(dest)
                restarted.bind("SOCK_STREAM")
                restarted.listen()
        finally:
            os.chdir(before)

    def test_fresh_priority_and_prune(self):
        self.command("--check", fails=True)
        self.assertFalse(self.state.exists())
        self.command()
        self.assertFalse((self.home / ".inner").exists())
        self.assertEqual(
            (self.home / ".emacs.d").resolve(), self.repo / "emacs.2023.symlink"
        )
        for root in (".claude", ".codex", ".config", ".agents/skills"):
            self.assertFalse((self.home / root).is_symlink())
        for name in ("md-commit", "md-squash"):
            for root in (".claude", ".agents"):
                self.assertEqual(
                    (self.home / root / "skills" / name).resolve(),
                    self.repo / "agents/skills" / name,
                )
        journal = (self.state / "journal.json").stat()
        self.command("--check")
        self.command()
        self.assertEqual(journal.st_ino, (self.state / "journal.json").stat().st_ino)
        first = write(self.local / "2-test/.vimrc")
        last = write(self.local / "10-other/.vimrc")
        extra = write(self.local / "2-test/.extra")
        for expected in (last, first, self.repo / "vim/vimrc.symlink"):
            self.command()
            self.assertEqual((self.home / ".vimrc").resolve(), expected)
            if expected != self.repo / "vim/vimrc.symlink":
                expected.unlink()
        extra.unlink()
        self.command()
        self.assertFalse((self.home / ".extra").is_symlink())
        write(self.local / "2-test/.vim/nested")
        self.command(fails=True)
        self.assertFalse((self.repo / "vim/vim.symlink/nested").exists())
        shutil.rmtree(self.local / "2-test/.vim")
        (self.local / "02-duplicate").mkdir()
        self.command(fails=True)

    def test_preserved_order_and_conflicts(self):
        root = self.home / ".claude"
        root.symlink_to(self.repo / "claude.symlink")
        write(root / "CLAUDE.md", "active")
        write(self.repo / "agents/instructions.md", "default")
        write(self.local / "20-example/agents/claude.md", "later")
        other = self.local / "0-other"
        other.mkdir()
        self.assertIn("Priority 0 already in use", self.command(fails=True))
        other.rmdir()
        conflict = write(self.local / "00-preserved/agents/claude.md", "different")
        self.assertIn("Conflict at", self.command(fails=True))
        self.assertTrue(root.is_symlink())
        self.assertEqual(conflict.read_text(), "different")
        conflict.unlink()
        self.command()
        self.assertEqual(
            (root / "CLAUDE.md").read_text(), "default\n\nactive\n\nlater\n"
        )
        self.command("--check")
        self.command("--check", tool="combine")

    def test_lock_and_legacy_import(self):
        lock = os.open(self.home, os.O_RDONLY)
        try:
            fcntl.flock(lock, fcntl.LOCK_EX)
            self.command(fails=True)
            self.assertFalse(self.live.exists())
        finally:
            os.close(lock)
        inputs = self.local / "30-example/agents"
        write(inputs / "legacy.json", '{"import":"@shared"}')
        fragment = write(inputs / "claude.md", "@wrong\nlocal")
        self.assertIn("Unexpected import", self.command(fails=True))
        write(fragment, "@shared\nlocal")
        self.command()
        self.assertEqual((self.home / ".claude/CLAUDE.md").read_text(), "local\n")

    def test_mixed_migration_and_rollback(self):
        for name in ("config", "claude", "codex"):
            (self.home / ("." + name)).symlink_to(self.repo / (name + ".symlink"))
        write(self.repo / "claude.symlink/CLAUDE.md", "private")
        write(self.repo / "claude.symlink/skills/.trash/z")
        write(self.repo / "claude.symlink/skills/synced/z")
        write(self.config / "one/private", "machine")
        (self.config / ".empty").mkdir()
        (self.config / "outside").symlink_to("../vim/vimrc.symlink")
        (self.config / "AppSupport").symlink_to(self.home / "Library")
        override = write(self.local / "90-local/.config/pep8", "private")
        self.command()
        self.assertEqual((self.live / "flake8").readlink(), Path("pep8"))
        self.assertEqual((self.live / "flake8").resolve(), override)
        self.assertEqual(
            (self.live / "outside").resolve(), self.repo / "vim/vimrc.symlink"
        )
        self.assertEqual((self.live / "AppSupport").readlink(), self.home / "Library")
        self.assertEqual((self.live / "one/private").read_text(), "machine")
        self.assertTrue((self.live / ".empty").is_dir())
        self.assertEqual((self.live / "two/config").stat().st_mode & 0o777, 0o750)
        self.assertEqual((self.home / ".claude/CLAUDE.md").read_text(), "private\n")
        self.assertTrue((self.home / ".claude/skills/.trash/z").exists())
        write(self.live / "later")
        self.assertFalse((self.config / "later").exists())
        override.unlink()
        self.command()
        self.command("--check")
        self.live.rename(self.home / "saved")
        self.live.symlink_to(self.config)
        self.assertEqual((self.live / "one/private").read_text(), "machine")
        self.assertTrue((self.home / "saved/later").exists())

    def test_backup_failure_and_rename(self):
        for folder in ("one", "two"):
            write(self.live / folder / "config", "original").chmod(0o640)
        self.inject("""rename = os.replace
def fail(src, dst):
    if str(dst).endswith('/two/config'): raise OSError('injected')
    rename(src, dst)
os.replace = fail
""")
        self.assertIn("injected", self.command(fails=True))
        self.assertEqual((self.live / "two/config").read_text(), "original")
        del self.env["PYTHONPATH"]
        self.command()
        files = list((self.home / "dotfiles_backup").glob("*/.config/*/config"))
        self.assertEqual(len(files), 2)
        for path in files:
            self.assertEqual(path.read_text(), "original")
            self.assertEqual(path.stat().st_mode & 0o777, 0o640)
        write(self.live / "temp", "local").replace(self.live / "one/config")
        self.command("--check", fails=True)
        self.command(fails=True)
        self.assertEqual((self.live / "one/config").read_text(), "local")
        self.assertEqual((self.config / "one/config").read_text(), "default")
        write(self.home / ".dotfiles-skip", ".config/one/config\n")
        self.command()
        self.command("--check")

    def test_interrupted_switch_and_backup(self):
        self.live.symlink_to(self.config)
        write(self.home / ".vimrc", "before")
        self.inject("""rename = pathlib.Path.rename
def crash(self, dst):
    if self.name.startswith('.dotfiles-stage'): os._exit(77)
    return rename(self, dst)
pathlib.Path.rename = crash
""")
        self.command(fails=True)
        self.assertFalse(self.live.exists())
        self.command("--check", fails=True)
        self.assertFalse(self.live.exists())
        self.inject("""rename = pathlib.Path.rename
def crash(self, dst):
    result = rename(self, dst)
    if self.name == '.vimrc': os._exit(77)
    return result
pathlib.Path.rename = crash
""")
        self.command(fails=True)
        self.assertFalse((self.home / ".vimrc").exists())
        del self.env["PYTHONPATH"]
        self.command()
        self.command("--check")
        self.assertEqual(
            [p.read_text() for p in (self.home / "dotfiles_backup").glob("*/.vimrc")],
            ["before"],
        )

    def test_skills_and_documents(self):
        self.live.symlink_to(self.config)
        inputs = self.local / "20-example/agents"
        write(inputs / "instructions.md", "shared")
        write(inputs / "claude.md", "only here")
        original = write(inputs / "skills/sample/SKILL.md")
        variant = write(inputs / "skills-codex/sample/SKILL.md")
        self.assertIn("STALE", self.command())
        self.assertEqual(
            (self.home / ".claude/skills/sample").resolve(), original.parent
        )
        self.assertEqual(
            (self.home / ".agents/skills/sample").resolve(), variant.parent
        )
        doc = self.home / ".claude/CLAUDE.md"
        self.assertEqual(doc.read_text(), "shared\n\nonly here\n")
        self.assertEqual((self.home / ".codex/AGENTS.md").read_text(), "shared\n")
        other = write(self.local / "30-later/agents/skills/sample/SKILL.md")
        write(inputs / "instructions.md", "new")
        self.command("--check", tool="combine", fails=True)
        self.command(tool="combine")
        self.assertEqual(doc.read_text(), "new\n\nonly here\n")
        self.assertEqual(
            (self.home / ".agents/skills/sample").resolve(), variant.parent
        )
        self.command()
        self.assertEqual((self.home / ".agents/skills/sample").resolve(), other.parent)
        write(doc, "manual")
        self.command(fails=True)
        self.command(tool="combine", fails=True)
        self.assertEqual(doc.read_text(), "manual")
        write(doc, "new\n\nonly here\n")
        shutil.rmtree(self.local)
        self.command()
        self.assertFalse(doc.is_symlink())
        self.assertFalse((self.state / "agents/CLAUDE.md").exists())
        self.assertFalse((self.home / ".agents/skills/sample").is_symlink())

    def test_publication_failure_and_managed_file_drift(self):
        fragment = write(self.local / "20-example/agents/instructions.md", "first")
        self.command()
        write(fragment, "second")
        self.inject("""replace = os.replace
def fail(src, dst):
    if str(dst).endswith('/agents/AGENTS.md'): raise OSError('injected')
    return replace(src, dst)
os.replace = fail
""")
        self.assertIn("injected", self.command(tool="combine", fails=True))
        for doc in (".claude/CLAUDE.md", ".codex/AGENTS.md"):
            self.assertEqual((self.home / doc).read_text(), "first\n")
        del self.env["PYTHONPATH"]
        self.command(tool="combine")
        self.command("--check")
        (self.markers / "one/config.symlink").unlink()
        (self.markers / "one/config.symlink").symlink_to("missing")
        self.command(fails=True)
        self.assertTrue((self.live / "one/config").is_symlink())

    def test_conflicts_before_write(self):
        (self.home / ".local").symlink_to(self.repo)
        self.command(fails=True)
        (self.home / ".local").unlink()
        self.live.symlink_to(self.repo)
        self.command(fails=True)
        self.live.unlink()
        self.live.mkdir()
        (self.live / "one").symlink_to(self.repo)
        self.command(fails=True)
        (self.live / "one").unlink()
        (self.live / "pep8").symlink_to(self.repo)
        self.command(fails=True)
        (self.live / "pep8").unlink()
        inputs = self.local / "30-example/agents"
        inputs.mkdir(parents=True)
        (inputs / "skills").symlink_to(self.base / "missing")
        self.command(fails=True)
        (inputs / "skills").unlink()
        write(inputs / "skills-codex/orphan/SKILL.md")
        self.command(fails=True)
        self.assertFalse(self.state.exists())

        self.assertEqual(list(self.live.iterdir()), [])
        for path in (".claude", ".codex", ".agents", "dotfiles_backup"):
            self.assertFalse(os.path.lexists(self.home / path))

    def test_adopt_rollback_and_clone(self):
        self.command()
        first = write(self.live / "new/first", "user")
        first.chmod(0o750)
        second = write(self.home / ".example")
        write(self.live / "new/ignored")
        write(self.repo / "unrelated")
        self.git("add", "unrelated")
        self.command("--dry-run", first, tool="add")
        self.command(first, self.live, tool="add", fails=True)
        self.assertFalse((self.markers / "new/first.symlink").exists())
        self.inject("""rename = os.replace
def fail(src, dst):
    if str(dst).endswith('/.example'): raise OSError('injected')
    rename(src, dst)
os.replace = fail
""")
        self.assertIn("injected", self.command(first, second, tool="add", fails=True))
        self.assertFalse(first.is_symlink())
        self.assertEqual(first.read_text(), "user")
        self.assertEqual(self.git("diff", "--cached", "--name-only"), "unrelated\n")
        del self.env["PYTHONPATH"]
        self.command(first, second, tool="add")
        self.assertEqual(first.stat().st_mode & 0o777, 0o750)
        self.assertEqual(
            self.git("diff", "--cached", "--name-only").splitlines(),
            ["config.symlink-root/new/first.symlink", "example.symlink", "unrelated"],
        )
        self.command("--check")
        self.commit()
        clone = self.base / "newclone"
        self.git("clone", "-q", self.repo, clone)
        newhome = self.base / "Users/other"
        newhome.mkdir(parents=True)
        self.repo = clone
        self.home = newhome
        self.env.update(HOME=str(newhome), DOTFILES=str(clone))
        self.command()
        self.assertEqual((newhome / ".config/new/first").read_text(), "user")
        self.assertFalse((newhome / ".config/new/ignored").exists())


if __name__ == "__main__":
    unittest.main()
