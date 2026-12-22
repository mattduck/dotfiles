"""Resolve home-relative defaults and local registrations before changing HOME."""

import argparse
import errno
import fcntl
import hashlib
import json
import os
from pathlib import Path
import re
import shutil
import socket
import stat
import subprocess
import sys
import tempfile
import uuid


HOME = Path.home().resolve(strict=True)
REPO = Path(os.environ.get("DOTFILES", Path(__file__).resolve().parents[1])).resolve(
    strict=True
)
LOCAL = HOME / ".dotfiles-local"
STATE = HOME / ".local/state/dotfiles"
BACKUPS = HOME / "dotfiles_backup"
SKIP = HOME / ".dotfiles-skip"
JOURNAL = STATE / "journal.json"
DOCS = {Path(".claude/CLAUDE.md"): "claude", Path(".codex/AGENTS.md"): "codex"}
ROOTS = (Path(".config"), Path(".claude"), Path(".codex"), Path(".agents/skills"))
IGNORE = {".git", ".DS_Store"}


def require(ok, message):
    if not ok:
        raise ValueError(message)


def present(path):
    return path.is_symlink() or path.exists()


def parents(base, path):
    """Check even missing ancestors. Never create a directory through a link."""
    for part in path.relative_to(base).parts:
        require(part != "..", f"Unsafe path {path}")
        base /= part
        require(
            not base.is_symlink() and (not base.exists() or base.is_dir()),
            f"Expected a real directory at {base}",
        )


def safe_home():
    for path in (LOCAL, STATE / "agents", BACKUPS):
        parents(HOME, path)
        require(not path.is_relative_to(REPO), f"Private path inside checkout: {path}")
    for path in (SKIP, JOURNAL):
        require(
            not path.is_symlink() and (not path.exists() or path.is_file()),
            f"Expected a real file at {path}",
        )


def git(*args):
    return subprocess.check_output(["git", "--literal-pathspecs", "-C", REPO, *args])


def digest(path):
    result = hashlib.sha256()
    with path.open("rb") as stream:
        for chunk in iter(lambda: stream.read(1024 * 1024), b""):
            result.update(chunk)
    return result.hexdigest()


def atomic(path, content):
    parents(HOME, path.parent)
    path.parent.mkdir(parents=True, exist_ok=True)
    with tempfile.NamedTemporaryFile(dir=path.parent, delete=False) as f:
        f.write(content)
        f.flush()
        os.fsync(f.fileno())
    os.replace(f.name, path)


def link(path, target):
    """Replace only a leaf, including a symlink to a directory."""
    parents(HOME, path.parent)
    path.parent.mkdir(parents=True, exist_ok=True)
    tmp = path.parent / (".link-" + uuid.uuid4().hex)
    tmp.symlink_to(target)
    try:
        os.replace(tmp, path)
        require(os.readlink(path) == target, f"Link verification failed at {path}")
    finally:
        tmp.unlink(missing_ok=True)


def validate(dest):
    path = HOME / dest
    require(
        not dest.is_absolute()
        and dest.parts
        and dest.parts[0].startswith(".")
        and ".." not in dest.parts
        and not IGNORE.intersection(dest.parts)
        and not path.is_relative_to(REPO),
        f"Unsafe destination {dest}",
    )
    for reserved in (LOCAL, STATE, SKIP, HOME / ".git", *(HOME / d for d in ROOTS)):
        require(not reserved.is_relative_to(path), f"Reserved destination {dest}")
    for reserved in (LOCAL, STATE, SKIP):
        require(not path.is_relative_to(reserved), f"Reserved destination {dest}")


def skipped(dest, skips):
    return any(
        dest.is_relative_to(item)
        or (item == Path(".codex") and dest.is_relative_to(".agents/skills"))
        for item in skips
    )


def read_skips(text=None):
    if text is None:
        text = SKIP.read_text() if SKIP.exists() else ""
    return {
        Path(value)
        for line in text.splitlines()
        if (value := line.partition("#")[0].strip())
    }


def checked_source(path):
    require(path.is_file() or path.is_dir(), f"Broken or unsupported source {path}")
    return path.resolve(strict=True)


MARKER = re.compile(r"\.symlink(?=\.|$)")
ROOT_SUFFIX = ".symlink-root"
# Keep old checkouts usable until their whole-directory links are migrated.
# These trees may contain private state. Never scan them for declarations.
LEGACY = {REPO / (root.name[1:] + ".symlink") for root in ROOTS[:3]}


def temporary(name):
    return (
        name in IGNORE
        or name.startswith((".#", "#", "._", ".~lock."))
        or name.endswith(("~", ".bak", ".orig", ".rej", ".tmp", ".temp"))
        or re.search(r"\.sw[a-z]$", name)
    )


def unmark(name):
    """Both init.symlink.vim and init.vim.symlink declare init.vim."""
    result, count = MARKER.subn("", name)
    require(count <= 1, f"Multiple symlink markers in {name}")
    if count:
        require(result not in ("", ".", ".."), f"Invalid symlink name {name}")
        return result
    return None


def marked(name):
    # Keep the final extension visible to editors. Dotfiles without an
    # extension and extensionless files use the original suffix convention.
    suffix = Path(name).suffix
    result = name.removesuffix(suffix) + ".symlink" + suffix
    require(not temporary(result) and unmark(result) == name, f"Cannot mark {name}")
    return result


def defaults(roots):
    """Outside a root, map basenames into HOME. Inside, retain subdirectories."""

    def walk(folder, parent=None):
        for item in sorted(folder.iterdir()):
            if temporary(item.name) or item in LEGACY:
                continue
            if item.name.endswith(ROOT_SUFFIX):
                base = item.name.removesuffix(ROOT_SUFFIX)
                require(
                    parent is None
                    and base
                    and not MARKER.search(base)
                    and item.is_dir()
                    and not item.is_symlink(),
                    f"Invalid symlink root {item}",
                )
                dest = Path("." + base)
                require(
                    dest.parts and dest != Path("..") and dest not in roots,
                    f"Duplicate or invalid symlink root {item}",
                )
                roots[dest] = item
                yield from walk(item, dest)
                continue
            name = unmark(item.name)
            if name is not None:
                if parent is None:
                    if name == "emacs.d":
                        continue
                    dest = Path(".emacs.d" if name == "emacs.2023" else "." + name)
                else:
                    dest = parent / name
                yield dest, item
            elif not item.is_symlink() and item.is_dir():
                yield from walk(item, None if parent is None else parent / item.name)

    yield from walk(REPO)


def registrations():
    sources = {}
    for item in LOCAL.iterdir() if LOCAL.exists() else ():
        match = re.fullmatch(r"(\d+)-.+", item.name)
        if match:
            priority = int(match[1])
            require(priority not in sources, f"Ambiguous priority {priority}")
            require(
                item.is_dir() and not item.is_symlink(), f"Expected real source {item}"
            )
            sources[priority] = item
    return [sources[k] for k in sorted(sources)]


def leaves(root, folder):
    for item in sorted(folder.iterdir()):
        if item.name in IGNORE or (root == folder and not item.name.startswith(".")):
            continue
        if not item.is_symlink() and item.is_dir():
            yield from leaves(root, item)
        else:
            yield item.relative_to(root), item


def skills(folder, exclude):
    if not present(folder):
        return {}
    require(folder.is_dir(), f"Broken skill registration {folder}")
    result = {}
    for item in sorted(folder.iterdir()):
        if item.name in IGNORE or item.name in exclude:
            continue
        require((item / "SKILL.md").is_file(), f"Missing {item}/SKILL.md")
        result[item.name] = item.resolve(strict=True)
    return result


class Sources:
    def __init__(self, skips, *, preview=None, verbose=False):
        self.verbose = verbose
        self.skips = skips
        self.targets = {}
        self.link_roots = {}
        self.known = {}
        self.fragments = {dest: [] for dest in DOCS}
        self.roots = {dest: {REPO / (dest.name[1:] + ".symlink")} for dest in ROOTS[:3]}
        self.roots[ROOTS[3]] = set()
        self.aliases = {}
        ordered = registrations()
        if preview and preview[0] not in ordered:
            ordered.append(preview[0])
            ordered.sort(key=lambda path: int(path.name.split("-")[0]))
        for source in [REPO, *ordered]:
            seen = set()
            if preview and source == preview[0]:
                # Model the wrapper's proposed links without publishing them.
                _, info, removed = preview
                links = {Path(k): Path(v) for k, v in info["links"].items()}
                if source.exists():
                    for dest, path in leaves(source, source):
                        if dest not in links and str(dest) not in removed:
                            self.offer(seen, dest, path)
                for dest, path in links.items():
                    if dest.parts[0].startswith("."):
                        self.offer(seen, dest, path)
                self.agents(source / "agents", seen, info, links)
            else:
                for dest, path in (
                    defaults(self.link_roots)
                    if source == REPO
                    else leaves(source, source)
                ):
                    self.offer(seen, dest, path)
                self.agents(source / "agents", seen)
            if source in (REPO, LOCAL / "00-preserved"):
                # A newly preserved fragment follows defaults and any shared
                # priority-zero instructions, just as on subsequent runs.
                self.preserve_at = {
                    dest: len(parts) for dest, parts in self.fragments.items()
                }
        for dest in self.targets:
            require(
                not self.targets.keys() & set(dest.parents),
                f"Whole directory conflicts with nested destination {dest}",
            )

    def offer(self, seen, dest, path):
        validate(dest)
        require(
            dest not in seen and dest not in DOCS,
            f"Duplicate or reserved destination {dest}",
        )
        seen.add(dest)
        target = checked_source(path)
        self.known.setdefault(dest, set()).add(target)
        if skipped(dest, self.skips):
            print(f"Skipping ~/{dest}")
            return
        # A relative alias of a marked sibling inside a root (flake8 ->
        # pep8, for example) should follow the installed sibling's override.
        if path.is_symlink() and path.is_relative_to(REPO) and len(dest.parts) > 1:
            sibling = os.readlink(path)
            if "/" not in sibling and unmark(path.name) and (alias := unmark(sibling)):
                target = alias
        if self.verbose and dest in self.targets:
            print(f"Override ~/{dest}: {self.targets[dest]} -> {target}")
        self.targets[dest] = str(target)

    def agents(self, folder, seen, info=None, links=None):
        def entry(name):
            return (links or {}).get(Path("agents") / name, folder / name)

        if info is None:
            if not present(folder):
                return
            require(
                folder.is_dir() and not folder.is_symlink(),
                f"Expected a real directory {folder}",
            )
            meta = folder / "legacy.json"
            info = json.loads(meta.read_text()) if present(meta) else {}
        exclude = set(info.get("aliases", []))
        if "claude" in info:
            self.roots[Path(".claude")].add(Path(info["claude"]).resolve(strict=True))
        for name in exclude:
            self.aliases.setdefault(Path(".agents/skills", name), set()).add(
                (entry("skills")).resolve(strict=True) / name
            )
        original = skills(entry("skills"), exclude)
        variants = skills(entry("skills-codex"), ())
        for path in (entry("skills"), entry("skills-codex")):
            if path.is_symlink() or (links and path in links.values()):
                self.roots[ROOTS[3]].add(path.resolve(strict=True))
        for name, variant in variants.items():
            require(name in original, f"Orphan variant {name}")
            stamp = variant / "PORTED_FROM"
            if (
                not stamp.exists()
                or stamp.read_text().strip()
                != git("hash-object", original[name] / "SKILL.md").decode().strip()
            ):
                print(f"STALE    {name}", file=sys.stderr)
        for name, path in original.items():
            self.offer(seen, Path(".claude/skills", name), path)
            dest = Path(".agents/skills", name)
            self.offer(seen, dest, variants.get(name, path))
            self.known[dest].add(path)

        for dest, agent in DOCS.items():
            for name in ("instructions", agent):
                fragment = entry(name + ".md")
                if not present(fragment):
                    continue
                self.known.setdefault(dest, set()).add(checked_source(fragment))
                if self.verbose and not skipped(dest, self.skips):
                    print(f"Include {fragment} in ~/{dest}")
                text = fragment.read_text()
                if name == "claude" and info.get("import"):
                    header, sep, text = text.partition("\n")
                    require(
                        header == info["import"] and sep,
                        f"Unexpected import in {fragment}",
                    )
                if text.strip():
                    self.fragments[dest].append(text.strip("\n"))


def stale_socket(path):
    """Probe a filesystem socket without sending data or opening a stream.

    An active datagram endpoint accepts connect, a stream endpoint rejects
    the socket type. Only an explicitly refused connection indicates stale
    state. A short relative address avoids the Unix socket path length limit.
    """
    cwd = os.open(".", os.O_RDONLY)
    try:
        os.chdir(path.parent)
        with socket.socket(socket.AF_UNIX, socket.SOCK_DGRAM) as probe:
            probe.setblocking(False)
            return probe.connect_ex(path.name) == errno.ECONNREFUSED
    except OSError:
        return False
    finally:
        os.fchdir(cwd)
        os.close(cwd)


def inventory(root, *, blockers=None, omitted=None):
    """Fingerprint files without traversing symlinks or logging contents."""
    result = {}

    def walk(path):
        st = path.lstat()
        mode = st.st_mode
        if stat.S_ISLNK(mode):
            data = os.readlink(path)
        elif stat.S_ISREG(mode):
            data = digest(path)
        elif stat.S_ISDIR(mode):
            data = None
            for child in path.iterdir():
                walk(child)
        else:
            kind = "special file"
            if stat.S_ISSOCK(mode):
                kind = "active or unverified Unix socket"
                if omitted is not None and stale_socket(path):
                    key = (st.st_dev, st.st_ino, st.st_ctime_ns)
                    if identity(path) == list(key[:2]):
                        omitted[path.relative_to(root)] = key
                        return
            problem = f"{kind} blocks migration: {path}"
            if blockers is None:
                raise ValueError(problem)
            blockers.append(problem)
            return
        result[path.relative_to(root)] = (mode, data)

    walk(root)
    return result


def copy_size(source):
    return sum(p.lstat().st_size for p in source.rglob("*") if not p.is_symlink())


def copy_selected(source, staging, entries):
    """Stream the verified file list through BSD/GNU tar, excluding sockets.

    Avoid cp -a on trees with sockets: implementations skip, recreate or
    error on socket nodes. Use NUL-separated literal names for private paths.
    """
    staging.mkdir()
    flags = ["--acls", "--xattrs"]
    with tempfile.TemporaryFile(dir=staging.parent) as names:
        for rel in sorted(entries):
            names.write(os.fsencode(str(rel)) + b"\0")
        names.seek(0)
        with subprocess.Popen(
            ["tar", *flags, "-cf", "-", "--no-recursion", "--null", "-T", "-"],
            cwd=source,
            stdin=names,
            stdout=subprocess.PIPE,
        ) as archive:
            try:
                subprocess.run(
                    ["tar", *flags, "-xpf", "-"],
                    cwd=staging,
                    stdin=archive.stdout,
                    check=True,
                )
            finally:
                archive.stdout.close()
            require(archive.wait() == 0, f"Failed to archive {source}")


def report_omissions(source, omitted):
    for rel in sorted(omitted):
        print(f"Omit stale Unix socket (original untouched): {source / rel}")


def copy_tree(source, staging):
    required = copy_size(source)
    require(
        shutil.disk_usage(staging.parent).free > required,
        f"Insufficient space for {source}",
    )
    omitted = {}
    before = inventory(source, omitted=omitted)
    if omitted:
        report_omissions(source, omitted)
        copy_selected(source, staging, before)
    else:
        subprocess.run(["cp", "-a", source, staging], check=True)
    # Darwin applies the caller's umask to copied symlinks, even with cp -a.
    if sys.platform == "darwin":
        for rel, (mode, _) in before.items():
            if stat.S_ISLNK(mode) and (staging / rel).lstat().st_mode != mode:
                os.chmod(staging / rel, stat.S_IMODE(mode), follow_symlinks=False)
    require(inventory(staging) == before, f"Copy verification failed for {source}")
    # A relative reference outside the old root would change meaning in HOME.
    for rel, (_, target) in before.items():
        path = staging / rel
        if path.is_symlink() and not os.path.isabs(target):
            absolute = Path(os.path.normpath(source / rel.parent / target))
            if not absolute.is_relative_to(source):
                link(path, str(absolute))
                if sys.platform == "darwin":
                    os.chmod(path, stat.S_IMODE(before[rel][0]), follow_symlinks=False)
    return before, omitted


def identity(path):
    st = path.lstat()
    return [st.st_dev, st.st_ino]


class Journal:
    """Persist intent before each destructive step. Replay only verified operations."""

    def __init__(self, check=False):
        self.data = (
            json.loads(JOURNAL.read_text())
            if JOURNAL.exists()
            else {"links": {}, "outputs": {}, "backups": []}
        )
        self.run = BACKUPS / uuid.uuid4().hex
        self.links = self.data["links"]
        if "pending" in self.data:
            require(not check, "Interrupted migration, rerun ,dotfiles-install")
            self.recover()

    def save(self):
        atomic(JOURNAL, json.dumps(self.data, sort_keys=True, indent=2).encode())

    def begin(self, **details):
        self.data["pending"] = details
        self.save()

    def finish(self):
        del self.data["pending"]
        self.save()

    def recover(self):
        job = self.data["pending"]
        dest = HOME / job["dest"]
        parents(HOME, dest.parent)
        if "stage" in job:
            stage = Path(job["stage"])
            if present(dest) and identity(dest) == job["inode"]:
                self.links.update(job["links"])
            else:
                if not present(dest):
                    link(dest, job["old"])
                if (
                    stage.name.startswith(".dotfiles-stage-")
                    and stage.parent == dest.parent
                    and stage.is_dir()
                    and not stage.is_symlink()
                    and identity(stage) == job["inode"]
                ):
                    shutil.rmtree(stage)
                require(
                    dest.is_symlink() and os.readlink(dest) == job["old"],
                    f"Interrupted root switch, inspect {dest} and {stage}",
                )
        elif "output" in job:
            require(not dest.is_symlink(), f"Unexpected link {dest}")
            if dest.exists() and digest(dest) == job["output"]:
                self.data["outputs"][dest.name] = job["output"]
        else:
            backup = Path(job["backup"]) if job.get("backup") else None
            if dest.is_symlink() and os.readlink(dest) == job["target"]:
                self.links[job["dest"]] = job["target"]
                if backup:
                    require(identity(backup) == job["inode"], f"Check backup {backup}")
                    self.data["backups"].append(str(backup))
            elif backup and present(backup):
                parents(BACKUPS, backup.parent)
                require(
                    not present(dest) and identity(backup) == job["inode"],
                    f"Check interrupted backup at {backup}",
                )
                backup.rename(dest)
        self.finish()

    def replace(self, dest, target):
        path = HOME / dest
        parents(HOME, path.parent)
        backup = None
        if path.exists() and not path.is_symlink():
            backup = self.run / dest
            parents(BACKUPS, backup.parent)
            backup.parent.mkdir(parents=True, exist_ok=True)
        self.begin(
            dest=str(dest),
            target=target,
            backup=str(backup) if backup else None,
            inode=identity(path) if backup else None,
        )
        try:
            if backup:
                path.rename(backup)
                require(
                    identity(backup) == self.data["pending"]["inode"],
                    f"Backup verification failed at {backup}",
                )
            link(path, target)
        except BaseException:
            self.recover()
            raise
        self.recover()


class Documents:
    def __init__(self, sources, journal):
        self.journal = journal
        self.updates = {}
        self.retire = []
        for dest, parts in sources.fragments.items():
            if skipped(dest, sources.skips):
                continue
            path = STATE / "agents" / dest.name
            previous = journal.data["outputs"].get(dest.name)
            if present(path):
                require(
                    not path.is_symlink()
                    and path.is_file()
                    and digest(path) == previous,
                    f"Unowned or edited generated file {path}",
                )
            if parts:
                sources.targets[dest] = str(path)
                content = ("\n\n".join(parts) + "\n").encode()
                if not path.exists() or path.read_bytes() != content:
                    self.updates[path] = content
                    print(f"Generate {path}")
            elif previous:
                self.retire.append(path)
                print(f"Retire {path} on install")

    def publish(self):
        # Validate the entire set before publishing either file. Roll back an
        # earlier publication if a later write fails. Interrupted output writes
        # are reconciled by the same journal as ordinary link replacements.
        prior = {}
        try:
            for path, content in self.updates.items():
                previous = self.journal.data["outputs"].get(path.name)
                if present(path):
                    require(
                        not path.is_symlink() and digest(path) == previous,
                        f"Changed generated output {path}",
                    )
                prior[path] = path.read_bytes() if path.exists() else None
                expected = hashlib.sha256(content).hexdigest()
                self.journal.begin(dest=str(path.relative_to(HOME)), output=expected)
                atomic(path, content)
                self.journal.recover()
                require(digest(path) == expected, f"Failed to generate {path}")
        except BaseException:
            for path, old in prior.items():
                if (
                    not path.is_symlink()
                    and path.is_file()
                    and path.read_bytes() == self.updates[path]
                ):
                    if old is None:
                        path.unlink()
                        self.journal.data["outputs"].pop(path.name, None)
                    else:
                        atomic(path, old)
                        self.journal.data["outputs"][path.name] = hashlib.sha256(
                            old
                        ).hexdigest()
            self.journal.data.pop("pending", None)
            self.journal.save()
            raise

    def cleanup(self):
        for path in self.retire:
            if present(path):
                require(
                    not path.is_symlink()
                    and digest(path) == self.journal.data["outputs"][path.name],
                    f"Changed generated output {path}",
                )
                path.unlink()
            del self.journal.data["outputs"][path.name]
            self.journal.save()


class Install:
    def __init__(self, sources, journal):
        self.sources = sources
        self.journal = journal
        self.roots = []
        self.moves = {}
        self.actions = {}
        self.prune = []
        self.adopt = {}
        self.preserve = {}
        self.observed = {}
        for root, known in sources.roots.items():
            if skipped(root, sources.skips):
                continue
            parents(HOME, (HOME / root).parent)
            live = HOME / root
            if live.is_symlink():
                source = live.resolve(strict=True)
                require(
                    source in known and source.is_dir(),
                    f"Unknown root {live} -> {source}",
                )
                self.moves[root] = source
                print(f"Migrate {live}")
                # Preserve an active untracked personal instruction file as an input.
                for dest, agent in DOCS.items():
                    if dest.parent != root or skipped(dest, sources.skips):
                        continue
                    old = source / dest.name
                    if old.is_file() and source.parent == REPO and not old.is_symlink():
                        local = LOCAL / "00-preserved" / "agents" / (agent + ".md")
                        parents(HOME, local.parent)
                        require(
                            not present(local)
                            or (
                                not local.is_symlink()
                                and local.read_bytes() == old.read_bytes()
                            ),
                            f"Conflict at {local}",
                        )
                        sources.known.setdefault(dest, set()).add(old)
                        if not present(local):
                            require(
                                not any(
                                    int(s.name.split("-")[0]) == 0
                                    and s != local.parent.parent
                                    for s in registrations()
                                ),
                                "Priority 0 already in use",
                            )
                            self.preserve[local] = old
                            text = old.read_text()
                            if text.strip():
                                sources.fragments[dest].insert(
                                    sources.preserve_at[dest], text.strip("\n")
                                )
            elif not live.exists():
                self.roots.append(root)
                print(f"Create {live}")
            else:
                require(live.is_dir(), f"Expected directory {live}")

        self.docs = Documents(sources, journal)
        for dest, target in sources.targets.items():
            self.plan(dest, target)
        for name, target in journal.links.items():
            dest = Path(name)
            validate(dest)
            if dest in sources.targets or skipped(dest, sources.skips):
                continue
            path = HOME / dest
            parents(HOME, path.parent)
            require(
                not present(path)
                or (path.is_symlink() and os.readlink(path) == target),
                f"Changed managed path {path}, expected {target}",
            )
            self.prune.append(dest)
            print(f"Remove managed link {path}")

    def plan(self, dest, target):
        root = next((r for r in self.moves if dest.is_relative_to(r)), None)
        live = HOME / dest
        previous = self.journal.links.get(str(dest))
        if root:
            source = self.moves[root]
            old = source / dest.relative_to(root)
            parents(source, old.parent)
            if present(old):
                known = self.sources.known.get(dest, set())
                # A legacy skill alias may refer to a checkout that moved.
                alias = (
                    old.is_symlink()
                    and old.parent.name == "skills"
                    and os.readlink(old) == "../../agents/skills/" + old.name
                )
                owned = (
                    old.resolve() in known
                    or old in self.preserve.values()
                    or old in self.sources.aliases.get(dest, set())
                    or (dest in DOCS and old in self.sources.known.get(dest, set()))
                )
                require(
                    owned or alias or (root == ROOTS[3] and old.is_dir()),
                    f"Unrecognised legacy file {old}",
                )
        else:
            parents(HOME, live.parent)
            if live.is_symlink():
                current = os.readlink(live)
                if current == target:
                    if previous != target:
                        self.adopt[str(dest)] = target
                    return
                if len(dest.parts) > 1:
                    require(
                        current == previous
                        or (
                            previous is None
                            and (
                                live.resolve() in self.sources.known.get(dest, set())
                                or live.parent / current
                                in self.sources.aliases.get(dest, set())
                            )
                        ),
                        f"Foreign link {live} -> {current}, expected {previous or target}",
                    )
            elif present(live):
                require(
                    not (previous and len(dest.parts) > 1),
                    f"Changed managed file {live}, expected link to {previous}",
                )
                print(f"Back up {live} -> {self.journal.run / dest}")
        if not root:
            self.observed[dest] = identity(live) if present(live) else None
        print(f"Link {live} -> {target}")
        self.actions[dest] = target

    def migrate(self, root, source):
        live = HOME / root
        old = os.readlink(live)
        stage = live.with_name(".dotfiles-stage-" + uuid.uuid4().hex)
        links = {}
        try:
            if root == ROOTS[3]:
                # Only installer-owned skills belong to this legacy view.
                stage.mkdir()
                for item in source.iterdir():
                    if root / item.name not in self.actions and item.name not in IGNORE:
                        (stage / item.name).symlink_to(item)
            else:
                before, omitted = copy_tree(source, stage)
            for dest, target in self.actions.items():
                if not dest.is_relative_to(root):
                    continue
                path = stage / dest.relative_to(root)
                link(path, target)
                require(path.exists(), f"Broken staged link {path}")
                links[str(dest)] = target
            if root != ROOTS[3]:
                # Verify unchanged siblings again after substituting the managed
                # leaves. New parents of managed leaves are allowed.
                staged = inventory(stage)
                for rel, entry in before.items():
                    if str(root / rel) in links:
                        continue
                    mode, data = entry
                    if stat.S_ISLNK(mode) and not os.path.isabs(data):
                        absolute = Path(os.path.normpath(source / rel.parent / data))
                        if not absolute.is_relative_to(source):
                            entry = (mode, str(absolute))
                    require(
                        staged.get(rel) == entry, f"Changed staged path {stage / rel}"
                    )
                rechecked = {}
                require(
                    before == inventory(source, omitted=rechecked)
                    and omitted == rechecked,
                    f"Source changed while copying {source}",
                )
            require(
                os.readlink(live) == old and live.resolve() == source,
                f"Changed root {live}",
            )
            self.journal.begin(
                dest=str(root),
                stage=str(stage),
                old=old,
                inode=identity(stage),
                links=links,
            )
            live.unlink()
            stage.rename(live)
            self.journal.recover()
            if root != ROOTS[3]:
                require(staged == inventory(live), f"Changed switched root {live}")
            require(
                all(
                    os.readlink(HOME / name) == target for name, target in links.items()
                ),
                f"Verify switched root {live}",
            )
        except BaseException:
            if self.journal.data.get("pending", {}).get("stage") == str(stage):
                self.journal.recover()
            if stage.exists():
                shutil.rmtree(stage)
            raise

    def changed(self):
        return bool(
            self.docs.updates
            or self.docs.retire
            or self.actions
            or self.prune
            or self.adopt
            or self.moves
            or self.roots
        )

    def preview(self):
        """Read migration inputs, including ignored state, without staging copies."""
        blockers = []
        totals = {}
        for root, source in self.moves.items():
            if root == ROOTS[3]:
                continue
            parent = (HOME / root).parent
            size = copy_size(source)
            print(f"Copy {source} -> ~/{root} ({size:,} bytes)")
            device = parent.stat().st_dev
            totals[device] = totals.get(device, 0) + size
            free = shutil.disk_usage(parent).free
            print(f"Estimated staging space: {totals[device]:,} bytes, {free:,} free")
            if totals[device] >= free:
                blockers.append(f"Insufficient space for {source}")
            omitted = {}
            inventory(source, blockers=blockers, omitted=omitted)
            report_omissions(source, omitted)
            if omitted and not shutil.which("tar"):
                blockers.append("BSD or GNU tar required to omit stale sockets")
        for local, old in self.preserve.items():
            print(f"Preserve {old} -> {local}")
        for dest in sorted(self.adopt):
            print(f"Record existing link ~/{dest}")
        require(not blockers, "\n".join(blockers))
        print("Dry run complete. No changes made.")

    def apply(self):
        for local, old in self.preserve.items():
            atomic(local, old.read_bytes())
        self.docs.publish()
        for root in self.roots:
            (HOME / root).mkdir(parents=True, exist_ok=True)
        for root, source in self.moves.items():
            self.migrate(root, source)
        for dest, target in self.actions.items():
            if not any(dest.is_relative_to(root) for root in self.moves):
                path = HOME / dest
                parents(HOME, path.parent)
                require(
                    (identity(path) if present(path) else None) == self.observed[dest],
                    f"Destination changed during install: {path}",
                )
                self.journal.replace(dest, target)
        for dest in self.prune:
            path = HOME / dest
            parents(HOME, path.parent)
            if present(path):
                require(
                    path.is_symlink()
                    and os.readlink(path) == self.journal.links[str(dest)],
                    f"Destination changed during install: {path}",
                )
                path.unlink()
            del self.journal.links[str(dest)]
        if self.prune or self.adopt:
            self.journal.links.update(self.adopt)
            self.journal.save()
        self.docs.cleanup()


def adoption(paths, sources, journal, dry_run):
    """Validate the whole selection, then retain rollback copies until all succeed."""
    plan = {}
    for arg in paths:
        live = Path(arg).expanduser().absolute()
        dest = live.relative_to(HOME)
        validate(dest)
        parents(HOME, live.parent)
        require(
            not live.is_symlink() and live.is_file(), f"Select a regular file: {live}"
        )
        if len(dest.parts) == 1:
            require(
                dest.name not in (".emacs.d", ".emacs.2023")
                and dest not in sources.link_roots,
                f"Unsupported mapping {dest}",
            )
            source = REPO / marked(dest.name[1:])
        else:
            root = Path(dest.parts[0])
            require(
                root in sources.link_roots
                and dest not in DOCS
                and not any(
                    temporary(part) or MARKER.search(part) or part.endswith(ROOT_SUFFIX)
                    for part in dest.parts[1:-1]
                ),
                f"Unsupported mapping {dest}",
            )
            source = sources.link_roots[root] / dest.relative_to(root).with_name(
                marked(dest.name)
            )
        rel = source.relative_to(REPO)
        parents(REPO, source.parent)
        require(
            not skipped(dest, sources.skips)
            and not present(source)
            and str(dest) not in journal.links
            and dest not in plan
            and not any(
                p.is_relative_to(dest) or dest.is_relative_to(p) for p in sources.known
            ),
            f"Conflict for {dest}",
        )
        require(
            not git("ls-files", "-z", "--", rel)
            and not git("diff", "--cached", "--name-only", "--", rel),
            f"Index conflict for {rel}",
        )
        plan[dest] = (source, inventory(live), identity(live))
        print(f"Adopt {live} -> {source}")
    if dry_run:
        return

    STATE.mkdir(parents=True, exist_ok=True)
    recovery = Path(tempfile.mkdtemp(dir=STATE, prefix="adopt-"))
    staged = []
    created = []
    replaced = []
    try:
        for dest, (source, original, inode) in plan.items():
            live = HOME / dest
            saved = recovery / dest
            saved.parent.mkdir(parents=True, exist_ok=True)
            shutil.copy2(live, saved)
            source.parent.mkdir(parents=True, exist_ok=True)
            with source.open("xb") as out, saved.open("rb") as inp:
                created.append(dest)
                shutil.copyfileobj(inp, out)
            shutil.copymode(saved, source)
            require(
                inventory(source) == inventory(saved) == original, f"Changed {live}"
            )
            rel = source.relative_to(REPO)
            require(
                not git("ls-files", "-z", "--", rel)
                and not git("diff", "--cached", "--name-only", "--", rel),
                f"Index changed for {rel}",
            )
            git("add", "-f", "--", source)
            staged.append(dest)
            require(
                identity(live) == inode
                and inventory(live) == inventory(source) == original
                and not git("diff", "--name-only", "--", source),
                f"Changed {live}",
            )
            link(live, str(source))
            replaced.append(dest)
            journal.links[str(dest)] = str(source)
        journal.save()
    except BaseException:
        for dest in reversed(replaced):
            live = HOME / dest
            require(
                live.is_symlink() and os.readlink(live) == str(plan[dest][0]),
                f"Concurrent edit at {live}, see {recovery}",
            )
            os.replace(recovery / dest, live)
        for dest in staged:
            rel = plan[dest][0].relative_to(REPO)
            require(
                git("show", ":" + str(rel)) == (HOME / dest).read_bytes(),
                f"Concurrent index edit at {rel}, see {recovery}",
            )
            git("update-index", "--force-remove", "--", rel)
        for dest in created:
            source, original, _ = plan[dest]
            if inventory(source) == original:
                source.unlink()
        raise
    shutil.rmtree(recovery)


def main():
    command = Path(sys.argv[0]).name
    parser = argparse.ArgumentParser(description=__doc__)
    if command == ",dotfiles-add":
        parser.add_argument("--dry-run", action="store_true")
        parser.add_argument("files", nargs="+")
    else:
        mode = parser.add_mutually_exclusive_group()
        mode.add_argument("--check", action="store_true")
        if command == ",dotfiles-install":
            mode.add_argument(
                "--dry-run",
                action="store_true",
                help="preview changes and inspect migration inputs without writing",
            )
    args = parser.parse_args()
    os.umask(0o077)
    lock = os.open(HOME, os.O_RDONLY)
    try:
        fcntl.flock(lock, fcntl.LOCK_EX | fcntl.LOCK_NB)
        safe_home()
        install = command == ",dotfiles-install"
        preview = install and args.dry_run
        journal = Journal(not install or args.check or preview)
        sources = Sources(read_skips(), verbose=preview)
        if command == ",dotfiles-add":
            adoption(args.files, sources, journal, args.dry_run)
        elif install:
            plan = Install(sources, journal)
            if args.check:
                return int(plan.changed())
            if preview:
                plan.preview()
                return 0
            plan.apply()
        else:
            docs = Documents(sources, journal)
            if args.check:
                return int(bool(docs.updates or docs.retire))
            docs.publish()
    except (OSError, ValueError, RuntimeError, subprocess.CalledProcessError) as exc:
        print(f"{command}: {exc}", file=sys.stderr)
        return 1
    finally:
        os.close(lock)
    return 0
