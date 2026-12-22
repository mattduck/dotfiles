# Installing and upgrading dotfiles

Use Git, Python 3.10 or later and a filesystem supporting symlinks and
`cp -a`. For trees with stale sockets, use BSD or GNU tar with ACL and
extended attribute support. Set `DOTFILES` to this checkout. Stop the applications and agent
sessions that write to the affected roots before migration. Record the old
Git revision, `readlink` targets of any linked roots and a copy of the skip
file outside the checkout. Keep a private backup of the active data. Allow
space for another copy of each linked root.

```sh
export DOTFILES="$HOME/dotfiles"    # adjust for your clone
"$DOTFILES/bin/,dotfiles-install" --dry-run
"$DOTFILES/bin/,dotfiles-install"
"$DOTFILES/bin/,dotfiles-install" --check
```

Use `,dotfiles-install --dry-run` to preview registrations, instruction
sources, links and backup destinations. It reads migration trees to estimate
space and detect unsupported entries, including active Unix sockets. It does not
copy, switch roots or change the journal. Backup run IDs are illustrative.
Exit status is zero for a valid plan even with changes, nonzero on error.
A successful preview cannot guarantee that writers will stay idle or that
copying and switching will succeed. Stop writers before the actual install.
Use the owning wrapper's preview for any excluded roots.

The check is read-only. It returns nonzero for drift, an interrupted operation
or a conflict. An installer run without changes leaves the backups and journal
alone. When another setup owns an excluded agent root, follow its upgrade
instructions to activate its registrations. Never run an old installer on a
migrated home.

## Unix sockets during migration

Stop the programs that own sockets before migrating a linked root. The
installer uses a nonblocking Unix datagram probe without sending data.
Only an explicit connection refusal qualifies as stale. An active or
unverifiable socket blocks migration, as do other special files such as
FIFOs. Retry the preview after stopping the owner. Do not delete a socket
based on its age or name.

A stale socket is omitted from the staged copy. Its original remains
untouched for rollback. The owning program can bind a fresh socket after
the switch. The installer streams an explicit list of the remaining paths
through tar, verifies the staged tree and rechecks the source and omitted
socket identities before cutover. A dry run only inspects the inputs and
available space. It does not exercise the actual copy or tar options.

## What changes

- A `NAME.symlink` file or directory anywhere in the checkout supplies
  `~/.NAME`. Discovery stops at a managed directory. The existing
  `emacs.2023.symlink` mapping supplies `~/.emacs.d`.
- `~/.config`, `~/.claude`, `~/.codex` and `~/.agents/skills` are real
  directories. The installer links indexed files under `config.symlink/`
  using working tree contents, including staged additions. The relative
  `flake8 -> pep8` link follows a pep8 override. Other applications can
  create state alongside defaults. Claude settings and Codex config are
  individual defaults too.
- Recognised active directory links are copied beside their destinations,
  preserving hidden files, symlinks and directory contents. The switch
  follows copy verification and a second inventory of the original.
  Active personal instruction files become private inputs in
  `~/.dotfiles-local/00-preserved/agents/`. Inactive trees are ignored.
  Old source directories still hold historical data. Review redundant
  copies separately and keep the old targets intact through rollback.
- Real files and directories at ordinary destinations are renamed into
  `~/dotfiles_backup/<unique-run>/<home-relative-path>`. Each replacement
  waits for the backup to succeed. A foreign nested link or a previously
  linked nested file replaced by a regular file blocks installation.
  Compare both versions and save the replacement elsewhere before
  restoring the link, or add an exact skip to leave the file unmanaged.
  Top-level dotfiles keep the automatic replacement policy.

## Local choices

Create real directories like `~/.dotfiles-local/20-example/`. Files and links
at dot-prefixed paths inside them select the corresponding path in HOME.
Real subdirectories group entries. A directory symlink selects the whole
directory. A whole-directory target conflicts with any nested target.
Priorities are numeric and unique. The highest number for each exact path
wins over lower numbers and the checkout. Remove a registration and rerun
to restore the next definition. Broken registrations must be repaired or
removed. The installer only removes unchanged links it recorded.

For a private edit, copy a default to a higher-priority source, run the
installer and verify the live target before editing.

```sh
mkdir -p ~/.dotfiles-local/90-local/.config/pudb
cp -p ~/.config/pudb/pudb.cfg ~/.dotfiles-local/90-local/.config/pudb/
,dotfiles-install
readlink ~/.config/pudb/pudb.cfg
```

A line in `~/.dotfiles-skip` excludes a home-relative path and descendants,
for example `.config/pudb/pudb.cfg` or `.vim`. Blank lines and # comments
are allowed. The `.codex` exclusion also covers `.agents/skills`. Existing
links remain in place when skipped. Keep the registry and
`~/.local/state/dotfiles` real, private and outside checkouts.

## Skills and instructions

Inside a numbered source, `agents/skills/<name>/SKILL.md` supplies both
harnesses. A directory link can register one skill or a complete skills
folder. A matching `agents/skills-codex/<name>/` supplies a Codex variant.
An unmatched variant is an error. A missing or outdated `PORTED_FROM`
Git blob hash prints a warning. A higher-priority original supersedes
both lower-priority candidates. Edits to linked skills are live.

For each source in order the installer joins `agents/instructions.md` and
then `agents/claude.md` or `agents/codex.md`, with blank lines between
fragments. Avoid relative imports that depend on the source location.
The two instruction links point into `~/.local/state/dotfiles/agents/`.
Use `,dotfiles-combine --check` and `,dotfiles-combine` after content edits.
These commands never install links. Use the installer for new links and
to retire generated files after removing the last source. Save any manual
output edits as inputs before moving the edited output aside and refreshing.

## Adopt a portable file

```sh
,dotfiles-add --dry-run ~/.config/example/settings.ini
,dotfiles-add ~/.config/example/settings.ini
git -C "$DOTFILES" diff --cached
```

Select regular files explicitly. The command stages each new config file
under `config.symlink/`, or a new top-level dotfile as `NAME.symlink`.
It verifies each copy, replaces the original with a link and rolls back
the batch on error. Review for secrets and machine-specific state before
committing. After a crash inspect any `adopt-*` recovery directory under
the state directory and compare HOME, the index and the source before
retrying.

To undo a staged adoption, first copy through the live link to a **new**
file beside it, verify the copy, and add the exact destination to
`~/.dotfiles-skip`. Rename the copy over the link. Only then unstage the
source with `git -C "$DOTFILES" restore --staged -- config.symlink/example/settings.ini`.
Move the unneeded source outside the checkout after verifying the live file.

## Recovery and verification

After interruption rerun the current installer. The pending record in
`~/.local/state/dotfiles/journal.json` lets it restore a moved backup or
recognise a completed switch by file identity. Stop on an unexpected
identity and inspect the reported paths before moving anything. Protect
unrecorded partial `.dotfiles-stage-*` directories as private data.

For manual rollback stop writers again. Save the new roots outside the
checkout, including any new local state. For example, if the recorded old
config target was `$DOTFILES/config.symlink`, use a new private directory
on the same filesystem.

```sh
saved=$(mktemp -d "$HOME/.rollback-XXXXXX")
mv "$HOME/.config" "$saved/config" && ln -s "$DOTFILES/config.symlink" "$HOME/.config"
readlink "$HOME/.config"
```

Repeat only for previously linked roots with their own recorded targets.
For individual files, save the new links and restore the corresponding
home-relative paths from the run backups. Restore previous skip entries
and save the registry and journal with the rollback data. Compare with
the original inventory before using a previous installer revision. Keep
newly created state and edits to linked sources when reconciling copies.

After upgrade run the installer twice and check again. Verify the affected
applications can read their settings and that a new private file under
`~/.config` stays outside the checkout. In fresh sessions outside the
checkout inspect both skill lists, instructions, plugins, history and
scheduled jobs. Keep backups until these checks and reconciliation of
post-switch writes are complete. Run the isolated regression suite with
`python3 -B -m unittest discover -s tests -v`.
