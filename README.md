# Emacs configuration

`init.org` is the literate configuration; keep its tangled `init.el` in sync.

## References sync

The references commands run `scripts/references-sync.py` asynchronously in
`*References Sync*`. They do not use vterm, select another window, or ask questions
in the minibuffer, so they can also be invoked from agent-shell via emacsclient.
The script needs Python 3.9+ and rclone 1.66+, with `dropbox:` configured on each
computer. It uses only the Python standard library.

### Everyday commands

| Command | Binding | Purpose |
| --- | --- | --- |
| `am/references-sync` | `SPC f c` | Normal bidirectional sync; requires this computer's baseline |
| `am/references-sync-preview` | `SPC f C` | Dry run; previews setup automatically if not initialized |
| `am/references-sync-initialize` | `M-x` | **Real initial setup** after reviewing the preview |
| `am/references-sync-stop` | `M-x` | Interrupt the current command without resetting history |
| `am/references-sync-auto-mode` | `M-x` | Optional sync after 15 minutes idle; off by default |

On a new computer, clone/install this whole configuration, install Python/rclone,
and configure its Dropbox remote with `rclone config`. Run a preview, review it,
then initialize once. An empty or partial local collection is combined with the
cloud collection. Initial same-path differences prefer the newer modification
time; the overwritten version is backed up. This does not merge documents.

```sh
python3 ~/.config/emacs/scripts/references-sync.py preview
python3 ~/.config/emacs/scripts/references-sync.py setup --apply
python3 ~/.config/emacs/scripts/references-sync.py sync
```

Normal sync never automatically falls back to `--resync`. The optional idle mode
does nothing until initialized and pauses after a failure. It is not enabled by
installing this config. Sync before and after switching computers; avoid
overlapping runs from different computers. The wrapper lock only protects
concurrent runs on the same computer.

### Recovery and state

- Persistent per-computer state defaults to
  `${XDG_STATE_HOME:-~/.local/state}/references-sync/`; do not share or sync it
  between computers. `ready.json` records settings and the last successful run.
- Each run's output is retained in `logs/` under that state directory.
- Files overwritten/deleted on the local side are retained under
  `backups/<UTC-run-id>/` in the state directory.
- Files overwritten/deleted in Dropbox are retained under
  `dropbox:references-backups/<machine-id>/<UTC-run-id>/`. The machine ID includes
  a random suffix so similarly named computers have separate backup paths.
- Restore from these backups by **copying** the wanted version back to its
  original relative path. Keep the backups outside the references sync tree.
  Backups are not pruned automatically; periodically review their storage use.
- Conflicting edits are preserved as numbered conflict files on both sides.
  Review these, especially bibliography conflicts: there is no automatic merge.
- The wrapper stops if an access-check file (`RCLONE_TEST`) disappears, history
  is missing, paths/filters change, or rclone rejects a run. Large deletion
  batches are limited with bisync's `--max-delete 5` (5%). Smaller accidental
  deletions can propagate; recovery backups are therefore important.

Filter rules live in the versioned `scripts/references-sync.filters`, not the
legacy `~/references/rclone-ignore.txt`. A machine-local copy and its rclone hash
are stored with the state, outside the synced folder. Windows alternate-stream
metadata, editor locks and common temporary files are excluded.

If history is lost, filters change, or rclone explicitly requires a resync,
inspect the logs and both collections first. There is an explicit recovery path:

```sh
python3 ~/.config/emacs/scripts/references-sync.py preview --rebaseline
python3 ~/.config/emacs/scripts/references-sync.py setup --rebaseline --apply
```

The corresponding Emacs commands accept a prefix argument for rebaselining.
Rebaselining combines collections again, so previously removed files can return.
It is not a routine fix for every error. It retains overwrite backups too.

These backups make mistakes recoverable; they are not a separate, immutable
backup of the entire references collection. Org notes and their attachment IDs
still need to be synchronized through your normal note-sync mechanism.

### Checking changes to the sync tool

```sh
python3 ~/.config/emacs/scripts/check_references_sync.py
```

These integration checks use real rclone against disposable local folders and
never contact Dropbox. They exercise initialization, new/partial computers,
previews, overwrite/deletion backups, conflicts, deletion limits, and failure
handling.
