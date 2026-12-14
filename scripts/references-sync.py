#!/usr/bin/env python3
"""Preview, initialize, or run references bisync. Python standard library only."""

import argparse
from contextlib import contextmanager
from datetime import datetime, timezone
import hashlib
import json
import os
from pathlib import Path
import posixpath
import re
import shlex
import shutil
import signal
import socket
import subprocess
import sys
import uuid


CHECK_FILE = 'RCLONE_TEST'


class SyncError(Exception):
    pass


def endpoint(value):
    """Split an rclone remote, or normalize a local path, for overlap checks."""
    if re.match(r'^[^/\\:]+:', value) and not re.match(r'^[A-Za-z]:[\\/]', value):
        remote, path = value.split(':', 1)
        return remote + ':', posixpath.normpath('/' + path.strip('/'))
    return '', str(Path(value).expanduser().resolve())


def overlaps(left, right):
    remote1, path1 = endpoint(left)
    remote2, path2 = endpoint(right)
    if remote1 != remote2:
        return False
    a, b = Path(path1), Path(path2)
    return a.is_relative_to(b) or b.is_relative_to(a)


@contextmanager
def locked(path):
    """An OS-managed local lock, released even when the wrapper exits."""
    with path.open('a+b') as handle:
        try:
            if os.name == 'nt':
                import msvcrt
                handle.seek(0)
                handle.write(b'\0')
                handle.flush()
                handle.seek(0)
                msvcrt.locking(handle.fileno(), msvcrt.LK_NBLCK, 1)
            else:
                import fcntl
                fcntl.flock(handle, fcntl.LOCK_EX | fcntl.LOCK_NB)
        except OSError as error:
            raise SyncError('Another references-sync process is running on this computer.') from error
        try:
            yield
        finally:
            if os.name == 'nt':
                handle.seek(0)
                msvcrt.locking(handle.fileno(), msvcrt.LK_UNLCK, 1)


def write_json(path, value):
    temporary = path.with_suffix('.tmp')
    temporary.write_text(json.dumps(value, indent=2) + '\n')
    temporary.replace(path)


def execute(command, log):
    def output(line):
        print(line, flush=True)
        log.write(line + '\n')
        log.flush()

    output('$ ' + shlex.join(command))
    with subprocess.Popen(command, stdout=subprocess.PIPE, stderr=subprocess.STDOUT,
                          text=True, bufsize=1) as process:
        try:
            for line in process.stdout:
                output(line.rstrip('\n'))
            result = process.wait()
        except KeyboardInterrupt:
            process.send_signal(signal.SIGINT)
            try:
                process.wait(timeout=30)
            except subprocess.TimeoutExpired:
                process.terminate()
                process.wait()
            raise
    if result:
        raise SyncError(f'rclone exited with status {result}. Review the log; no automatic resync was attempted.')


def capture(command):
    result = subprocess.run(command, capture_output=True, text=True)
    if result.returncode:
        raise SyncError(result.stderr.strip() or f'Command failed: {shlex.join(command)}')
    return result.stdout


def interrupted(_signum, _frame):
    raise KeyboardInterrupt


def run(args):
    root = args.local.expanduser().resolve()
    state = args.state_dir.expanduser().resolve()
    filters = args.filters.expanduser().resolve()
    remote = args.remote.rstrip('/')
    remote_backups = args.remote_backups.rstrip('/')
    if not shutil.which(args.rclone):
        raise SyncError('rclone is not on PATH. Install/configure rclone before syncing.')
    version = capture([args.rclone, 'version']).splitlines()[0]
    match = re.search(r'v(\d+)\.(\d+)', version)
    if not match or tuple(map(int, match.groups())) < (1, 66):
        raise SyncError('This wrapper requires rclone 1.66 or newer.')
    if not filters.is_file():
        raise SyncError(f'Filter file is missing: {filters}')
    if endpoint(remote)[0] != endpoint(remote_backups)[0]:
        raise SyncError('Cloud backups must use the same rclone remote as the references folder.')
    for left, right in ((str(root), remote), (str(root), str(state)),
                        (str(root), remote_backups), (remote, str(state)),
                        (remote, remote_backups)):
        if overlaps(left, right):
            raise SyncError(f'Sync roots, state and backups must not overlap: {left} / {right}')
    settings = {
        'schema': 1,
        'local': str(root),
        'remote': remote,
        'remote_backups': remote_backups,
        'filters_sha256': hashlib.sha256(filters.read_bytes()).hexdigest(),
        'comparison': 'size,modtime',
    }
    state.mkdir(parents=True, exist_ok=True)
    with locked(state / 'wrapper.lock'):
        ready = state / 'ready.json'
        baseline = json.loads(ready.read_text()) if ready.exists() else None
        if args.mode == 'setup' and not args.apply:
            raise SyncError('Setup changes files. Preview first, then explicitly use: setup --apply')
        if args.rebaseline and args.mode == 'sync':
            raise SyncError('--rebaseline is only available with preview or setup, never normal sync.')
        if baseline and baseline['settings'] != settings and not args.rebaseline:
            raise SyncError('Paths or filters changed. Review preview --rebaseline, then setup --rebaseline --apply.')
        if args.mode == 'setup' and baseline and not args.rebaseline:
            raise SyncError('This computer is already initialized. Use sync, not setup.')
        if args.mode == 'sync' and not baseline:
            raise SyncError('This computer is not initialized. Run preview, then setup --apply. No files were synced.')
        work = state / 'bisync'
        work.mkdir(exist_ok=True)
        history = list(work.glob('*.lst'))
        if baseline and len(history) != 2 and not args.rebaseline:
            raise SyncError('Bisync history is missing or incomplete. Stopping instead of automatically resyncing.')
        # Repeated dry runs retain the previous preview as .lst-dry-old.
        # Neither file is a real baseline; all other history still needs review.
        unexpected = [p.name for p in work.iterdir()
                      if not (p.is_file() and
                              re.fullmatch(r'.+\.path[12]\.lst-dry(?:-old)?', p.name))]
        if not baseline and unexpected and not args.rebaseline:
            raise SyncError('Uninitialized state contains earlier bisync files: '
                            + ', '.join(sorted(unexpected))
                            + '. Inspect before explicit --rebaseline.')
        initialize = not baseline or args.rebaseline
        if not root.is_dir():
            if args.mode == 'sync' or (baseline and not args.rebaseline):
                raise SyncError(f'Local references folder is missing: {root}')
            root.mkdir(parents=True)
        # Validate the existing cloud root before creating any access marker.
        names = capture([args.rclone, 'lsf', remote, '--max-depth', '1', '--files-only']).splitlines()
        dry_run = args.mode == 'preview'
        if baseline and not args.rebaseline:
            if CHECK_FILE not in names or not (root / CHECK_FILE).is_file():
                raise SyncError('RCLONE_TEST is missing from one side. Stopping; no sync was attempted.')
        run_id = datetime.now(timezone.utc).strftime('%Y%m%dT%H%M%S.%fZ')
        machine_file = state / 'machine-id'
        if not machine_file.exists():
            machine = re.sub(r'[^A-Za-z0-9_.-]', '_', socket.gethostname())
            machine_file.write_text(machine + '-' + uuid.uuid4().hex[:8] + '\n')
        machine = machine_file.read_text().strip()
        log_dir = state / 'logs'
        log_dir.mkdir(exist_ok=True)
        log_path = log_dir / (run_id + '-' + args.mode + '.log')
        active_filters = state / 'filters.rules'
        active_filters.write_bytes(filters.read_bytes())
        local_backup = state / 'backups' / run_id
        cloud_backup = remote_backups + '/' + machine + '/' + run_id
        print(f'Log: {log_path}', flush=True)
        print('Preview only: no reference files will be transferred or deleted.' if dry_run
              else f'Recovery backups: {local_backup}\nCloud recovery backups: {cloud_backup}', flush=True)
        with log_path.open('w') as log:
            if initialize and not dry_run:
                marker = root / CHECK_FILE
                if not marker.exists():
                    marker.write_text('References sync access check. Keep this file.\n')
                if CHECK_FILE not in names:
                    execute([args.rclone, 'copyto', str(marker), remote + '/' + CHECK_FILE,
                             '--immutable'], log)
            command = [args.rclone, 'bisync', str(root), remote,
                       '--workdir', str(work), '--filters-file', str(active_filters),
                       '--backup-dir1', str(local_backup), '--backup-dir2', cloud_backup,
                       '--compare', 'size,modtime', '--color', 'NEVER',
                       '--max-delete', '5', '--conflict-resolve', 'none',
                       '--conflict-loser', 'num', '--resilient', '--recover', '-v']
            if initialize:
                command += ['--resync', '--resync-mode', 'newer']
            # Initial previews cannot require a marker which has not been created yet.
            if not initialize or not dry_run or (CHECK_FILE in names and (root / CHECK_FILE).is_file()):
                command += ['--check-access']
            if dry_run:
                command += ['--dry-run']
            execute(command, log)
            if not dry_run:
                if len(list(work.glob('*.lst'))) != 2:
                    raise SyncError('rclone did not leave both history listings. Initialization was not recorded.')
                write_json(ready, {'settings': settings, 'last_success': run_id})
                print('References sync completed; baseline/history saved.', flush=True)
            else:
                print('Preview completed. No initialized baseline was created or advanced.', flush=True)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('mode', choices=('preview', 'setup', 'sync'))
    parser.add_argument('--apply', action='store_true', help='Explicitly permit initial setup')
    parser.add_argument('--rebaseline', action='store_true', help='Explicitly reconcile changed/lost history; never automatic')
    parser.add_argument('--local', type=Path, default=Path.home() / 'references')
    parser.add_argument('--remote', default='dropbox:references')
    parser.add_argument('--remote-backups', default='dropbox:references-backups')
    parser.add_argument('--filters', type=Path, default=Path(__file__).with_suffix('.filters'))
    parser.add_argument('--state-dir', type=Path,
                        default=Path(os.environ.get('XDG_STATE_HOME', str(Path.home() / '.local/state'))) / 'references-sync')
    parser.add_argument('--rclone', default='rclone')
    args = parser.parse_args()
    # Let Emacs stop the wrapper and its rclone child cleanly.
    signal.signal(signal.SIGTERM, interrupted)
    try:
        run(args)
    except (SyncError, OSError, ValueError, KeyError) as error:
        print(f'STOPPED: {error}', file=sys.stderr, flush=True)
        return 1
    except KeyboardInterrupt:
        print('Interrupted. Sync history was not reset; inspect the log before retrying.', file=sys.stderr)
        return 130
    return 0


if __name__ == '__main__':
    sys.exit(main())
