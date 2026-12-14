"""Integration checks using real rclone with disposable local folders, never Dropbox."""

import os
from pathlib import Path
import shutil
import subprocess
import sys
import tempfile
import unittest


SCRIPT = Path(__file__).with_name('references-sync.py')


@unittest.skipUnless(shutil.which('rclone'), 'rclone is required')
class ReferencesSyncChecks(unittest.TestCase):
    def setUp(self):
        temporary = tempfile.TemporaryDirectory(prefix='references-sync-check-')
        self.addCleanup(temporary.cleanup)
        self.base = Path(temporary.name)
        self.local = self.base / 'local'
        self.cloud = self.base / 'cloud'
        self.backups = self.base / 'cloud-backups'
        self.state = self.base / 'state'
        self.filters = self.base / 'filters'
        self.filters.write_text('- *.swp\n')
        self.local.mkdir()
        self.cloud.mkdir()
        # Enough files for a single intentional deletion to fall below 5%.
        for index in range(60):
            name = f'document-{index:02}.txt'
            for root in (self.local, self.cloud):
                (root / name).write_text(f'original {index}\n')
                os.utime(root / name, (1_700_000_000, 1_700_000_000))

    def command(self, mode, *extra, succeeds=True):
        result = subprocess.run(
            [sys.executable, str(SCRIPT), mode,
             '--local', str(self.local), '--remote', str(self.cloud),
             '--remote-backups', str(self.backups), '--state-dir', str(self.state),
             '--filters', str(self.filters), *extra],
            capture_output=True, text=True, timeout=60)
        if succeeds:
            self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
        else:
            self.assertNotEqual(result.returncode, 0, result.stdout + result.stderr)
        return result

    def snapshot(self, root):
        return {str(path.relative_to(root)): path.read_bytes()
                for path in root.rglob('*') if path.is_file()}

    def initialized(self):
        self.command('setup', '--apply')
        self.assertTrue((self.state / 'ready.json').is_file())

    def test_preview_does_not_change_either_collection_or_initialize(self):
        (self.cloud / 'cloud-only.pdf').write_text('cloud only')
        (self.local / 'local-only.pdf').write_text('local only')
        before = self.snapshot(self.local), self.snapshot(self.cloud)
        self.command('preview')
        self.assertEqual(before, (self.snapshot(self.local), self.snapshot(self.cloud)))
        self.assertFalse((self.state / 'ready.json').exists())
        self.command('sync', succeeds=False)
        self.command('setup', succeeds=False)
        self.assertEqual(before, (self.snapshot(self.local), self.snapshot(self.cloud)))

    def test_setup_merges_partial_collections_and_backs_up_overwrites(self):
        (self.local / 'local-only.pdf').write_text('local only')
        (self.cloud / 'cloud-only.pdf').write_text('cloud only')
        (self.local / 'document-00.txt').write_text('new local version')
        (self.cloud / 'document-01.txt').write_text('new cloud version')
        self.initialized()
        self.assertEqual(self.snapshot(self.local), self.snapshot(self.cloud))
        self.assertEqual((self.local / 'document-00.txt').read_text(), 'new local version')
        self.assertEqual((self.local / 'document-01.txt').read_text(), 'new cloud version')
        self.assertIn(b'original 0\n', self.snapshot(self.backups).values())
        self.assertIn(b'original 1\n', self.snapshot(self.state / 'backups').values())
        self.command('setup', '--apply', succeeds=False)

    def test_repeated_initial_previews_allow_setup_and_normal_sync(self):
        before = self.snapshot(self.local), self.snapshot(self.cloud)
        for _ in range(3):
            self.command('preview')
        self.assertEqual(before, (self.snapshot(self.local), self.snapshot(self.cloud)))
        self.assertFalse((self.state / 'ready.json').exists())
        self.initialized()
        self.command('sync')
        self.assertEqual(self.snapshot(self.local), self.snapshot(self.cloud))

    def test_real_history_without_initialization_record_still_blocks_setup(self):
        self.initialized()
        (self.state / 'ready.json').unlink()
        before = self.snapshot(self.local), self.snapshot(self.cloud)
        for mode, options in (('preview', ()), ('setup', ('--apply',))):
            result = self.command(mode, *options, succeeds=False)
            self.assertIn('earlier bisync files', result.stderr)
        self.assertEqual(before, (self.snapshot(self.local), self.snapshot(self.cloud)))
        self.assertFalse((self.state / 'ready.json').exists())

    def test_new_empty_computer_downloads_cloud_instead_of_deleting_it(self):
        self.initialized()
        before = self.snapshot(self.cloud)
        self.local = self.base / 'second-computer'
        self.local.mkdir()
        self.state = self.base / 'second-state'
        self.command('preview')
        self.assertEqual(before, self.snapshot(self.cloud))
        self.initialized()
        self.assertEqual(before, self.snapshot(self.cloud))
        self.assertEqual(before, self.snapshot(self.local))

    def test_normal_sync_propagates_edits_and_deletions_with_backups(self):
        self.initialized()
        (self.local / 'document-00.txt').write_text('edited locally')
        (self.cloud / 'document-01.txt').write_text('edited remotely')
        (self.local / 'document-02.txt').unlink()
        before = self.snapshot(self.local), self.snapshot(self.cloud)
        baseline = (self.state / 'ready.json').read_bytes()
        self.command('preview')
        self.assertEqual(before, (self.snapshot(self.local), self.snapshot(self.cloud)))
        self.assertEqual(baseline, (self.state / 'ready.json').read_bytes())
        self.command('sync')
        self.assertEqual(self.snapshot(self.local), self.snapshot(self.cloud))
        self.assertFalse((self.cloud / 'document-02.txt').exists())
        self.assertIn(b'original 2\n', self.snapshot(self.backups).values())
        self.assertIn(b'original 0\n', self.snapshot(self.backups).values())
        self.assertIn(b'original 1\n', self.snapshot(self.state / 'backups').values())

    def test_conflicting_edits_keep_both_versions(self):
        self.initialized()
        (self.local / 'document-00.txt').write_text('independent local edit')
        (self.cloud / 'document-00.txt').write_text('independent cloud edit')
        self.command('sync')
        for root in (self.local, self.cloud):
            values = self.snapshot(root).values()
            self.assertIn(b'independent local edit', values)
            self.assertIn(b'independent cloud edit', values)

    def test_large_deletion_batch_stops_without_deleting_cloud_files(self):
        self.initialized()
        before = self.snapshot(self.cloud)
        for index in range(10):
            (self.local / f'document-{index:02}.txt').unlink()
        result = self.command('sync', succeeds=False)
        self.assertIn('max-delete', result.stdout)
        self.assertEqual(before, self.snapshot(self.cloud))

    def test_missing_markers_history_and_changed_filters_stop(self):
        self.initialized()
        before = self.snapshot(self.cloud)
        marker = self.local / 'RCLONE_TEST'
        marker.unlink()
        self.assertIn('RCLONE_TEST', self.command('sync', succeeds=False).stderr)
        marker.write_text('restored marker')
        self.filters.write_text('- *.swp\n- *.tmp\n')
        self.assertIn('filters changed', self.command('sync', succeeds=False).stderr)
        self.filters.write_text('- *.swp\n')
        next((self.state / 'bisync').glob('*.lst')).unlink()
        self.assertIn('history', self.command('sync', succeeds=False).stderr)
        self.assertEqual(before, self.snapshot(self.cloud))

    def test_failed_setup_is_not_marked_ready_and_overlapping_backups_rejected(self):
        self.cloud = self.base / 'missing-cloud'
        self.command('setup', '--apply', succeeds=False)
        self.assertFalse((self.state / 'ready.json').exists())
        self.cloud.mkdir()
        self.backups = self.cloud / 'bad-backups'
        self.assertIn('must not overlap', self.command('preview', succeeds=False).stderr)

    def test_missing_local_folder_is_not_recreated_during_normal_sync(self):
        self.initialized()
        before = self.snapshot(self.cloud)
        shutil.rmtree(self.local)
        self.assertIn('folder is missing', self.command('sync', succeeds=False).stderr)
        self.assertFalse(self.local.exists())
        self.assertEqual(before, self.snapshot(self.cloud))


if __name__ == '__main__':
    unittest.main(verbosity=2)
