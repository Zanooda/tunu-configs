"""Exercise the bootloader protocol offline. Never open a CAN socket."""

import hashlib
import importlib.util
import io
from pathlib import Path
import struct
import tempfile
import unittest
from unittest.mock import Mock, patch

SOURCE = Path(__file__).resolve().parents[1] / 'tools/bootloader/bootloader.py'
spec = importlib.util.spec_from_file_location('bootloader', SOURCE)
bl = importlib.util.module_from_spec(spec)
spec.loader.exec_module(bl)
UUID = 'ab' * 12
IMAGE = bytes(range(240)) * 22


class BootloaderTests(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        self.backup = Path(tmp.name) / 'before.bin'
        self.sector = bytearray(bl.BLANK)
        self.writes = []
        self.bus = Mock()
        self.bus.query.side_effect = self.query
        self.info = dict(hw_name='TUNU', major=7, minor=0, uuid=UUID)
        self.mock(bl.time, 'sleep')
        self.mock(bl, 'load_reader')
        self.mock(bl.flash, 'cmd_version', return_value=self.info)
        self.inhibit = self.mock(bl.flash, 'cmd_output_disable', return_value=True)
        self.mock(bl, 'LOADER_SHA256', new=hashlib.sha256(IMAGE).hexdigest())
        self.mock(bl.sys, 'stdout', new=io.StringIO())
        self.redis = self.mock(bl.subprocess, 'check_output', side_effect=lambda cmd, **kw:
                               'stand-by\ndown\nlocked\n' if 'vehicle' in cmd else 'idle\nidle\n')

    def mock(self, obj, name, **kwargs):
        p = patch.object(obj, name, **kwargs)
        self.addCleanup(p.stop)
        return p.start()

    def query(self, cmd, **kwargs):
        if cmd[0] == 14:
            return b'\x0e' + bl.flash.be32(1470992211)
        if cmd[0] == 17:
            return b'\x11' + bl.flash.be32(2384027283)
        if cmd[0] == 4:
            return bytes([4]) + bytes(53)
        if cmd[0] == 138:
            page = int(cmd[1:-2].split()[-1])
            header = b'\x24BL11' + bl.flash.be16(page)
            pos = page * 256
            if self.sector[pos:] == bl.BLANK[pos:]:
                return header + bl.flash.be16(512 - page)
            return header + b'\0\0' + self.sector[pos:pos + 256]
        self.assertEqual(cmd[0], 3)
        self.assertEqual(kwargs['retries'], 1)
        self.assertEqual(self.backup.read_bytes(), bl.BLANK)
        pos = int.from_bytes(cmd[1:5], 'big') - 393216
        self.assertGreaterEqual(pos, 0)
        self.assertLessEqual(pos + len(cmd[5:]), len(IMAGE))
        self.writes.append(pos)
        self.sector[pos:pos + len(cmd[5:])] = cmd[5:]
        return b'\x03\x01' + cmd[1:5]

    def install(self):
        bl.provision(self.bus, UUID, b'reader', self.backup, IMAGE)

    def test_backup_before_write_and_full_readback(self):
        self.install()
        self.assertEqual(self.writes, list(range(0, len(IMAGE), 384)))
        self.assertEqual(self.sector, IMAGE.ljust(131072, b'\xff'))
        self.inhibit.assert_called_once_with(self.bus, 120000)
        self.assertIn('verified', bl.sys.stdout.getvalue())

    def test_inspect_pinned_loader_without_writing(self):
        self.sector[:len(IMAGE)] = IMAGE
        bl.provision(self.bus, UUID, b'reader', self.backup)
        self.assertEqual(self.backup.read_bytes(), self.sector)
        self.assertIn('Verified generic', bl.sys.stdout.getvalue())
        self.inhibit.assert_not_called()
        self.assertFalse(self.writes)

    def test_one_non_erased_byte_at_end_prevents_install(self):
        self.sector[-1] = 0
        with self.assertRaisesRegex(RuntimeError, 'not empty'):
            self.install()
        self.assertEqual(self.backup.read_bytes(), self.sector)
        self.assertFalse(self.writes)

    def test_failed_backup_or_inhibition_prevents_write(self):
        self.backup.write_bytes(b'previous')
        with self.assertRaises(FileExistsError):
            self.install()
        self.assertEqual(self.backup.read_bytes(), b'previous')
        self.backup = self.backup.with_name('another.bin')
        self.inhibit.return_value = False
        with self.assertRaisesRegex(RuntimeError, 'inhibition'):
            self.install()
        self.assertFalse(self.writes)

    def test_recheck_identity_before_write(self):
        self.inhibit.side_effect = lambda *_: self.info.update(uuid='00' * 12) or True
        with self.assertRaisesRegex(RuntimeError, 'UUID'):
            self.install()
        self.assertFalse(self.writes)

    def test_guard_rejects_wrong_firmware_rotation_fault_and_unlocked_state(self):
        for change in ({'major': 6}, {'minor': 1}, {'hw_name': 'VESC Express'}):
            with patch.dict(self.info, change), self.assertRaises(RuntimeError):
                self.install()
        for cmd_id, offset in ((14, 1), (17, 1), (4, 23), (4, 53)):
            def changed(cmd, **kwargs):
                reply = bytearray(self.query(cmd, **kwargs))
                if cmd[0] == cmd_id:
                    reply[offset] ^= 1
                return reply
            self.bus.query.side_effect = changed
            with self.assertRaises(RuntimeError):
                self.install()
        self.redis.side_effect = None
        self.redis.return_value = 'stand-by\ndown\nunlocked\n'
        with self.assertRaisesRegex(RuntimeError, 'locked'):
            self.install()
        self.assertFalse(self.writes)

    def test_stop_on_wrong_write_ack(self):
        def wrong_ack(cmd, **kw):
            reply = self.query(cmd, **kw)
            return b'\x03\x01\0\0\0\0' if cmd[0] == 3 else reply
        self.bus.query.side_effect = wrong_ack
        with self.assertRaisesRegex(IOError, 'unconfirmed'):
            self.install()
        self.assertEqual(self.writes, [0])

    def test_stale_malformed_or_oversized_inventory_rejected(self):
        for page, skip, extra in ((1, 1, 0), (0, 0, 0), (0, 513, 0), (0, 1, 256), (0, 0, 1)):
            self.bus.query.side_effect = None
            self.bus.query.return_value = b'\x24BL11' + struct.pack('>HH', page, skip) + bytes(extra)
            with self.assertRaises(IOError):
                bl.snapshot(self.bus)

    def test_inconsistent_backup_and_corrupt_tail(self):
        with patch.object(bl, 'snapshot', side_effect=[bl.BLANK, bytes(bl.SECTOR)]):
            with self.assertRaisesRegex(IOError, 'inconsistent'):
                self.install()
        self.assertFalse(self.writes)
        bad = IMAGE.ljust(bl.SECTOR - 1, b'\xff') + b'\0'
        with patch.object(bl, 'snapshot', side_effect=[bl.BLANK, bl.BLANK, bad]):
            with self.assertRaisesRegex(IOError, 'readback mismatch'):
                self.install()
