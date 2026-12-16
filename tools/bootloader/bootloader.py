#!/usr/bin/env python3
"""Back up a TUNU 7.00 bootloader sector or provision an empty one from the MDB."""

import argparse
from contextlib import ExitStack
import fcntl
import hashlib
import importlib.util
import os
from pathlib import Path
import struct
import subprocess
import sys
import time

ROOT = Path(__file__).resolve().parents[2]
spec = importlib.util.spec_from_file_location('tunu_flash', ROOT / 'tunu-flash.py')
flash = importlib.util.module_from_spec(spec)
spec.loader.exec_module(flash)

READER_SHA256 = 'd00f8b09318915ed43d40bf20c65c116f4c09f5e57215f82a5b72f81207e08b6'
LOADER_SIZE = 5280
LOADER_SHA256 = '91d4e2e09594b422ec5e1aa976adc75fdfcaac455b59efa31aa304571242df06'
SECTOR = 128 * 1024
PAGE = 256
BLANK = b'\xff' * SECTOR
COMM_GET_VALUES = 4
COMM_CUSTOM_APP_DATA = 36
COMM_WRITE_NEW_APP_DATA = 3


def checked_file(path, digest):
    data = path.read_bytes()
    if hashlib.sha256(data).hexdigest() != digest:
        raise ValueError(f'unexpected SHA-256 for {path}')
    return data


def check_vehicle():
    def fields(*args):
        return subprocess.check_output(['redis-cli', '--raw', 'HMGET', *args],
                                       text=True, timeout=3).splitlines()

    if fields('vehicle', 'state', 'kickstand', 'handlebar:lock-state') != ['stand-by', 'down', 'locked']:
        raise RuntimeError('requires locked stand-by with the kickstand down')
    if fields('ota', 'status:mdb', 'status:dbc') != ['idle', 'idle']:
        raise RuntimeError('OTA is not idle')


def guard(bus, uuid):
    check_vehicle()
    info = flash.cmd_version(bus)
    if not info or info['hw_name'] != 'TUNU' or (info['major'], info['minor']) != (7, 0):
        raise RuntimeError('expected TUNU firmware 7.00')
    if len(info['uuid']) != 24 or info['uuid'] != uuid:
        raise RuntimeError('controller UUID mismatch')
    # Development builds also report 7.00 but use a different configuration layout.
    for cmd, signature in ((14, 1470992211), (17, 2384027283)):
        config = bus.query([cmd])
        if not config or config[1:5] != flash.be32(signature):
            raise RuntimeError('unexpected TUNU 7.00 configuration signature')
    values = bus.query([COMM_GET_VALUES])
    if not values or len(values) < 54 or struct.unpack_from('>i', values, 23)[0] or values[53]:
        raise RuntimeError('missing telemetry, nonzero RPM or controller fault')


def load_reader(bus, code):
    def expect(expr, result):
        lines = flash.cmd_repl(bus, expr)
        if f'> {result}' not in lines:
            raise RuntimeError(f'reader initialization failed: {lines}. Power cycle before retrying.')

    # Keep the byte array rooted while the extension table references it. A second
    # load in the same Lisp session would invalidate the first registration.
    expect('(match (trap tunu-bl-reader) ((exit-error variable_not_bound) '
           f'(buflen (def tunu-bl-reader (bufcreate {len(code)})))) (_ nil))', len(code))
    for pos in range(0, len(code), 100):
        chunk = code[pos:pos + 100]
        numbers = ' '.join(map(str, chunk))
        end = pos + len(chunk)
        expect(f'(progn (bufcpy tunu-bl-reader {pos} [{numbers}] 0 {len(chunk)}) '
               f'(crc16 tunu-bl-reader {end}))', flash.crc16(code[:end]))
    expect(f'(if (= (crc16 tunu-bl-reader) {flash.crc16(code)}) '
           '(load-native-lib tunu-bl-reader) nil)', 't')


def snapshot(bus):
    data = bytearray()
    while len(data) < SECTOR:
        page = len(data) // PAGE
        if page % 16 == 0:
            check_vehicle()
        cmd = bytes([flash.COMM_LISP_REPL_CMD]) + b'(ext-bl-inventory %d)\0' % page
        # The REPL ignores commands within 500 ms of its previous evaluation.
        for _ in range(3):
            time.sleep(0.65)
            reply = bus.query(cmd, expect_id=COMM_CUSTOM_APP_DATA, retries=1, timeout=1.5)
            if reply and reply[1:7] == b'BL11' + flash.be16(page):
                break
        else:
            raise IOError(f'no inventory reply for page {page}')
        if len(reply) not in (9, 9 + PAGE):
            raise IOError('invalid inventory reply length')
        skip = struct.unpack_from('>H', reply, 7)[0]
        if skip and len(reply) == 9 and page + skip <= SECTOR // PAGE:
            data.extend(BLANK[:skip * PAGE])
        elif not skip and len(reply) == 9 + PAGE:
            data.extend(reply[9:])
        else:
            raise IOError('invalid inventory page or skip count')
    return bytes(data)


def provision(bus, uuid, reader, backup, loader=None):
    guard(bus, uuid)
    load_reader(bus, reader)
    before = snapshot(bus)
    if snapshot(bus) != before:
        raise IOError('inconsistent bootloader reads')
    with os.fdopen(os.open(backup, os.O_CREAT | os.O_EXCL | os.O_WRONLY, 0o600), 'wb') as out:
        out.write(before)
        out.flush()
        os.fsync(out.fileno())
    print(f'{backup}: {len(before)} bytes, SHA-256 {hashlib.sha256(before).hexdigest()}', flush=True)
    if before != BLANK:
        if loader is not None:
            raise RuntimeError('sector is not empty; refusing to overwrite it')
        if (hashlib.sha256(before[:LOADER_SIZE]).hexdigest() == LOADER_SHA256
                and before[LOADER_SIZE:] == BLANK[LOADER_SIZE:]):
            print('Verified generic bootloader and erased tail')
        else:
            print('Sector is populated; unknown contents')
        return
    print('Bootloader sector is empty')
    if loader is None:
        return

    if not flash.cmd_output_disable(bus, 120000):
        raise RuntimeError('app output inhibition not confirmed')
    guard(bus, uuid)
    # VESC Tool's HW_TYPE_VESC bootloader offset is relative to sector 8.
    # Do not erase scratch (shared with Lisp), erase sector 11, or jump.
    for pos in range(0, len(loader), 384):
        offset = flash.be32(3 * SECTOR + pos)
        request = bytes([COMM_WRITE_NEW_APP_DATA]) + offset + loader[pos:pos + 384]
        ack = bus.query(request, retries=1, timeout=8)
        if ack != bytes([COMM_WRITE_NEW_APP_DATA, 1]) + offset:
            raise IOError(f'unconfirmed bootloader write at byte {pos}; inspect before retrying')
    if snapshot(bus) != loader.ljust(SECTOR, b'\xff'):
        raise IOError('bootloader readback mismatch; do not start a firmware update')
    print('Bootloader written and verified. Power cycle and inspect again before updating firmware.')


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--uuid', required=True, help='expected controller UUID from tunu-flash.py version')
    parser.add_argument('--reader', type=Path, required=True, help='compiled inventory.bin')
    parser.add_argument('--backup', type=Path, required=True, help='new file for the full original sector')
    parser.add_argument('--install-if-empty', metavar='GENERIC.BIN', type=Path,
                        help='install the pinned generic bootloader only if the entire sector is erased')
    args = parser.parse_args()
    reader = checked_file(args.reader, READER_SHA256)
    loader = checked_file(args.install_if_empty, LOADER_SHA256) if args.install_if_empty else None
    with ExitStack() as stack:
        for path in ('/run/lock/tunu-battery-current.lock', '/run/vesc-profile-toggle/lock'):
            Path(path).parent.mkdir(parents=True, exist_ok=True)
            lock = stack.enter_context(open(path, 'a'))
            fcntl.flock(lock, fcntl.LOCK_EX | fcntl.LOCK_NB)
        bus = flash.VescCan('can0', 70, 253, 2.0)
        stack.callback(bus.close)
        provision(bus, args.uuid.lower(), reader, args.backup, loader)


if __name__ == '__main__':
    try:
        main()
    except (OSError, RuntimeError, ValueError, subprocess.SubprocessError) as error:
        sys.exit(str(error))
