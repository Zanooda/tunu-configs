# TUNU bootloader recovery over CAN

A controller can boot and accept a firmware upload even when the bootloader sector is empty. The running firmware stages the new application, but a separate bootloader has to copy it. A timeout or the reported firmware version alone cannot tell you whether that bootloader is present.

This tool checks sector 11 on a **1 MiB STM32F405 TUNU running release 7.00**. It uses the running firmware's LispBM native library interface and the same [bootloader upload path as VESC Tool](https://github.com/vedderb/vesc_tool/blob/master/vescinterface.cpp). It does not erase flash, jump to the bootloader, update application firmware, or manage ECU power. Do not erase the firmware staging area as a probe: sectors 8 through 10 also hold the Lisp image, UI and source with imports.

## Prepare offline

Build the fixed-range reader with Arm GNU Toolchain 14.3.Rel1 on Linux and the [7.00 C library SDK](https://github.com/Zanooda/tunu-fw/tree/3cd8d6d912fe97d8db98f58d624049224fd03b5f/lispBM/c_libs). From the repository root:

```sh
make -C tools/bootloader SDK=/path/to/tunu-fw/lispBM/c_libs
```

The tool checks the reader's SHA-256 before connecting. For installation only, also obtain [generic.bin from bldc-bootloader](https://github.com/vedderb/bldc-bootloader/blob/2cdb1675d11447715bef6daad17fdf541344f37e/build_all/generic.bin). This is the `HW_VER=0` build without board-specific LED or shutdown outputs. Only that exact image is accepted. Neither binary is distributed here.

Copy `tunu-flash.py`, `tools/bootloader/bootloader.py` and `tools/bootloader/build/inventory.bin` to the MDB preserving their relative paths. Run from the directory containing `tunu-flash.py`. The MDB needs Python 3, SocketCAN (`can0`, node 70) and `redis-cli`.

## Inspect or provision

Keep the scooter locked in stand-by, kickstand down, with stable ECU power throughout. Do not operate the throttle or run another CAN maintenance tool. Start with a freshly powered ECU, a healthy Lisp app and a backup of the controller configuration and [Lisp program](../../FLASHING.md). Check the UUID against your target records:

```sh
python3 tunu-flash.py --no-engine version
```

Set `UUID` to the expected 24 hex digits. Choose **one** command per ECU boot. The reader runs from a temporary Lisp byte array that must stay allocated until power-off. A second load in the same session is refused.

```sh
# Inspect only. The backup must be a new file.
python3 tools/bootloader/bootloader.py --uuid "$UUID" \
  --reader tools/bootloader/build/inventory.bin --backup sector11.bin

# Or back up and install only if every byte is erased.
python3 tools/bootloader/bootloader.py --uuid "$UUID" \
  --reader tools/bootloader/build/inventory.bin --backup before-install.bin \
  --install-if-empty /path/to/generic.bin
```

Both modes read the entire 128 KiB sector twice and require identical results before saving. Inspection reports an empty sector, the pinned generic image with an erased tail, or unknown contents. Unknown does not mean broken. Installation requires a successful backup and confirmed app output inhibition before writing. The 120-second inhibition is temporary and does not replace securing the vehicle.

The tool writes only the bootloader bytes and checks the full sector including the unused tail. After installation, power the ECU off and back on, inspect again with a fresh backup filename, and check for `Verified generic bootloader and erased tail`. Verify the Lisp app and normal telemetry before returning the controller to service.

If a write is interrupted or verification fails, do not attempt an application update. Inspect again after a power cycle. A partially written sector counts as populated; this tool will not erase or overwrite it.

Run the offline protocol tests with `python3 -m unittest discover -s tests -p test_bootloader.py`.
