"""Unit tests for the mouse-pollrate tool (stdlib unittest, no third-party deps).

The tool is an extension-less PEP 723 uv script, so it is loaded as a module by path. Its top
level only defines things (guarded by __main__), so importing is safe on any platform.
Run: python3 -m unittest discover -s modules/peripherals/tests -t modules/peripherals/tests -v
"""

import contextlib
import importlib.machinery
import importlib.util
import io
import json
import sys
import tempfile
import unittest
from functools import partial
from pathlib import Path
from unittest import mock

# Don't write a .pyc into modules/peripherals/bin/__pycache__ - dotup links everything under a
# module's bin/, and that cache dir is not a tool to put on PATH.
sys.dont_write_bytecode = True

_TOOL = Path(__file__).resolve().parents[1] / "bin" / "mouse-pollrate"
_loader = importlib.machinery.SourceFileLoader("mouse_pollrate", str(_TOOL))
# Python 3.15's type stubs dropped SourceFileLoader.load_module but spec_from_loader's expected
# loader type still requires it, so the type checker rejects a loader that works at runtime.
_spec = importlib.util.spec_from_loader(
    "mouse_pollrate",
    _loader,  # ty: ignore[invalid-argument-type]
)
assert _spec is not None
mp = importlib.util.module_from_spec(_spec)
sys.modules["mouse_pollrate"] = mp
_loader.exec_module(mp)

# Report descriptor prefixes of the M75's Corsair command interface and its mouse interface.
COMMAND_DESCRIPTOR = bytes.fromhex("0642ff 0901 a101 0901 1500 26ff00 7508 958f 8100 c0")
MOUSE_DESCRIPTOR = bytes.fromhex("0501 0902 a101 0901 a100 c0 c0")
SECOND_VENDOR_DESCRIPTOR = bytes.fromhex("0642ff 0902 a101 c0")


def reply(command, status=0, value=0):
    data = bytes([0x00, command, status, value & 0xFF, (value >> 8) & 0xFF, 0])
    return data.ljust(mp.REPORT_SIZE, b"\x00")


class FakeMouse:
    """Answers GET/SET like the M75 and reconnects (new identity) after every SET."""

    def __init__(self, rate=4, max_rate=7, noise=None):
        self.rate = rate
        self.max_rate = max_rate
        self.reconnects = 0
        self.sent = []
        self.noise = noise or []

    def find(self):
        return mp.Found(f"device-{self.reconnects}", "fake", lambda: FakeConnection(self))


class FakeConnection:
    def __init__(self, mouse):
        self.mouse = mouse
        self.pending = list(mouse.noise)

    def send(self, packet):
        mouse = self.mouse
        mouse.sent.append(packet)
        command, prop, value = packet[1], packet[2], packet[4] | (packet[5] << 8)
        if command == mp.CMD_GET:
            answer = {mp.PROP_POLL_RATE: mouse.rate, mp.PROP_MAX_POLL_RATE: mouse.max_rate}[prop]
            self.pending.append(reply(command, value=answer))
        elif command == mp.CMD_SET:
            mouse.rate = value
            mouse.reconnects += 1
            self.pending.append(reply(command))

    def receive(self, timeout):
        return self.pending.pop(0) if self.pending else None

    def close(self):
        pass


def no_sleep(_seconds):
    pass


class PacketTests(unittest.TestCase):
    def test_build_packet_layout(self):
        packet = mp.build_packet(mp.CMD_SET, mp.PROP_POLL_RATE, 7)
        self.assertEqual(len(packet), 128)
        self.assertEqual(packet[:6], bytes([0x08, 0x01, 0x01, 0x00, 0x07, 0x00]))
        self.assertEqual(set(packet[6:]), {0})

    def test_parse_reply_reads_little_endian_value(self):
        self.assertEqual(mp.parse_reply(reply(mp.CMD_GET, value=0x1BF0), mp.CMD_GET), 0x1BF0)

    def test_parse_reply_ignores_reply_to_other_command(self):
        self.assertIsNone(mp.parse_reply(reply(mp.CMD_SET), mp.CMD_GET))

    def test_parse_reply_ignores_reports_not_starting_with_zero(self):
        self.assertIsNone(mp.parse_reply(bytes([0x01, mp.CMD_GET, 0, 6, 0, 0]), mp.CMD_GET))

    def test_parse_reply_raises_on_error_status(self):
        with self.assertRaises(mp.MouseError):
            mp.parse_reply(reply(mp.CMD_GET, status=0x05), mp.CMD_GET)


class DescriptorTests(unittest.TestCase):
    def test_command_interface(self):
        self.assertEqual(mp.top_level_usage(COMMAND_DESCRIPTOR), (0xFF42, 0x01))

    def test_mouse_interface(self):
        self.assertEqual(mp.top_level_usage(MOUSE_DESCRIPTOR), (0x01, 0x02))

    def test_four_byte_usage_includes_usage_page(self):
        self.assertEqual(mp.top_level_usage(bytes.fromhex("0b0100 42ff a101")), (0xFF42, 0x01))

    def test_no_collection(self):
        self.assertIsNone(mp.top_level_usage(b""))
        self.assertIsNone(mp.top_level_usage(bytes.fromhex("0642ff 0901")))

    def test_hid_id_match(self):
        self.assertTrue(mp.is_target_device("DRIVER=hid-generic\nHID_ID=0003:00001B1C:00001BF0\n"))
        self.assertFalse(mp.is_target_device("HID_ID=0003:00001B1C:00001B9E\n"))
        self.assertFalse(mp.is_target_device("HID_ID=0005:00001B1C:00001BF0\n"))
        self.assertFalse(mp.is_target_device("DRIVER=hid-generic\n"))


class LinuxBackendTests(unittest.TestCase):
    def make_node(self, root, name, hid_dir, hid_id, descriptor):
        device = root / "devices" / hid_dir
        device.mkdir(parents=True)
        (device / "uevent").write_text(f"DRIVER=hid-generic\nHID_ID={hid_id}\n")
        (device / "report_descriptor").write_bytes(descriptor)
        node = root / "class" / name
        node.mkdir(parents=True)
        (node / "device").symlink_to(device)

    def test_finds_command_interface_of_the_m75_only(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            m75 = "0003:00001B1C:00001BF0"
            self.make_node(root, "hidraw0", "0003:1B1C:1BF0.0001", m75, MOUSE_DESCRIPTOR)
            self.make_node(
                root, "hidraw1", "0003:1B1C:1B9E.0002", "0003:00001B1C:00001B9E", COMMAND_DESCRIPTOR
            )
            self.make_node(root, "hidraw2", "0003:1B1C:1BF0.0003", m75, SECOND_VENDOR_DESCRIPTOR)
            self.make_node(root, "hidraw3", "0003:1B1C:1BF0.0004", m75, COMMAND_DESCRIPTOR)

            found = mp.LinuxBackend(sysfs=root / "class", dev=Path("/dev")).find()

            self.assertIsNotNone(found)
            self.assertEqual(found.name, "/dev/hidraw3")
            self.assertTrue(found.identity.endswith("0003:1B1C:1BF0.0004"))

    def test_returns_none_without_m75(self):
        with tempfile.TemporaryDirectory() as tmp:
            self.assertIsNone(mp.LinuxBackend(sysfs=Path(tmp), dev=Path("/dev")).find())


class SetRateTests(unittest.TestCase):
    def test_sets_waits_for_reconnect_and_verifies(self):
        mouse = FakeMouse(rate=4)
        mp.set_rate(mouse, 8000, sleep=no_sleep)
        self.assertEqual(mouse.rate, 7)
        commands = [(packet[1], packet[2]) for packet in mouse.sent]
        self.assertEqual(
            commands,
            [
                (mp.CMD_GET, mp.PROP_MAX_POLL_RATE),
                (mp.CMD_SET, mp.PROP_POLL_RATE),
                (mp.CMD_GET, mp.PROP_POLL_RATE),
            ],
        )

    def test_refuses_rate_above_device_maximum(self):
        mouse = FakeMouse(rate=4, max_rate=5)
        with self.assertRaises(mp.MouseError):
            mp.set_rate(mouse, 4000, sleep=no_sleep)
        self.assertEqual(mouse.rate, 4)
        self.assertNotIn(mp.CMD_SET, [packet[1] for packet in mouse.sent])

    def test_skips_unrelated_reports_before_the_reply(self):
        mouse = FakeMouse(rate=6, noise=[bytes([0x01, 0x02, 0x03]).ljust(128, b"\x00")])
        self.assertEqual(mp.request(mouse, mp.CMD_GET, mp.PROP_POLL_RATE), 6)

    def test_reports_missing_mouse(self):
        class NoMouse:
            def find(self):
                return None

        with self.assertRaises(mp.MouseError):
            mp.request(NoMouse(), mp.CMD_GET, mp.PROP_POLL_RATE)


class CommandLineTests(unittest.TestCase):
    def run_main(self, mouse, argv):
        """Run the command line against `mouse` and return (exit status, printed output)."""
        output = io.StringIO()
        with (
            mock.patch.object(mp, "make_backend", return_value=mouse),
            mock.patch.object(mp, "running_conflicting_apps", return_value=[]),
            mock.patch.object(mp, "set_rate", partial(mp.set_rate, sleep=no_sleep)),
            contextlib.redirect_stdout(output),
        ):
            status = mp.main(argv)
        return status, output.getvalue()

    def test_rejects_rate_the_mouse_has_no_setting_for(self):
        with self.assertRaises(SystemExit) as raised:
            mp.main(["3000"])
        self.assertEqual(raised.exception.code, 2)

    def test_sets_rate_below_1000(self):
        mouse = FakeMouse(rate=4, max_rate=7)
        status, output = self.run_main(mouse, ["--json", "125"])
        self.assertEqual(status, 0)
        self.assertEqual(json.loads(output), {"previous_rate": 1000, "rate": 125})
        self.assertEqual(mouse.rate, 1)

    def test_json_show(self):
        status, output = self.run_main(FakeMouse(rate=5, max_rate=7), ["--json"])
        self.assertEqual(status, 0)
        self.assertEqual(json.loads(output), {"rate": 2000, "max_rate": 8000})

    def test_json_show_unknown_rate_is_null(self):
        status, output = self.run_main(FakeMouse(rate=9, max_rate=7), ["--json"])
        self.assertEqual(status, 0)
        self.assertEqual(json.loads(output), {"rate": None, "max_rate": 8000})

    def test_json_set(self):
        mouse = FakeMouse(rate=4)
        status, output = self.run_main(mouse, ["--json", "2000"])
        self.assertEqual(status, 0)
        self.assertEqual(mouse.rate, 5)
        self.assertEqual(json.loads(output), {"previous_rate": 1000, "rate": 2000})

    def test_json_set_when_already_at_rate(self):
        mouse = FakeMouse(rate=5)
        status, output = self.run_main(mouse, ["--json", "2000"])
        self.assertEqual(status, 0)
        self.assertNotIn(mp.CMD_SET, [packet[1] for packet in mouse.sent])
        self.assertEqual(json.loads(output), {"previous_rate": 2000, "rate": 2000})

    def test_error_is_plain_text_on_stderr_with_json(self):
        class NoMouse:
            def find(self):
                return None

        errors = io.StringIO()
        with contextlib.redirect_stderr(errors):
            status, output = self.run_main(NoMouse(), ["--json"])
        self.assertEqual(status, 1)
        self.assertEqual(output, "")
        self.assertIn("not found", errors.getvalue())


if __name__ == "__main__":
    unittest.main()
