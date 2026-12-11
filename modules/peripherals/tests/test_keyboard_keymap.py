"""Unit tests for the keyboard-keymap tool (stdlib unittest, no third-party deps).

The tool is an extension-less PEP 723 uv script, so it is loaded as a module by path. Its top
level only defines things (guarded by __main__), so importing is safe on any platform.
Run: python3 -m unittest discover -s modules/peripherals/tests -t modules/peripherals/tests -v
"""

import contextlib
import importlib.machinery
import importlib.util
import io
import json
import os
import random
import sys
import tempfile
import unittest
from pathlib import Path
from unittest import mock

# Don't write a .pyc into modules/peripherals/bin/__pycache__ - dotup links everything under a
# module's bin/, and that cache dir is not a tool to put on PATH.
sys.dont_write_bytecode = True

_TOOL = Path(__file__).resolve().parents[1] / "bin" / "keyboard-keymap"
_loader = importlib.machinery.SourceFileLoader("keyboard_keymap", str(_TOOL))
# Python 3.15's type stubs dropped SourceFileLoader.load_module but spec_from_loader's expected
# loader type still requires it, so the type checker rejects a loader that works at runtime.
_spec = importlib.util.spec_from_loader(
    "keyboard_keymap",
    _loader,  # ty: ignore[invalid-argument-type]
)
assert _spec is not None
kk = importlib.util.module_from_spec(_spec)
sys.modules["keyboard_keymap"] = kk
_loader.exec_module(kk)

X82HE = 3086
BASE, FN_WIN, FN_MAC = kk.TABLES["base"], kk.TABLES["fn-win"], kk.TABLES["fn-mac"]
VENDOR_DESCRIPTOR = bytes.fromhex("06ffff 0902 a101 0902 1580 257f 9540 7508 b102 c0")
KEYBOARD_DESCRIPTOR = bytes.fromhex("0501 0906 a101 0508 c0")


def factory_tables():
    """A plausible factory state: base layer from the key table, a few Fn entries."""
    base = bytearray(kk.TABLE_SIZE)
    for name, slot in kk.X82HE_KEYS.items():
        if name in kk.KEY_CODES:
            base[slot * 4 : slot * 4 + 4] = bytes([0, 0, kk.KEY_CODES[name], 0])
    base[65 * 4 : 65 * 4 + 4] = bytes([10, 1, 0, 0])
    fn_mac = bytearray(kk.TABLE_SIZE)
    fn_mac[24 * 4 : 24 * 4 + 4] = bytes([10, 24, 227, 43])  # factory Cmd+Tab switcher on F4
    fn_mac[18 * 4 : 18 * 4 + 4] = bytes([0, 0, 224, 82])  # Ctrl+Up on F3
    return base, fn_mac


class FakeKeyboard:
    """Answers the settings protocol like the X82HE, keeping its tables in memory."""

    def __init__(self, dev_id=X82HE, profile=0, corrupt_on_write=None):
        self.dev_id = dev_id
        self.profile = profile
        self.corrupt_on_write = corrupt_on_write  # slot that a write also clobbers
        self.tables = {}
        self.factory()
        self.sent = []
        self.reply = bytes(kk.REPORT_SIZE)
        self.closed = 0

    def factory(self):
        base, fn_mac = factory_tables()
        for profile in kk.PROFILES:
            self.tables[("keymatrix", 0, profile)] = bytearray(base)
            for layer in (1, 2, 3):
                self.tables[("keymatrix", layer, profile)] = bytearray(kk.TABLE_SIZE)
            self.tables[("fn", 0, profile)] = bytearray(kk.TABLE_SIZE)
            self.tables[("fn", 1, profile)] = bytearray(fn_mac)

    def slot(self, kind, index, profile, slot):
        return tuple(self.tables[(kind, index, profile)][slot * 4 : slot * 4 + 4])

    def _write(self, kind, index, profile, slot, value):
        self.tables[(kind, index, profile)][slot * 4 : slot * 4 + 4] = value
        if self.corrupt_on_write is not None:
            other = self.corrupt_on_write * 4
            self.tables[(kind, index, profile)][other : other + 4] = b"\xff\xff\xff\xff"

    # Connection protocol
    def set_feature(self, report):
        assert len(report) == kk.REPORT_SIZE
        assert sum(report[:8]) & 0xFF == 0xFF, "bad checksum"
        self.sent.append(report)
        cmd, a = report[0], report[1:7]
        payload = report[8:12]
        if cmd == kk.CMD_GET_INFO:
            self.reply = bytes([cmd, self.dev_id & 0xFF, self.dev_id >> 8, 0, 0, 0, 0, 2, 5])
        elif cmd == kk.CMD_GET_PROFILE:
            self.reply = bytes([cmd, self.profile])
        elif cmd == kk.CMD_GET_KBOPTION:
            self.reply = bytes([cmd, 1])
        elif cmd == kk.CMD_GET_KEYMATRIX:
            profile, _, page, layer = a[:4]
            self.reply = bytes(
                self.tables[("keymatrix", layer, profile)][page * 64 : page * 64 + 64]
            )
        elif cmd == kk.CMD_GET_FN:
            os_id, profile, _, page = a[:4]
            self.reply = bytes(self.tables[("fn", os_id, profile)][page * 64 : page * 64 + 64])
        elif cmd == kk.CMD_SET_KEYMATRIX:
            profile, slot, _, _, _save, layer = a
            self._write("keymatrix", layer, profile, slot, payload)
        elif cmd == kk.CMD_SET_FN:
            os_id, profile, slot = a[:3]
            self._write("fn", os_id, profile, slot, payload)
        elif cmd == kk.CMD_SET_PROFILE:
            self.profile = a[0]
        elif cmd == kk.CMD_FACTORY_RESET:
            self.factory()
        else:
            raise AssertionError(f"unexpected command 0x{cmd:02x}")
        self.reply = self.reply.ljust(kk.REPORT_SIZE, b"\x00")

    def get_feature(self):
        return self.reply

    def close(self):
        self.closed += 1


class FakeBackend:
    def __init__(self, *keyboards):
        self.keyboards = keyboards

    def find_all(self):
        return [kk.Found(f"fake{i}", lambda k=k: k) for i, k in enumerate(self.keyboards)]


def no_sleep(_seconds):
    pass


CONFIG = """
[[keyboards]]
dev_id = 3086
selected_profile = 0

[[keyboards.profiles]]
id = 0

[keyboards.profiles.layers.fn-mac]
f3 = "launch-a"
f4 = "launch-b"

[keyboards.profiles.layers.base]
caps-lock = "left-ctrl"
"""


class ToolTestCase(unittest.TestCase):
    def setUp(self):
        self.tmp = Path(tempfile.mkdtemp())
        env = {"XDG_STATE_HOME": str(self.tmp / "state"), "XDG_CONFIG_HOME": str(self.tmp)}
        patcher = mock.patch.dict(os.environ, env)
        patcher.start()
        self.addCleanup(patcher.stop)

    def write_config(self, text=CONFIG):
        path = self.tmp / "keyboard-keymap" / "config.toml"
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_text(text)
        return path

    def run_tool(self, *argv, keyboard=None, backend=None):
        backend = backend or FakeBackend(keyboard or FakeKeyboard())
        out, err = io.StringIO(), io.StringIO()
        with contextlib.redirect_stdout(out), contextlib.redirect_stderr(err):
            code = kk.main(list(argv), backend=backend, sleep=no_sleep)
        return code, out.getvalue(), err.getvalue()

    def backups(self):
        root = self.tmp / "state" / "keyboard-keymap" / "backups"
        return sorted(root.iterdir()) if root.exists() else []


class FrameTests(unittest.TestCase):
    def test_checksum_makes_header_sum_to_ff(self):
        report = kk.frame(kk.CMD_SET_FN, [1, 0, 24], [3, 0, 162, 2])
        self.assertEqual(report[:12], bytes.fromhex("10 01 00 18 00 00 00 d6 03 00 a2 02"))
        self.assertEqual(len(report), 64)

    def test_keymatrix_write_layout(self):
        keyboard = FakeKeyboard()
        kk.Board(keyboard, no_sleep).write_slot(BASE, 2, 3, (0, 0, 0xE0, 0), save=True)
        self.assertEqual(
            keyboard.sent[-1][:12], kk.frame(0x0A, [2, 3, 0, 0, 1, 0], [0, 0, 0xE0, 0])[:12]
        )
        self.assertEqual(keyboard.slot("keymatrix", 0, 2, 3), (0, 0, 0xE0, 0))

    def test_too_many_arguments(self):
        with self.assertRaises(ValueError):
            kk.frame(0x8F, [0] * 7)

    def test_out_of_range_locations_are_refused_before_sending(self):
        keyboard = FakeKeyboard()
        board = kk.Board(keyboard, no_sleep)
        for profile, slot in ((4, 0), (0, 128), (-1, 0)):
            with self.assertRaises(kk.KeymapError):
                board.write_slot(FN_MAC, profile, slot, (0, 0, 4, 0), save=False)
        with self.assertRaises(kk.KeymapError):
            board.set_profile(4)
        self.assertEqual(keyboard.sent, [])

    def test_reads_table_and_info(self):
        board = kk.Board(FakeKeyboard(), no_sleep)
        self.assertEqual(board.info(), kk.Info(X82HE, "v502"))
        self.assertEqual(board.read_table(FN_MAC, 0)[24], (10, 24, 227, 43))
        self.assertEqual(board.os_mode(), "mac")


class ActionTests(unittest.TestCase):
    def test_names(self):
        cases = {
            "launch-b": (3, 0, 0xA2, 0x02),
            "launch-a": (3, 0, 0x9F, 0x02),
            "backlight-up": (13, 2, 1, 0),
            "f4": (0, 0, 0x3D, 0),
            "cmd+space": (0, 0, 0xE3, 0x2C),
            "Ctrl + Up": (0, 0, 0xE0, 0x52),
            "consumer:0x2a0": (3, 0, 0xA0, 0x02),
            "raw:10,24,227,43": (10, 24, 227, 43),
        }
        for action, entry in cases.items():
            self.assertEqual(kk.encode(action, FN_MAC), entry, action)

    def test_empty_entry_name_depends_on_table(self):
        self.assertEqual(kk.encode("none", FN_MAC), kk.EMPTY)
        self.assertEqual(kk.encode("disabled", BASE), kk.EMPTY)
        with self.assertRaisesRegex(kk.KeymapError, "use 'disabled'"):
            kk.encode("none", BASE)
        with self.assertRaisesRegex(kk.KeymapError, "use 'none'"):
            kk.encode("disabled", FN_WIN)

    def test_errors(self):
        for action in (
            "nope",
            "a+b+c",
            "raw:1,2,3",
            "raw:1,2,3,256",
            "consumer:zz",
            "consumer:0x10000",
        ):
            with self.assertRaises(kk.KeymapError, msg=action):
                kk.encode(action, FN_MAC)

    def test_decode_then_encode_gives_the_same_bytes(self):
        rng = random.Random(1)
        entries = [tuple(rng.randrange(256) for _ in range(4)) for _ in range(2000)]
        entries += [(0, 0, code, 0) for code in range(256)] + [
            (3, 0, lo, hi) for lo in range(256) for hi in (0, 2)
        ]
        entries += list(kk.FUNCTIONS.values()) + [kk.EMPTY]
        for table in (BASE, FN_MAC):
            for entry in entries:
                self.assertEqual(kk.encode(kk.decode(entry, table), table), entry, entry)

    def test_x82he_table_matches_key_codes(self):
        self.assertEqual(len(kk.X82HE_KEYS), 86)
        self.assertEqual(kk.X82HE_KEYS["f4"], 24)
        self.assertEqual(kk.X82HE_KEYS["knob-press"], 92)
        self.assertEqual(len(set(kk.X82HE_KEYS.values())), 86)
        self.assertEqual(kk.KEY_CODES["up"], 0x52)
        self.assertEqual(kk.KEY_CODES["menu"], 0x65)
        self.assertEqual(kk.KEY_CODES["right-gui"], 0xE7)


class ConfigTests(unittest.TestCase):
    def parse(self, text):
        import tomllib

        return kk.parse_config(tomllib.loads(text))

    def test_valid(self):
        [kb] = self.parse(CONFIG)
        self.assertEqual((kb.dev_id, kb.selected_profile), (X82HE, 0))
        self.assertEqual(kb.profiles[0].layers["fn-mac"]["f4"], (3, 0, 0xA2, 0x02))
        self.assertEqual(kb.profiles[0].layers["base"]["caps-lock"], (0, 0, 0xE0, 0))

    def test_errors(self):
        profile = "[[keyboards]]\ndev_id = 3086\n[[keyboards.profiles]]\n"
        cases = {
            "[[keyboards]]\ndev_id = 1\n": "not a supported model",
            "[[keyboards]]\ndev_id = 3086\nselected_profile = 4\n": "selected_profile",
            "[[keyboards]]\ndev_id = 3086\ncolour = 1\n": "unknown setting colour",
            profile: r"profiles\[0\]\.id",
            profile + "id = 9\n": "0 to 3",
            profile + "id = 0\n[[keyboards.profiles]]\nid = 0\n": "configured twice",
            profile + "id = 0\n[keyboards.profiles.layers.fn-linux]\n": "unknown setting fn-linux",
            profile + "id = 0\n[keyboards.profiles.layers.base]\nf13 = 'a'\n": "no key named 'f13'",
            profile + "id = 0\n[keyboards.profiles.layers.base]\nf4 = 'nope'\n": "base.f4: unknown",
            profile + "id = 0\n[keyboards.profiles.layers.base]\nf4 = 3\n": "must be a string",
            "[[keyboards]]\ndev_id = 3086\n[[keyboards]]\ndev_id = 3086\n": "configured twice",
            "[[keyboards]]\ndev_id = true\n": "not a supported model",
        }
        for text, message in cases.items():
            with self.assertRaisesRegex(kk.KeymapError, message, msg=text):
                self.parse(text)

    def test_shipped_config_is_valid(self):
        shipped = _TOOL.parents[1] / "include" / ".config" / "keyboard-keymap" / "config.toml"
        [kb] = kk.load_config(shipped)
        self.assertEqual(kb.profiles[0].layers["fn-mac"]["f4"], (3, 0, 0xA2, 0x02))


class ApplyTests(ToolTestCase):
    def test_diff_changes_nothing(self):
        keyboard = FakeKeyboard()
        code, out, _ = self.run_tool(
            "diff", "--config", str(self.write_config()), keyboard=keyboard
        )
        self.assertEqual(code, 0)
        self.assertIn("f4", out)
        self.assertIn("raw:10,24,227,43  ->  launch-b", out)
        self.assertEqual(keyboard.slot("fn", 1, 0, 24), (10, 24, 227, 43))
        self.assertEqual(self.backups(), [])

    def test_apply_writes_verifies_and_backs_up(self):
        keyboard = FakeKeyboard(profile=2)
        code, out, err = self.run_tool(
            "apply", "--yes", "--config", str(self.write_config()), keyboard=keyboard
        )
        self.assertEqual(code, 0, err)
        self.assertEqual(keyboard.slot("fn", 1, 0, 24), (3, 0, 0xA2, 0x02))
        self.assertEqual(keyboard.slot("fn", 1, 0, 18), (3, 0, 0x9F, 0x02))
        self.assertEqual(keyboard.slot("keymatrix", 0, 0, 3), (0, 0, 0xE0, 0))
        self.assertEqual(keyboard.profile, 0)  # selected_profile
        [backup] = self.backups()
        meta = json.loads((backup / "meta.json").read_text())
        self.assertEqual((meta["dev_id"], meta["active_profile"]), (X82HE, 2))
        self.assertIn("undo with: keyboard-keymap restore", out.lower())

    def test_apply_again_is_a_no_op(self):
        keyboard = FakeKeyboard()
        config = str(self.write_config())
        self.run_tool("apply", "--yes", "--config", config, keyboard=keyboard)
        writes = len(keyboard.sent)
        code, out, _ = self.run_tool("apply", "--yes", "--config", config, keyboard=keyboard)
        self.assertEqual(code, 0)
        self.assertIn("up to date", out)
        self.assertEqual(len(self.backups()), 1)
        self.assertFalse([r for r in keyboard.sent[writes:] if r[0] < 0x80])

    def test_base_layer_is_saved_once_at_the_end_of_a_batch(self):
        config = CONFIG + 'tab = "esc"\n'
        keyboard = FakeKeyboard()
        self.run_tool(
            "apply", "--yes", "--config", str(self.write_config(config)), keyboard=keyboard
        )
        saves = [r[5] for r in keyboard.sent if r[0] == kk.CMD_SET_KEYMATRIX]
        self.assertEqual(saves, [0, 1])

    def test_verification_failure_is_reported(self):
        keyboard = FakeKeyboard(corrupt_on_write=100)
        code, _, err = self.run_tool(
            "apply", "--yes", "--config", str(self.write_config()), keyboard=keyboard
        )
        self.assertEqual(code, 1)
        self.assertIn("verification failed", err)
        self.assertIn("keyboard-keymap restore", err)

    def test_other_models_are_never_written(self):
        keyboard = FakeKeyboard(dev_id=2307)
        code, out, _ = self.run_tool(
            "apply", "--yes", "--config", str(self.write_config()), keyboard=keyboard
        )
        self.assertEqual(code, 0)
        self.assertIn("not connected", out)
        self.assertFalse([r for r in keyboard.sent if r[0] < 0x80])

    def test_refuses_without_terminal_or_yes(self):
        with mock.patch.object(sys.stdin, "isatty", return_value=False):
            code, _, err = self.run_tool("apply", "--config", str(self.write_config()))
        self.assertEqual(code, 1)
        self.assertIn("--yes", err)

    def test_declined_confirmation_writes_nothing(self):
        keyboard = FakeKeyboard()
        with (
            mock.patch.object(sys.stdin, "isatty", return_value=True),
            mock.patch("builtins.input", return_value="n"),
        ):
            self.run_tool("apply", "--config", str(self.write_config()), keyboard=keyboard)
        self.assertFalse([r for r in keyboard.sent if r[0] < 0x80])

    def test_unstable_reads_abort(self):
        keyboard = FakeKeyboard()
        pages_read = 0
        real_set, real_get = keyboard.set_feature, keyboard.get_feature

        def set_feature(report):
            nonlocal pages_read
            pages_read += report[0] in (kk.CMD_GET_FN, kk.CMD_GET_KEYMATRIX)
            real_set(report)

        def get_feature():
            # The second pass over the first table sees different bytes, as if another
            # program's reply got in between.
            reply = real_get()
            return reply[:-1] + b"\x01" if 9 <= pages_read <= 16 else reply

        keyboard.set_feature, keyboard.get_feature = set_feature, get_feature
        code, _, err = self.run_tool(
            "diff", "--config", str(self.write_config()), keyboard=keyboard
        )
        self.assertEqual(code, 1)
        self.assertIn("changed between two reads", err)


class RestoreAndResetTests(ToolTestCase):
    def test_restore_undoes_apply(self):
        keyboard = FakeKeyboard(profile=1)
        self.run_tool("apply", "--yes", "--config", str(self.write_config()), keyboard=keyboard)
        [backup] = self.backups()
        code, _, err = self.run_tool("restore", str(backup), "--yes", keyboard=keyboard)
        self.assertEqual(code, 0, err)
        self.assertEqual(keyboard.slot("fn", 1, 0, 24), (10, 24, 227, 43))
        self.assertEqual(keyboard.slot("keymatrix", 0, 0, 3), (0, 0, 0x39, 0))
        self.assertEqual(keyboard.profile, 1)

    def test_backup_command_covers_every_table(self):
        out_dir = self.tmp / "manual"
        code, _, err = self.run_tool("backup", "--out", str(out_dir))
        self.assertEqual(code, 0, err)
        meta = json.loads((out_dir / "meta.json").read_text())
        self.assertEqual(len(meta["tables"]), 4 * len(kk.TABLES))

    def test_factory_reset(self):
        keyboard = FakeKeyboard()
        self.run_tool("apply", "--yes", "--config", str(self.write_config()), keyboard=keyboard)
        code, out, err = self.run_tool("factory-reset", "--yes", keyboard=keyboard)
        self.assertEqual(code, 0, err)
        self.assertEqual(keyboard.slot("fn", 1, 0, 24), (10, 24, 227, 43))
        self.assertTrue(any(p.name.endswith("before-factory-reset") for p in self.backups()))
        self.assertIn("keyboard-keymap apply", out)


class ShowAndInfoTests(ToolTestCase):
    def test_show(self):
        code, out, _ = self.run_tool("show")
        self.assertEqual(code, 0)
        self.assertRegex(out, r"f4\s+f4\s+none\s+raw:10,24,227,43")
        self.assertRegex(out, r"fn\s+fn\s+none\s+none")

    def test_info(self):
        backend = FakeBackend(FakeKeyboard(), FakeKeyboard(dev_id=2307))
        code, out, _ = self.run_tool("info", backend=backend)
        self.assertEqual(code, 0)
        self.assertIn("Attack Shark X82HE (dev_id 3086, fake0): firmware v502, OS mode mac", out)
        self.assertIn("unsupported RongYuan keyboard (dev_id 2307, fake1)", out)

    def test_show_needs_a_choice_with_two_supported_boards(self):
        code, _, err = self.run_tool("show", backend=FakeBackend(FakeKeyboard(), FakeKeyboard()))
        self.assertEqual(code, 1)
        self.assertIn("--dev-id", err)


class LinuxDiscoveryTests(unittest.TestCase):
    def make_node(self, root, name, hid_id, descriptor):
        device = root / name / "device"
        device.mkdir(parents=True)
        (device / "uevent").write_text(f"DRIVER=hid-generic\nHID_ID={hid_id}\n")
        (device / "report_descriptor").write_bytes(descriptor)

    def test_finds_only_the_settings_interface(self):
        root = Path(tempfile.mkdtemp())
        self.make_node(root, "hidraw5", "0003:00003151:00005029", KEYBOARD_DESCRIPTOR)
        self.make_node(root, "hidraw8", "0003:00003151:00005029", VENDOR_DESCRIPTOR)
        self.make_node(root, "hidraw9", "0003:00003142:00000002", VENDOR_DESCRIPTOR)
        found = kk.LinuxBackend(sysfs=root, dev=Path("/dev")).find_all()
        self.assertEqual([f.name for f in found], ["/dev/hidraw8"])

    def test_vendor_descriptor_usage(self):
        self.assertEqual(kk.top_level_usage(VENDOR_DESCRIPTOR), (0xFFFF, 0x02))

    def test_ioctl_numbers(self):
        # Values of HIDIOCSFEATURE(65) / HIDIOCGFEATURE(65) from <linux/hidraw.h>.
        self.assertEqual(kk.HIDIOCSFEATURE, 0xC0414806)
        self.assertEqual(kk.HIDIOCGFEATURE, 0xC0414807)


if __name__ == "__main__":
    unittest.main()
