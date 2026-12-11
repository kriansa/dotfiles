"""Unit tests for the tmux-snap tool (stdlib unittest, no third-party deps).

The tool is an extension-less PEP 723 uv script, so it is loaded as a module by
path. Its top level only defines things (guarded by __main__), so importing is safe.
Run: python3 -m unittest discover -s modules/tmux/tests -t modules/tmux/tests -v
"""

import ctypes
import importlib.machinery
import importlib.util
import json
import os
import shlex
import sys
import tempfile
import unittest
from pathlib import Path
from unittest import mock

# Don't write a .pyc into modules/tmux/bin/__pycache__ — dotup links everything under a
# module's bin/, and that cache dir is not a tool to put on PATH.
sys.dont_write_bytecode = True

_TOOL = Path(__file__).resolve().parents[1] / "bin" / "tmux-snap"
_loader = importlib.machinery.SourceFileLoader("tmux_snap", str(_TOOL))
# Python 3.15's type stubs dropped SourceFileLoader.load_module but spec_from_loader's expected
# loader type still requires it, so the type checker rejects a loader that works at runtime.
_spec = importlib.util.spec_from_loader(
    "tmux_snap",
    _loader,  # ty: ignore[invalid-argument-type]
)
assert _spec is not None
tmux_snap = importlib.util.module_from_spec(_spec)
# Register before executing: dataclasses resolves a field's forward-referenced type (Pane's
# nested Snapshot) through sys.modules, and a module loaded by path isn't there on its own.
sys.modules["tmux_snap"] = tmux_snap
_loader.exec_module(tmux_snap)

US = tmux_snap.Tmux.FIELD_SEPARATOR


# --------------------------------------------------------------------------- #
# Fakes
# --------------------------------------------------------------------------- #


class FakeTmux(tmux_snap.Tmux):
    """Records issued commands and returns canned output, without touching tmux."""

    def __init__(
        self,
        *,
        existing_sessions=(),
        windows_output="",
        panes_output=None,
        pane_indexes=None,
        window_indexes=(1, 2, 3, 4),
        session_name="sess",
        socket_args=None,
        from_tmux_env=False,
        session_names=None,
        clients=None,
        client_sizes=None,
    ):
        super().__init__(list(socket_args or []), from_tmux_env=from_tmux_env)
        self.existing = set(existing_sessions)
        self.session_names = session_names or {}
        self.clients = clients or {}
        self.client_sizes = client_sizes or {}
        self.session_ids: list[str] = []
        self.windows_output = windows_output
        self.panes_output = panes_output or {}
        self.pane_index_map = pane_indexes or {}
        self.window_indexes = list(window_indexes)
        self.session_name = session_name
        self.commands: list[list[str]] = []

    def _ok(self, args):
        self.commands.append(args)
        if args[0] == "has-session":
            return args[2].removeprefix("=") in self.existing
        return True

    def _run(self, args, *, capture=True):
        self.commands.append(args)
        sub = args[0]
        if sub == "display-message":
            # -t TARGET -p FORMAT; session_names maps a target to what it resolves to,
            # with "" standing for a target tmux can't resolve (an unreal popup pane).
            target = args[2]
            if self.session_names:
                return self.session_names.get(target, "") + "\n"
            return self.session_name + "\n"
        if sub == "list-clients":
            session = args[2].removeprefix("=")
            if "#{client_width}" in args[4]:
                return "\n".join(US.join(map(str, s)) for s in self.client_sizes.get(session, []))
            return "\n".join(self.clients.get(session, []))
        if sub == "list-windows":
            return self.windows_output
        if sub == "list-panes":
            target, fmt = args[2], args[4]
            if fmt == "#{pane_index}":
                return "\n".join(str(i) for i in self.pane_index_map.get(target, [1]))
            return self.panes_output.get(target, "")
        if sub == "new-session":
            self.session_ids.append(f"${len(self.session_ids)}")
            return US.join([self.session_ids[-1], str(self.window_indexes.pop(0))])
        if sub == "new-window":
            return str(self.window_indexes.pop(0))
        return ""

    def issued(self, subcommand):
        return [cmd for cmd in self.commands if cmd and cmd[0] == subcommand]

    def first_index(self, predicate):
        return next((i for i, cmd in enumerate(self.commands) if predicate(cmd)), -1)


class FakeClaudeRegistry:
    def __init__(self, result):
        self.result = result
        self.calls = []

    def lookup(self, foreground_pid, cwd):
        self.calls.append((foreground_pid, cwd))
        return self.result


class FakeCodexRegistry(FakeClaudeRegistry):
    pass


def win_row(index, name, active, layout, zoomed):
    return US.join([str(index), name, active, layout, zoomed])


def pane_row(index, active, sync, cwd, command, pid, nest_host=""):
    return US.join([str(index), active, sync, cwd, command, str(pid), nest_host])


def make_handlers(claude_result=None, codex_result=None):
    registry = FakeClaudeRegistry(claude_result or tmux_snap.ClaudeSession(None, None))
    codex_registry = FakeCodexRegistry(codex_result or tmux_snap.CodexSession(None))
    return tmux_snap.HandlerRegistry(
        [
            tmux_snap.ClaudeHandler(registry),
            tmux_snap.CodexHandler(codex_registry),
            tmux_snap.ArgvHandler("nvim", excluded_flags={"--embed"}),
            tmux_snap.ArgvHandler("vim"),
        ]
    )


def pane(index=1, *, active=True, cwd="/proj", restore=None, nest=None):
    return tmux_snap.Pane(
        index=index,
        is_active=active,
        cwd=cwd,
        shell_pid=index * 100,
        current_command="x",
        restore=restore,
        nest=nest,
    )


def session_snapshot(name, *, window_name="w", panes=None):
    """A one-window snapshot, handy as the nested session inside a nest pane."""
    return tmux_snap.Snapshot(
        1,
        "t",
        name,
        1,
        [tmux_snap.Window(1, window_name, True, "L", False, False, panes or [pane(1)])],
    )


# --------------------------------------------------------------------------- #
# Pure logic
# --------------------------------------------------------------------------- #


class TestProcessTree(unittest.TestCase):
    def test_shell_to_app(self):
        tree = tmux_snap.ProcessTree.from_ps_output("100 1 -fish\n101 100 claude --effort max\n")
        fg = tree.foreground(100)
        self.assertEqual(
            (fg.pid, fg.command, fg.argv), (101, "claude", ["claude", "--effort", "max"])
        )

    def test_bare_shell(self):
        tree = tmux_snap.ProcessTree.from_ps_output("100 1 -zsh\n")
        fg = tree.foreground(100)
        self.assertEqual((fg.pid, fg.command, fg.argv), (None, "zsh", []))

    def test_multi_child_takes_deepest_highest_pid(self):
        tree = tmux_snap.ProcessTree.from_ps_output(
            "10 1 -fish\n11 10 vim\n15 10 nvim\n20 15 fzf\n"
        )
        fg = tree.foreground(10)
        self.assertEqual((fg.pid, fg.command), (20, "fzf"))

    def test_lineage_includes_app_behind_helpers(self):
        tree = tmux_snap.ProcessTree.from_ps_output(
            "100 1 -fish\n101 100 node codex.js\n102 101 codex resume\n103 102 bash -c tool\n"
        )
        self.assertEqual(
            [(process.pid, process.command) for process in tree.lineage(100)],
            [(101, "node"), (102, "codex"), (103, "bash")],
        )

    def test_cycle_guard_terminates(self):
        tree = tmux_snap.ProcessTree({1: [2], 2: [1]}, {1: "a", 2: "b"})
        fg = tree.foreground(1)  # must not loop forever
        self.assertIsNotNone(fg.pid)

    def test_command_basename(self):
        self.assertEqual(tmux_snap.ProcessTree._command_basename("/usr/bin/nvim"), "nvim")
        self.assertEqual(tmux_snap.ProcessTree._command_basename("-zsh"), "zsh")
        self.assertEqual(tmux_snap.ProcessTree._command_basename("claude --effort max"), "claude")
        self.assertEqual(tmux_snap.ProcessTree._command_basename(""), "")

    def test_native_argv_preserves_exact_arguments(self):
        expected = ["/usr/bin/nvim", "a file", "; echo unsafe", ""]
        tree = tmux_snap.ProcessTree.from_ps_output(
            "100 1 -fish\n101 100 /usr/bin/nvim lossy output\n",
            argv_reader=lambda pid: expected,
        )
        self.assertEqual(tree.foreground(100).argv, expected)

    def test_native_argv_failure_falls_back_to_ps_parsing(self):
        def unavailable(pid):
            raise OSError("process exited")

        tree = tmux_snap.ProcessTree.from_ps_output(
            "100 1 -fish\n101 100 nvim 'a file'\n", argv_reader=unavailable
        )
        self.assertEqual(tree.foreground(100).argv, ["nvim", "a file"])


class TestProcessArgv(unittest.TestCase):
    def test_linux_reads_nul_separated_proc_cmdline(self):
        proc = Path(self.enterContext(tempfile.TemporaryDirectory()))
        cmdline = proc / "42" / "cmdline"
        cmdline.parent.mkdir()
        cmdline.write_bytes(b"/usr/bin/nvim\0a file\0;echo unsafe\0\0")
        self.assertEqual(
            tmux_snap.ProcessArgv.linux(42, proc),
            ["/usr/bin/nvim", "a file", ";echo unsafe", ""],
        )

    def test_darwin_parses_kern_procargs2_layout(self):
        argv = [b"/opt/homebrew/bin/nvim", b"a file", b"$HOME;echo"]
        argc = len(argv).to_bytes(ctypes.sizeof(ctypes.c_int), byteorder=sys.byteorder, signed=True)
        data = argc + b"/opt/homebrew/bin/nvim\0\0\0" + b"\0".join(argv) + b"\0ENV=x\0"
        self.assertEqual(
            tmux_snap.ProcessArgv._parse_darwin_argv(data),
            [part.decode() for part in argv],
        )


class TestPreservedClaudeFlags(unittest.TestCase):
    def test_keeps_effort_and_model(self):
        self.assertEqual(
            tmux_snap.ClaudeHandler.preserved_claude_flags(
                ["claude", "--effort", "max", "--model", "opus"]
            ),
            ["--effort", "max", "--model", "opus"],
        )

    def test_equals_form(self):
        self.assertEqual(
            tmux_snap.ClaudeHandler.preserved_claude_flags(["claude", "--effort=high"]),
            ["--effort=high"],
        )

    def test_drops_resume_and_dangerous(self):
        argv = [
            "claude",
            "--resume",
            "abc",
            "--allow-dangerously-skip-permissions",
            "--effort",
            "max",
        ]
        self.assertEqual(tmux_snap.ClaudeHandler.preserved_claude_flags(argv), ["--effort", "max"])

    def test_empty(self):
        self.assertEqual(tmux_snap.ClaudeHandler.preserved_claude_flags(["claude"]), [])


class TestClaudeRegistry(unittest.TestCase):
    def setUp(self):
        self.tmp = Path(self.enterContext(tempfile.TemporaryDirectory()))
        self.projects = Path(self.enterContext(tempfile.TemporaryDirectory()))
        self.registry = tmux_snap.ClaudeRegistry(self.tmp, self.projects)

    def _write(self, pid, **fields):
        (self.tmp / f"{pid}.json").write_text(json.dumps(fields))

    def _transcript(self, session_id, lines, project="-proj"):
        path = self.projects / project / f"{session_id}.jsonl"
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_text("".join(line + "\n" for line in lines))

    @staticmethod
    def _mode_record(mode):
        return json.dumps({"type": "permission-mode", "permissionMode": mode, "sessionId": "x"})

    def test_permission_mode_is_the_last_recorded(self):
        self._write(42, sessionId="SID", cwd="/proj")
        self._transcript(
            "SID",
            [
                self._mode_record("bypassPermissions"),
                json.dumps({"type": "user", "permissionMode": "bypassPermissions"}),
                self._mode_record("plan"),
                json.dumps({"type": "assistant"}),
            ],
        )
        self.assertEqual(self.registry.lookup(42, "/proj").permission_mode, "plan")

    def test_permission_mode_found_on_cwd_fallback(self):
        self._write(1, sessionId="SID", cwd="/proj")
        self._transcript("SID", [self._mode_record("acceptEdits")], project="-elsewhere")
        self.assertEqual(self.registry.lookup(999, "/proj").permission_mode, "acceptEdits")

    def test_permission_mode_skips_malformed_lines(self):
        self._write(42, sessionId="SID", cwd="/proj")
        self._transcript(
            "SID",
            [
                self._mode_record("plan"),
                '{"type":"permission-mode", broken',
                '["permission-mode"]',
                json.dumps({"type": "permission-mode", "permissionMode": None}),
            ],
        )
        self.assertEqual(self.registry.lookup(42, "/proj").permission_mode, "plan")

    def test_permission_mode_none_without_transcript(self):
        self._write(42, sessionId="SID", cwd="/proj")
        session = self.registry.lookup(42, "/proj")
        self.assertEqual((session.session_id, session.permission_mode), ("SID", None))

    def test_lookup_by_pid(self):
        self._write(42, sessionId="SID", name="work", cwd="/proj")
        session = self.registry.lookup(42, "/proj")
        self.assertEqual((session.session_id, session.name), ("SID", "work"))

    def test_cwd_fallback_picks_newest(self):
        self._write(1, sessionId="old", cwd="/proj")
        self._write(2, sessionId="new", cwd="/proj")
        os.utime(self.tmp / "1.json", (1000, 1000))
        os.utime(self.tmp / "2.json", (2000, 2000))
        self.assertEqual(self.registry.lookup(999, "/proj").session_id, "new")

    def test_missing_returns_none(self):
        session = self.registry.lookup(7, "/nowhere")
        self.assertEqual((session.session_id, session.name), (None, None))

    def test_malformed_is_skipped(self):
        (self.tmp / "9.json").write_text("{not json")
        self.assertIsNone(self.registry.lookup(9, "/proj").session_id)


class TestCodexRegistry(unittest.TestCase):
    def setUp(self):
        self.tmp = Path(self.enterContext(tempfile.TemporaryDirectory()))
        self.registry = tmux_snap.CodexRegistry(self.tmp)

    def _write(self, name, **payload):
        path = self.tmp / "2026" / "08" / "15" / f"{name}.jsonl"
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_text(json.dumps({"type": "session_meta", "payload": payload}) + "\n")
        return path

    def test_cwd_fallback_picks_newest(self):
        old = self._write("old", session_id="old", cwd="/proj")
        new = self._write("new", session_id="new", cwd="/proj")
        os.utime(old, (1000, 1000))
        os.utime(new, (2000, 2000))
        self.assertEqual(self.registry.lookup(None, "/proj").session_id, "new")

    def test_pid_rollout_takes_precedence(self):
        exact = self._write("exact", session_id="exact", cwd="/proj")
        self._write("newer", session_id="newer", cwd="/proj")
        with mock.patch.object(self.registry, "_rollout_open_by", return_value=exact):
            self.assertEqual(self.registry.lookup(42, "/proj").session_id, "exact")

    def test_missing_and_malformed_return_none(self):
        (self.tmp / "broken.jsonl").write_text("{not json")
        self.assertIsNone(self.registry.lookup(None, "/nowhere").session_id)


class TestHandlers(unittest.TestCase):
    def test_command_handler(self):
        self.assertEqual(tmux_snap.CommandHandler("nvim").build_command({}), "nvim")

    def test_argv_handlers_capture_and_build_commands(self):
        cases = [
            [],
            ["--flag"],
            ["first", "second"],
            ["a path with spaces"],
            ["; echo unsafe", "$(touch nope)", "a'b"],
        ]
        for command in ("nvim", "vim", "btop", "htop", "top"):
            handler = tmux_snap.ArgvHandler(command)
            for args in cases:
                with self.subTest(command=command, args=args):
                    context = tmux_snap.PaneContext(101, "/proj", command, [command, *args])
                    state = handler.capture(context)
                    self.assertEqual(state, {"args": args})
                    self.assertEqual(shlex.split(handler.build_command(state)), [command, *args])

    def test_argv_handler_old_state_restores_bare_command(self):
        self.assertEqual(tmux_snap.ArgvHandler("nvim").build_command({}), "nvim")

    def test_argv_handler_excludes_helper_flags(self):
        handler = tmux_snap.ArgvHandler("nvim", excluded_flags={"--embed"})
        self.assertTrue(handler.matches("nvim", ["nvim", "."]))
        self.assertFalse(handler.matches("nvim", ["nvim", "--embed", "."]))
        self.assertFalse(handler.matches("nvim", ["nvim", "--embed=true", "."]))

    def test_claude_build_command_session_id(self):
        handler = tmux_snap.ClaudeHandler(FakeClaudeRegistry(tmux_snap.ClaudeSession(None, None)))
        state = {"session_id": "X", "name": None, "flags": ["--effort", "max"]}
        self.assertEqual(handler.build_command(state), "claude --resume X --effort max")

    def test_claude_build_command_name_fallback_is_quoted(self):
        handler = tmux_snap.ClaudeHandler(FakeClaudeRegistry(tmux_snap.ClaudeSession(None, None)))
        self.assertEqual(
            handler.build_command({"session_id": None, "name": "my sess", "flags": []}),
            "claude --resume 'my sess'",
        )

    def test_claude_build_command_bare(self):
        handler = tmux_snap.ClaudeHandler(FakeClaudeRegistry(tmux_snap.ClaudeSession(None, None)))
        self.assertEqual(
            handler.build_command({"session_id": None, "name": None, "flags": []}), "claude"
        )

    def test_claude_build_command_restores_permission_mode(self):
        handler = tmux_snap.ClaudeHandler(FakeClaudeRegistry(tmux_snap.ClaudeSession(None, None)))
        for mode in ("plan", "acceptEdits", "default", "auto", "dontAsk", "bypassPermissions"):
            with self.subTest(mode=mode):
                state = {"session_id": "X", "permission_mode": mode, "flags": ["--effort", "max"]}
                self.assertEqual(
                    handler.build_command(state),
                    f"claude --resume X --permission-mode {mode} --effort max",
                )

    def test_claude_build_command_omits_unknown_permission_mode(self):
        handler = tmux_snap.ClaudeHandler(FakeClaudeRegistry(tmux_snap.ClaudeSession(None, None)))
        for mode in (None, "", "someFutureMode", "plan; rm -rf ~", ["plan"]):
            with self.subTest(mode=mode):
                state = {"session_id": "X", "permission_mode": mode, "flags": []}
                self.assertEqual(handler.build_command(state), "claude --resume X")
        # A snapshot saved before modes were recorded has no key at all.
        self.assertEqual(handler.build_command({"session_id": "X"}), "claude --resume X")

    def test_claude_capture_uses_registry(self):
        registry = FakeClaudeRegistry(tmux_snap.ClaudeSession("S", None, "plan"))
        handler = tmux_snap.ClaudeHandler(registry)
        context = tmux_snap.PaneContext(101, "/proj", "claude", ["claude", "--effort", "max"])
        self.assertEqual(
            handler.capture(context),
            {
                "session_id": "S",
                "name": None,
                "permission_mode": "plan",
                "flags": ["--effort", "max"],
            },
        )
        self.assertEqual(registry.calls, [(101, "/proj")])

    def test_restore_keeps_command_out_of_shell_history(self):
        tmux = FakeTmux()
        tmux_snap.ArgvHandler("nvim").restore(tmux, "$0:1.1", {"args": ["notes.md"]})
        self.assertEqual(
            tmux.issued("send-keys"),
            [["send-keys", "-t", "$0:1.1", "--", " nvim notes.md", "Enter"]],
        )

    def test_codex_capture_and_build_command(self):
        registry = FakeCodexRegistry(tmux_snap.CodexSession("S"))
        handler = tmux_snap.CodexHandler(registry)
        context = tmux_snap.PaneContext(
            101, "/proj", "codex", ["codex", "--model", "gpt-5", "--search"]
        )
        state = handler.capture(context)
        self.assertEqual(state, {"session_id": "S", "flags": ["--model", "gpt-5", "--search"]})
        self.assertEqual(handler.build_command(state), "codex resume S --model gpt-5 --search")
        self.assertEqual(registry.calls, [(101, "/proj")])

    def test_codex_build_command_bare(self):
        handler = tmux_snap.CodexHandler(FakeCodexRegistry(tmux_snap.CodexSession(None)))
        self.assertEqual(handler.build_command({"session_id": None, "flags": []}), "codex")

    def test_codex_drops_dangerous_flags(self):
        argv = [
            "codex",
            "--dangerously-bypass-approvals-and-sandbox",
            "--model=gpt-5",
            "--local-provider",
            "ollama",
            "--no-alt-screen",
        ]
        self.assertEqual(
            tmux_snap.CodexHandler.preserved_codex_flags(argv),
            ["--model=gpt-5", "--local-provider", "ollama", "--no-alt-screen"],
        )

    def test_registry_match_and_by_id(self):
        handlers = make_handlers()
        self.assertIsInstance(handlers.match("claude", []), tmux_snap.ClaudeHandler)
        self.assertIsInstance(handlers.match("codex", []), tmux_snap.CodexHandler)
        self.assertIsInstance(handlers.match("nvim", []), tmux_snap.ArgvHandler)
        self.assertIsNone(handlers.match("zsh", []))
        self.assertIsNotNone(handlers.by_id("vim"))
        self.assertIsNone(handlers.by_id("ghost"))

    def test_registry_coerces_string_to_command_handler(self):
        handler = tmux_snap.HandlerRegistry(["nvim"]).by_id("nvim")
        self.assertIsInstance(handler, tmux_snap.CommandHandler)
        self.assertEqual(handler.build_command({}), "nvim")

    def test_default_registry_uses_explicit_argv_handlers(self):
        handlers = tmux_snap.HandlerRegistry(tmux_snap.restore_handlers())
        for command in ("nvim", "vim", "btop", "htop", "top"):
            with self.subTest(command=command):
                self.assertIsInstance(handlers.by_id(command), tmux_snap.ArgvHandler)


class TestSnapshotModel(unittest.TestCase):
    def test_round_trip(self):
        snap = tmux_snap.Snapshot(
            schema_version=1,
            saved_at="2026-01-01T00:00:00+00:00",
            session_name="sess",
            active_window_index=2,
            windows=[
                tmux_snap.Window(
                    index=2,
                    name="work",
                    is_active=True,
                    layout="L",
                    is_zoomed=True,
                    is_synchronized=True,
                    panes=[
                        pane(
                            1,
                            restore=tmux_snap.RestoreAction(
                                "claude", {"session_id": "X", "flags": []}
                            ),
                        ),
                        pane(2, active=False, cwd="/tmp", restore=None),
                    ],
                )
            ],
        )
        self.assertEqual(tmux_snap.Snapshot.from_dict(json.loads(json.dumps(snap.to_dict()))), snap)

    def test_bad_schema_version_raises(self):
        with self.assertRaises(tmux_snap.TmuxSnapError):
            tmux_snap.Snapshot.from_dict({"schema_version": 99, "windows": []})


class TestSnapshotStore(unittest.TestCase):
    def setUp(self):
        self.tmp = Path(self.enterContext(tempfile.TemporaryDirectory()))
        self.store = tmux_snap.SnapshotStore(self.tmp)

    def _snapshot(self, name="sess"):
        return tmux_snap.Snapshot(
            1, "t", name, 1, [tmux_snap.Window(1, "w", True, "L", False, False, [pane()])]
        )

    def test_save_load_round_trip(self):
        self.store.save(self._snapshot(), "demo")
        self.assertEqual(self.store.load("demo"), self._snapshot())

    def test_invalid_names_rejected(self):
        for bad in ("a/b", "..", ""):
            with self.assertRaises(tmux_snap.TmuxSnapError):
                self.store.path(bad)

    def test_entries_sorted_newest_first(self):
        self.store.save(self._snapshot(), "old")
        self.store.save(self._snapshot(), "new")
        os.utime(self.tmp / "old.json", (1000, 1000))
        os.utime(self.tmp / "new.json", (2000, 2000))
        self.assertEqual([entry.name for entry in self.store.entries()], ["new", "old"])

    def test_entries_marks_unreadable(self):
        (self.tmp / "broken.json").write_text("{garbage")
        (info,) = self.store.entries()
        self.assertFalse(info.readable)
        self.assertIn("unreadable", info.describe())

    def test_destroy_and_missing(self):
        self.store.save(self._snapshot(), "demo")
        self.store.destroy("demo")
        with self.assertRaises(tmux_snap.TmuxSnapError):
            self.store.destroy("demo")

    def test_entries_missing_dir(self):
        self.assertEqual(tmux_snap.SnapshotStore(self.tmp / "nope").entries(), [])


class TestResolveSocket(unittest.TestCase):
    def test_socket_name(self):
        tmux = tmux_snap.Tmux.from_args(socket_name="snap", socket_path=None)
        self.assertEqual((tmux.socket_args, tmux.from_tmux_env), (["-L", "snap"], False))

    def test_socket_path(self):
        tmux = tmux_snap.Tmux.from_args(socket_name=None, socket_path="/p")
        self.assertEqual(tmux.socket_args, ["-S", "/p"])

    def test_tmux_env(self):
        with mock.patch.dict(os.environ, {"TMUX": "/tmp/sock,9,0"}, clear=True):
            tmux = tmux_snap.Tmux.from_args(socket_name=None, socket_path=None)
        self.assertEqual((tmux.socket_args, tmux.from_tmux_env), (["-S", "/tmp/sock"], True))

    def test_default(self):
        with mock.patch.dict(os.environ, {}, clear=True):
            tmux = tmux_snap.Tmux.from_args(socket_name=None, socket_path=None)
        self.assertEqual((tmux.socket_args, tmux.from_tmux_env), ([], False))


# --------------------------------------------------------------------------- #
# Capture / restore orchestration (against FakeTmux)
# --------------------------------------------------------------------------- #


class TestCapture(unittest.TestCase):
    def _snapshotter(self, tmux):
        ps = "2000 1 -fish\n2001 2000 nvim\n1000 1 -fish\n1001 1000 claude --effort max\n3000 1 -zsh\n"
        handlers = make_handlers(claude_result=tmux_snap.ClaudeSession("SID-123", None))
        return tmux_snap.Snapshotter(
            tmux, handlers, lambda: tmux_snap.ProcessTree.from_ps_output(ps)
        )

    def test_capture_models_session(self):
        tmux = FakeTmux(
            existing_sessions={"sess"},
            windows_output="\n".join(
                [win_row(1, "editor", "0", "L1", "0"), win_row(2, "work", "1", "L2", "0")]
            ),
            panes_output={
                "sess:1": pane_row(1, "1", "0", "/proj", "nvim", 2000),
                "sess:2": "\n".join(
                    [
                        pane_row(1, "1", "1", "/proj", "claude", 1000),
                        pane_row(2, "0", "1", "/tmp", "zsh", 3000),
                    ]
                ),
            },
        )
        snapshot = self._snapshotter(tmux).capture("sess")

        self.assertEqual(snapshot.active_window_index, 2)
        editor, work = snapshot.windows
        self.assertEqual(editor.panes[0].restore.handler_id, "nvim")
        self.assertEqual(editor.panes[0].restore.state, {"args": []})
        self.assertTrue(work.is_synchronized)
        claude_pane, plain_pane = work.panes
        self.assertEqual(claude_pane.restore.handler_id, "claude")
        self.assertEqual(claude_pane.restore.state["session_id"], "SID-123")
        self.assertEqual(claude_pane.restore.state["flags"], ["--effort", "max"])
        self.assertIsNone(plain_pane.restore)

    def test_capture_unknown_session_raises(self):
        with self.assertRaises(tmux_snap.TmuxSnapError):
            self._snapshotter(FakeTmux(existing_sessions=set())).capture("ghost")

    def test_capture_recognizes_codex_behind_helpers(self):
        tmux = FakeTmux(
            existing_sessions={"sess"},
            windows_output=win_row(1, "agent", "1", "L", "0"),
            panes_output={"sess:1": pane_row(1, "1", "0", "/proj", "node", 100)},
        )
        processes = tmux_snap.ProcessTree.from_ps_output(
            "100 1 -fish\n101 100 node codex.js resume\n102 101 codex resume\n103 102 bash -c tool\n"
        )
        handlers = make_handlers(codex_result=tmux_snap.CodexSession("CODEX-SID"))
        snapshot = tmux_snap.Snapshotter(tmux, handlers, lambda: processes).capture("sess")

        restore = snapshot.windows[0].panes[0].restore
        self.assertEqual(restore.handler_id, "codex")
        self.assertEqual(restore.state["session_id"], "CODEX-SID")

    def test_capture_skips_nvim_embed_helper(self):
        tmux = FakeTmux(
            existing_sessions={"sess"},
            windows_output=win_row(1, "editor", "1", "L", "0"),
            panes_output={"sess:1": pane_row(1, "1", "0", "/proj", "nvim", 100)},
        )
        processes = tmux_snap.ProcessTree.from_ps_output(
            "100 1 -fish\n101 100 nvim .\n102 101 nvim --embed .\n"
        )
        snapshot = tmux_snap.Snapshotter(tmux, make_handlers(), lambda: processes).capture("sess")

        restore = snapshot.windows[0].panes[0].restore
        self.assertEqual(restore.handler_id, "nvim")
        self.assertEqual(restore.state, {"args": ["."]})


class TestRestore(unittest.TestCase):
    def _snapshot(self, *, sync=True, panes2_restore=None):
        if panes2_restore is None:
            panes2_restore = tmux_snap.RestoreAction(
                "claude", {"session_id": "X", "name": None, "flags": []}
            )
        return tmux_snap.Snapshot(
            1,
            "t",
            "src",
            2,
            [
                tmux_snap.Window(
                    1,
                    "editor",
                    False,
                    "L1",
                    False,
                    False,
                    [pane(1, restore=tmux_snap.RestoreAction("nvim", {}))],
                ),
                tmux_snap.Window(
                    2,
                    "work",
                    True,
                    "L2",
                    False,
                    sync,
                    [
                        pane(1, restore=panes2_restore),
                        pane(2, active=False, cwd="/tmp", restore=None),
                    ],
                ),
            ],
        )

    def _fake(self, **kw):
        return FakeTmux(window_indexes=[1, 2], pane_indexes={"$0:1": [1], "$0:2": [1, 2]}, **kw)

    def test_build_issues_expected_sequence(self):
        tmux = self._fake()
        handlers = make_handlers()
        tmux_snap.Snapshotter(tmux, handlers, lambda: None).build(
            self._snapshot(), name="T", replace=False
        )

        self.assertEqual(len(tmux.issued("new-session")), 1)
        self.assertEqual(len(tmux.issued("new-window")), 1)
        self.assertEqual(len(tmux.issued("split-window")), 1)  # window 2's second pane
        # claude relaunch sent to pane 1 of window 2; plain pane gets nothing
        sends = tmux.issued("send-keys")
        self.assertTrue(
            any(cmd[2] == "$0:2.1" and cmd[4].startswith(" claude --resume X") for cmd in sends)
        )
        self.assertFalse(any(cmd[2] == "$0:2.2" for cmd in sends))
        # active window selected, addressed by session id rather than by name
        self.assertTrue(any(cmd == ["select-window", "-t", "$0:2"] for cmd in tmux.commands))

    def test_windows_are_added_to_the_session_we_built(self):
        # A bare "-t 0" is a window index, not a session, so a session named "0" (what tmux
        # calls a first session) used to have its later windows land wherever the current
        # session happened to be.
        tmux = self._fake()
        tmux_snap.Snapshotter(tmux, make_handlers(), lambda: None).build(
            self._snapshot(), name="0", replace=False
        )
        self.assertEqual(tmux.issued("new-window")[0][:3], ["new-window", "-t", "$0:"])

    def test_session_starts_in_home_and_first_window_returns_to_its_directory(self):
        # The directory a session is created in is where every window opened in it later
        # starts, so it has to be home, not wherever the first saved window was.
        tmux = FakeTmux(window_indexes=[1], pane_indexes={"$0:1": [1, 2]})
        snapshot = session_snapshot(
            "s", panes=[pane(1, cwd="/tmp"), pane(2, active=False, cwd="/tmp")]
        )
        tmux_snap.Snapshotter(tmux, make_handlers(), lambda: None).build(
            snapshot, name="T", replace=False
        )

        created = tmux.issued("new-session")[0]
        self.assertEqual(created[created.index("-c") + 1], str(Path.home()))
        restart = ["respawn-pane", "-k", "-t", "$0:1", "-c", "/tmp"]
        self.assertIn(restart, tmux.commands)
        # moved before the window gets its other panes, so nothing running is killed
        split_index = tmux.first_index(lambda c: c[0] == "split-window")
        self.assertLess(tmux.commands.index(restart), split_index)

    def test_first_window_saved_in_home_is_not_restarted(self):
        tmux = FakeTmux(window_indexes=[1])
        snapshot = session_snapshot("s", panes=[pane(1, cwd=str(Path.home()))])
        tmux_snap.Snapshotter(tmux, make_handlers(), lambda: None).build(
            snapshot, name="T", replace=False
        )

        self.assertFalse(any(c[0] == "respawn-pane" for c in tmux.commands))

    def test_synchronize_enabled_after_send_keys(self):
        tmux = self._fake()
        tmux_snap.Snapshotter(tmux, make_handlers(), lambda: None).build(
            self._snapshot(sync=True), name="T", replace=False
        )
        send_index = tmux.first_index(lambda c: c[0] == "send-keys" and c[2] == "$0:2.1")
        sync_index = tmux.first_index(
            lambda c: c[0] == "set-window-option" and "synchronize-panes" in c
        )
        self.assertGreater(sync_index, send_index)

    def test_collision_requires_replace(self):
        tmux = self._fake(existing_sessions={"T"})
        snapshotter = tmux_snap.Snapshotter(tmux, make_handlers(), lambda: None)
        with self.assertRaises(tmux_snap.TmuxSnapError):
            snapshotter.build(self._snapshot(), name="T", replace=False)

    def test_replace_kills_first(self):
        tmux = self._fake(existing_sessions={"T"})
        tmux_snap.Snapshotter(tmux, make_handlers(), lambda: None).build(
            self._snapshot(), name="T", replace=True
        )
        self.assertEqual(len(tmux.issued("kill-session")), 1)

    def test_unknown_handler_warns_and_skips(self):
        snapshot = self._snapshot(panes2_restore=tmux_snap.RestoreAction("ghost", {}))
        tmux = self._fake()
        snapshotter = tmux_snap.Snapshotter(tmux, make_handlers(), lambda: None)
        with self.assertLogs("tmux-snap", level="WARNING") as captured:
            snapshotter.build(snapshot, name="T", replace=False)
        self.assertTrue(any("unknown handler" in line for line in captured.output))
        self.assertFalse(any(c[0] == "send-keys" and c[2] == "$0:2.1" for c in tmux.commands))

    def test_replace_attached_swaps_via_temp(self):
        tmux = FakeTmux(window_indexes=[1], clients={"work": ["/dev/ttys1"]})
        snapshotter = tmux_snap.Snapshotter(tmux, make_handlers(), lambda: None)
        snapshot = tmux_snap.Snapshot(
            1,
            "t",
            "work",
            1,
            [tmux_snap.Window(1, "w", True, "L", False, False, [pane(1, restore=None)])],
        )
        tmux_snap.Cli._replace_attached(tmux, snapshotter, snapshot, "work")

        created = tmux.issued("new-session")[0]
        temp = created[created.index("-s") + 1]
        self.assertTrue(temp.startswith("work-restore-"))  # built under a temp name
        # every client of the old session is moved off it, by tty
        self.assertIn(["switch-client", "-c", "/dev/ttys1", "-t", f"={temp}"], tmux.commands)
        self.assertFalse(any(c[0] == "kill-session" for c in tmux.commands))  # not killed directly
        job = tmux.issued("run-shell")[0][-1]  # detached server job does the swap
        self.assertIn("kill-session", job)
        self.assertIn("rename-session", job)
        # the rename is not chained behind the kill: if the old session is already gone, a
        # chained rename would leave the caller sitting on "work-restore-<pid>" for good
        self.assertNotIn("&&", job)

    def test_cmd_restore_self_replace_when_attached(self):
        store = tmux_snap.SnapshotStore(Path(self.enterContext(tempfile.TemporaryDirectory())))
        store.save(
            tmux_snap.Snapshot(
                1,
                "t",
                "work",
                1,
                [tmux_snap.Window(1, "w", True, "L", False, False, [pane(1, restore=None)])],
            ),
            "work",
        )
        tmux = FakeTmux(session_name="work")
        args = tmux_snap.Cli.build_parser().parse_args(["restore", "--replace"])
        with mock.patch.dict(os.environ, {"TMUX": "/s,1,0"}, clear=True):
            tmux_snap.Cli.cmd_restore(args, tmux, store)
        self.assertTrue(tmux.issued("run-shell"))  # took the self-replace path
        self.assertFalse(any(c[0] == "kill-session" for c in tmux.commands))


class TestAttach(unittest.TestCase):
    def test_inside_same_server_switches(self):
        tmux = FakeTmux(from_tmux_env=True)
        with mock.patch.dict(os.environ, {"TMUX": "/s,1,0"}, clear=True):
            tmux_snap.Cli._attach(tmux, "T", no_attach=False)
        self.assertEqual(len(tmux.issued("switch-client")), 1)
        self.assertEqual(len(tmux.issued("attach-session")), 0)

    def test_outside_attaches(self):
        tmux = FakeTmux()
        with mock.patch.dict(os.environ, {}, clear=True):
            tmux_snap.Cli._attach(tmux, "T", no_attach=False)
        self.assertEqual(len(tmux.issued("attach-session")), 1)

    def test_no_attach_inside_hints_switch(self):
        tmux = FakeTmux(from_tmux_env=True)
        with (
            mock.patch.dict(os.environ, {"TMUX": "/s,1,0"}, clear=True),
            self.assertLogs("tmux-snap", level="INFO") as captured,
        ):
            tmux_snap.Cli._attach(tmux, "T", no_attach=True)
        self.assertEqual(len(tmux.issued("switch-client")), 0)
        self.assertTrue(any("switch-client -t T" in line for line in captured.output))

    def test_different_server_hint_includes_socket(self):
        tmux = FakeTmux(socket_args=["-L", "snap"])  # explicit socket => different server
        with (
            mock.patch.dict(os.environ, {"TMUX": "/s,1,0"}, clear=True),
            self.assertLogs("tmux-snap", level="INFO") as captured,
        ):
            tmux_snap.Cli._attach(tmux, "T", no_attach=False)
        self.assertEqual(len(tmux.issued("attach-session")), 0)
        self.assertEqual(len(tmux.issued("switch-client")), 0)
        self.assertTrue(any("tmux -L snap attach -t T" in line for line in captured.output))


class TestCli(unittest.TestCase):
    def test_parser_save_dispatch(self):
        args = tmux_snap.Cli.build_parser().parse_args(
            ["-L", "snap", "save", "demo", "--session", "src"]
        )
        self.assertEqual((args.socket_name, args.name, args.session), ("snap", "demo", "src"))
        self.assertIs(args.run, tmux_snap.Cli.cmd_save)

    def test_parser_restore_flags(self):
        args = tmux_snap.Cli.build_parser().parse_args(
            ["restore", "demo", "--no-attach", "--replace"]
        )
        self.assertTrue(args.no_attach)
        self.assertTrue(args.replace)
        self.assertIs(args.run, tmux_snap.Cli.cmd_restore)

    def test_parser_restore_name_optional(self):
        self.assertIsNone(tmux_snap.Cli.build_parser().parse_args(["restore"]).name)

    def test_current_session_name_inside(self):
        args = tmux_snap.Cli.build_parser().parse_args(["save"])
        with mock.patch.dict(os.environ, {"TMUX": "/s,1,0"}, clear=True):
            self.assertEqual(
                tmux_snap.Cli._current_session_name(args, FakeTmux(session_name="work")), "work"
            )

    def test_current_session_name_detached_is_none(self):
        args = tmux_snap.Cli.build_parser().parse_args(["save"])
        with mock.patch.dict(os.environ, {}, clear=True):
            self.assertIsNone(tmux_snap.Cli._current_session_name(args, FakeTmux()))

    def test_current_session_name_explicit_socket_is_none(self):
        args = tmux_snap.Cli.build_parser().parse_args(["-L", "snap", "save"])
        with mock.patch.dict(os.environ, {"TMUX": "/s,1,0"}, clear=True):
            tmux = FakeTmux(socket_args=["-L", "snap"])
            self.assertIsNone(tmux_snap.Cli._current_session_name(args, tmux))


# --------------------------------------------------------------------------- #
# Nesting (tmux-nest sessions living on the same server)
# --------------------------------------------------------------------------- #


class TestEnclosingSession(unittest.TestCase):
    """Which session tmux-snap decides it is running in — the answer that used to be a
    guess by tmux, and became wrong once nests moved onto the same server."""

    def test_tmux_env_wins_over_an_inherited_pane(self):
        # A popup inherits whatever $TMUX_PANE the server was started with, which can point
        # into an entirely different session; $TMUX names the session the popup belongs to.
        tmux = FakeTmux(session_names={"$0": "outer", "%3": "some-nest"})
        with mock.patch.dict(os.environ, {"TMUX": "/s,1,0", "TMUX_PANE": "%3"}, clear=True):
            self.assertEqual(tmux.enclosing_session_name(), "outer")

    def test_pane_answers_when_tmux_env_does_not_resolve(self):
        tmux = FakeTmux(session_names={"%3": "outer"})
        with mock.patch.dict(os.environ, {"TMUX": "/s,1,9", "TMUX_PANE": "%3"}, clear=True):
            self.assertEqual(tmux.enclosing_session_name(), "outer")

    def test_unresolvable_is_none_rather_than_a_guess(self):
        tmux = FakeTmux(session_names={"$7": "other"})
        with mock.patch.dict(os.environ, {"TMUX": "/s,1,0", "TMUX_PANE": "%99"}, clear=True):
            self.assertIsNone(tmux.enclosing_session_name())

    def test_outside_tmux_is_none(self):
        with mock.patch.dict(os.environ, {}, clear=True):
            self.assertIsNone(FakeTmux(session_names={"$0": "outer"}).enclosing_session_name())

    def test_save_from_a_popup_names_the_host_not_the_nest(self):
        args = tmux_snap.Cli.build_parser().parse_args(["save"])
        tmux = FakeTmux(session_names={"$0": "0"})  # the nest would have answered "nest"
        with mock.patch.dict(os.environ, {"TMUX": "/s,1,0", "TMUX_PANE": "%99"}, clear=True):
            self.assertEqual(tmux_snap.Cli._current_session_name(args, tmux), "0")


class TestSwitchClient(unittest.TestCase):
    def test_moves_every_client_of_the_old_session_by_tty(self):
        tmux = FakeTmux(clients={"old": ["/dev/ttys1", "/dev/ttys2"]})
        tmux.switch_client("new", from_session="old")
        self.assertEqual(
            tmux.issued("switch-client"),
            [
                ["switch-client", "-c", "/dev/ttys1", "-t", "=new"],
                ["switch-client", "-c", "/dev/ttys2", "-t", "=new"],
            ],
        )

    def test_without_a_source_session_lets_tmux_pick_the_client(self):
        tmux = FakeTmux()
        tmux.switch_client("new")
        self.assertEqual(tmux.issued("switch-client"), [["switch-client", "-t", "=new"]])


class TestViewingSize(unittest.TestCase):
    def test_smallest_client_wins_per_dimension(self):
        # tmux sizes a session to its smallest client, so that is the size to build at
        tmux = FakeTmux(client_sizes={"work": [(200, 30), (100, 60)]})
        self.assertEqual(tmux.viewing_size("work"), (100, 30))

    def test_nothing_watching_is_none(self):
        self.assertIsNone(FakeTmux().viewing_size("work"))


class TestCaptureNest(unittest.TestCase):
    def _nested_tmux(self, *, nest_command="tmux", nest_host="nest", sessions=("outer", "nest")):
        return FakeTmux(
            existing_sessions=set(sessions),
            windows_output=win_row(1, "nest", "1", "L", "0"),
            panes_output={
                # the outer session's only window hosts the nest ...
                "outer:1": pane_row(1, "1", "0", "/proj", nest_command, 500, nest_host),
                # ... and the nest itself holds the real work
                "nest:1": pane_row(1, "1", "0", "/work", "nvim", 100),
            },
        )

    def _capture(self, tmux, ps="100 1 -fish\n101 100 nvim .\n"):
        processes = tmux_snap.ProcessTree.from_ps_output(ps)
        return tmux_snap.Snapshotter(tmux, make_handlers(), lambda: processes).capture("outer")

    def test_nest_session_is_captured_whole(self):
        snapshot = self._capture(self._nested_tmux())
        host_pane = snapshot.windows[0].panes[0]

        self.assertEqual(host_pane.nest.session_name, "nest")
        self.assertEqual(host_pane.nest.windows[0].panes[0].restore.handler_id, "nvim")
        # the pane IS the client; there is no separate program to relaunch in it
        self.assertIsNone(host_pane.restore)

    def test_remote_nest_is_left_as_a_shell(self):
        # tmux-nest --ssh marks its pane the same way, but the session is on another machine
        snapshot = self._capture(self._nested_tmux(nest_command="ssh"))
        host_pane = snapshot.windows[0].panes[0]
        self.assertIsNone(host_pane.nest)
        self.assertIsNone(host_pane.restore)

    def test_nest_whose_session_is_gone_is_left_as_a_shell(self):
        snapshot = self._capture(self._nested_tmux(sessions=("outer",)))
        self.assertIsNone(snapshot.windows[0].panes[0].nest)

    def test_a_nest_pointing_back_at_its_host_does_not_recurse(self):
        tmux = self._nested_tmux(nest_host="outer")
        with self.assertLogs("tmux-snap", level="WARNING") as captured:
            snapshot = self._capture(tmux)
        self.assertIsNone(snapshot.windows[0].panes[0].nest)
        self.assertTrue(any("hosted by a session it contains" in l for l in captured.output))

    def test_nest_round_trips_through_json(self):
        snapshot = self._capture(self._nested_tmux())
        restored = tmux_snap.Snapshot.from_dict(json.loads(json.dumps(snapshot.to_dict())))
        nest = restored.windows[0].panes[0].nest
        self.assertEqual(nest.session_name, "nest")
        self.assertEqual(nest.windows[0].panes[0].restore.handler_id, "nvim")
        # a nested session carries no file envelope of its own
        self.assertNotIn("schema_version", snapshot.to_dict()["windows"][0]["panes"][0]["nest"])


class TestRestoreNest(unittest.TestCase):
    def _snapshot(self):
        nest = session_snapshot("nest", window_name="work")
        return session_snapshot("outer", window_name="nest", panes=[pane(1, nest=nest)])

    def _fake(self, **kw):
        return FakeTmux(window_indexes=[1, 1], pane_indexes={"$0:1": [1], "$1:1": [1]}, **kw)

    def _build(self, tmux, *, replace=False, size=None):
        tmux_snap.Snapshotter(tmux, make_handlers(), lambda: None).build(
            self._snapshot(), name="outer", replace=replace, size=size
        )

    def test_nest_session_is_rebuilt_and_the_pane_becomes_its_host(self):
        tmux = self._fake()
        self._build(tmux)

        created = [cmd[cmd.index("-s") + 1] for cmd in tmux.issued("new-session")]
        # the host session first, then the nest, built as we reach the pane that shows it
        self.assertEqual(created, ["outer", "nest"])
        respawn = tmux.issued("respawn-pane")[0]
        self.assertEqual(respawn[:4], ["respawn-pane", "-k", "-t", "$0:1.1"])
        # the attach is the pane's own process, on this server, with $TMUX cleared
        self.assertEqual(respawn[4], "exec env -u TMUX -u TMUX_PANE tmux new-session -A -s nest")
        self.assertIn(["set-option", "-p", "-t", "$0:1.1", "@nest-host", "nest"], tmux.commands)
        # nothing is typed into a nest pane; it has no shell to type into
        self.assertFalse(any(cmd[2] == "$0:1.1" for cmd in tmux.issued("send-keys")))

    def test_attach_command_names_the_socket_when_one_is_explicit(self):
        tmux = self._fake(socket_args=["-L", "snap"])
        self._build(tmux)
        self.assertEqual(
            tmux.issued("respawn-pane")[0][4],
            "exec env -u TMUX -u TMUX_PANE tmux -L snap new-session -A -s nest",
        )

    def test_a_running_nest_is_reattached_not_rebuilt(self):
        tmux = self._fake(existing_sessions={"nest"})
        with self.assertLogs("tmux-snap", level="INFO") as captured:
            self._build(tmux)
        self.assertEqual(
            [cmd[cmd.index("-s") + 1] for cmd in tmux.issued("new-session")], ["outer"]
        )
        self.assertFalse(tmux.issued("kill-session"))
        self.assertTrue(any("still running" in line for line in captured.output))
        self.assertTrue(tmux.issued("respawn-pane"))  # still reattached to

    def test_replace_never_kills_a_running_nest(self):
        # Killing a nest closes the window showing it. A session made only of nest windows
        # loses every window that way and is destroyed, taking the attached client with it.
        tmux = self._fake(existing_sessions={"nest", "outer"})
        self._build(tmux, replace=True)
        killed = [cmd[2].removeprefix("=") for cmd in tmux.issued("kill-session")]
        self.assertEqual(killed, ["outer"])

    def test_session_is_built_at_the_size_it_will_be_viewed_at(self):
        tmux = self._fake()
        self._build(tmux, size=(203, 51))
        for created in tmux.issued("new-session"):  # the nest is built at that size too
            self.assertEqual(created[created.index("-x") + 1 :], ["203", "-y", "51"])

    def test_a_nest_naming_its_own_host_leaves_a_shell(self):
        nest = session_snapshot("outer")
        snapshot = session_snapshot("outer", panes=[pane(1, nest=nest)])
        tmux = self._fake()
        with self.assertLogs("tmux-snap", level="WARNING") as captured:
            tmux_snap.Snapshotter(tmux, make_handlers(), lambda: None).build(
                snapshot, name="outer", replace=False
            )
        self.assertFalse(tmux.issued("respawn-pane"))
        self.assertTrue(any("would contain the session hosting it" in l for l in captured.output))


if __name__ == "__main__":
    unittest.main()
