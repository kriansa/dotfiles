---
name: rate-limit-usage
description: Check the user's Claude Code rate-limit usage — 5-hour window, 7-day window, or when they reset. Use when asked "how much of my 5h/7-day window is used", "rate limit usage", "how close am I to my limit", "when does my quota/window reset", or similar questions about Claude Code usage quota (not context-window or repo token counts).
---

# rate-limit-usage

The statusline command (`~/.claude/statusline-command`, real path in this dotfiles repo at
`modules/ai/include/.claude/statusline-command`) writes a snapshot to
`~/.claude/statusline-usage.json` every time it renders — which Claude Code does on essentially
every turn of an active session. There is no tool call that exposes rate-limit usage
mid-conversation, so this file is the only source.

Run the script next to this file — it reads the snapshot, checks it against the current
session, and prints human-readable numbers:

```bash
~/.claude/skills/rate-limit-usage/rate-limit-usage
```

Example output (the countdown suffix only appears when a reset is under 5h away):

```
5-hour window: 71% used, resets Mon Aug 24 04:30:00 -03 2026 (in 2:07h)
7-day window:  73% used, resets Mon Aug 24 14:00:00 -03 2026
(last updated: 2026-08-24T05:20:00Z)
```

## Caveats — read stderr before reporting a number

- **Single file, last writer wins.** If the user has more than one Claude Code session open, the
  snapshot holds whichever session's statusline rendered most recently — not necessarily the one
  you're running in. The script resolves the current session's ID (walking up the process tree to
  `~/.claude/sessions/<pid>.json`) and prints a `warning:` line on stderr if it doesn't match the
  snapshot's `session_id`. If that warning fires, say so explicitly rather than silently reporting
  the wrong session's data.
- **Freshness.** `updated_at` in the output lags behind real usage by up to one statusline render
  (i.e. one turn). It is not push-updated.
