# ai

## Skills

Third-party skills are installed with the [`skills`](https://github.com/vercel-labs/skills) CLI
as **project skills of `include/`**, never with `-g`. That keeps the CLI away from the global
skill folders in `$HOME`, which are managed by `dotup` instead.

The CLI puts each skill in `include/.agents/skills/<name>`, symlinks it from
`include/.claude/skills/<name>`, and records its source and commit in `include/skills-lock.json`.
`dotup` then links them into `~/.agents/skills` and `~/.claude/skills`.

Skills written by hand go straight into `include/.claude/skills/<name>/` and have no lock entry.

### Install a skill

Always run from `include/`; any other directory becomes the "project".

```sh
cd "$DOTFILES_PATH/modules/ai/include"
npx skills@latest add <owner>/<repo> --skill <name>
dotup
```

Pick Claude Code when asked which agents to install for. Commit the new skill directories and
`skills-lock.json`.

### Update skills

```sh
update-ai-skills
```

This runs `npx skills@latest upgrade -p -y` from `include/`. Review the diff and commit.
