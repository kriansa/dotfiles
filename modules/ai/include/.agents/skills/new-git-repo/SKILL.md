---
name: new-git-repo
description: Create a new personal git repo on Forgejo, mirrored to GitHub.
---

# New personal git repo

Personal repos live on Forgejo at `git.svc.lan.cx` (user `dpereira`), as each clone's `origin`.
Forgejo copies every repo to GitHub (user `kriansa`) itself, through a push mirror that runs after
each push; clones call the GitHub copy `mirror`. This sets up a new repo the same way. Each step ends
on a check; move to the next one only when it holds.

If the user gave a name or other details along with the command, start from those.

1. **Agree on the details with the user** before creating anything on either forge: the name, a
   one-line description, public or private, topics (optional), and whether it gets a GitHub copy at
   all, since some repos stay on Forgejo alone. Both forges get the same name, description,
   visibility and topics.
   *Done when* the user has confirmed every one of them.

2. **Create it on Forgejo:** `fj -H git.svc.lan.cx repo create <name> -d "<description>"`, adding
   `-P` for private. `fj` has no command for topics; set them in the repo's settings page on
   Forgejo, or ask the user to.
   *Done when* `fj -H git.svc.lan.cx repo view dpereira/<name>` shows it.

3. **Create it on GitHub** (skip for a Forgejo-only repo). Leave it empty, since the mirror fills it:

   ```sh
   gh repo create kriansa/<name> --public -d "<description>" --disable-wiki   # or --private
   gh repo edit kriansa/<name> --enable-projects=false   # add --add-topic <a>,<b> for topics
   ```

   This matches the existing copies: issues on, wiki and projects off.
   *Done when* `gh repo view kriansa/<name>` shows it.

4. **Add the push mirror** (skip for a Forgejo-only repo): run `add-push-mirror <name>` from this
   skill's folder. It is the only thing that reads the GitHub token (`Github/Forgejo-PAT` in the
   password store) and hands it to Forgejo without printing it. If it reports the password store is
   locked, ask the user to unlock their GPG key and run it again.
   *Done when* it prints the new mirror with `sync_on_commit: true`.

5. **Connect the local repo.** With no local copy yet, clone it:
   `git clone ssh://git@git.svc.lan.cx/dpereira/<name>.git ~/Projects/<name>`. For an existing local
   repo, add `origin` with that same address; if it already has an `origin`, show the user where it
   points before replacing it. Then add the GitHub copy (skip for a Forgejo-only repo) and, once
   there is a first commit, push to Forgejo:

   ```sh
   git remote add mirror git@github.com:kriansa/<name>.git
   git push -u origin <branch>
   ```

   *Done when* `git remote -v` lists the remotes and the branch tracks `origin`.

6. **Confirm the copy reached GitHub** (skip for a Forgejo-only repo). The mirror runs a few seconds
   after the push. Run `add-push-mirror <name>` again: it changes nothing and prints the mirror's
   state.
   *Done when* `last_error` is empty, `last_update` is later than the push, and
   `git ls-remote mirror <branch>` shows the same commit as `git rev-parse <branch>`.
   An authentication error usually means the GitHub token's repository access leaves out the new
   repo. Ask the user to add it to the token on GitHub, then push again.
