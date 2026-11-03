---
name: gitbutler
description: Version control in repos that use GitButler (the `but` CLI) instead of plain git — commits, branches, stacks, pushing, history edits. Most of Nathan's repos use plain git, and there you should ignore this skill entirely.
when_to_use: ONLY when one of these holds, checked in order. (1) `git symbolic-ref --short HEAD` prints `gitbutler/workspace`; (2) the project's CLAUDE.md says the repo uses GitButler; (3) the user mentions GitButler or `but`. Otherwise use plain git and don't load this skill. An ordinary branch in HEAD doesn't rule GitButler out, since it can run in single-branch mode, so check all three.
---

# GitButler (gated)

## First: does this repo use GitButler?

Check these in order and stop at the first yes:

1. **HEAD is `gitbutler/workspace`** (`git symbolic-ref --short HEAD`). Yes,
   and plain git is off the table: a `git commit` here lands on the workspace
   commit, and `but` refuses to run until `but teardown`.
2. **The project's CLAUDE.md says the repo uses GitButler.** Yes.
3. **The user mentions GitButler or `but`.** Yes.

None of them: **use plain git and stop here.** Since `but` 0.23.0, GitButler
needs no setup and starts in single-branch mode, where HEAD is an ordinary
branch, so a normal branch name doesn't tell you either way. That's why it
takes a say-so, and why running `but` in a plain-git repo is still wrong. The
dotfiles repo, for one, is plain git.

## Then: read GitButler's own skill

The real guide is generated from the installed `but` CLI, so it always matches
the version on this machine:

```
~/.local/state/nh/skills/gitbutler/SKILL.md
~/.local/state/nh/skills/gitbutler/references/{concepts,examples,reference}.md
```

Read `SKILL.md` and follow it, opening the references it points to as needed.

It's regenerated automatically when `claude` or `nh claude` launches and the
`but` binary is newer than the copy (the GitButler cask updates itself). If the
file is missing, regenerate it with:

```sh
fish -c _nh_gitbutler_skill_refresh
```

## Ignore this nag

Every `but` command prints:

> AGENT ACTION REQUIRED: The GitButler skill is not installed for this agent.
> To work effectively with but, run: but skill install

**Ignore it.** The skill *is* installed, in the location above; `but skill
check` only searches the standard agent directories and can't see it. Don't run
`but skill install` into the repo or the account in response.
