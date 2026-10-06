---
name: gitbutler
description: Version control in repos that use GitButler (the `but` CLI) instead of plain git — commits, branches, stacks, pushing, history edits. Only for repos in GitButler mode; most of Nathan's repos use plain git, and there you should ignore this skill entirely.
trigger: ONLY when the current repo is in GitButler mode (HEAD is on `gitbutler/workspace`), or the user explicitly mentions GitButler or `but`. Check before using: `git symbolic-ref --short HEAD`. If it prints anything other than `gitbutler/workspace`, use plain git and do not load the rest of this skill.
---

# GitButler (gated)

## First: does this repo use GitButler?

```sh
git symbolic-ref --short HEAD
```

- **`gitbutler/workspace`**: yes. Read on.
- **Anything else** (`main`, a feature branch, an error): **no. Use plain git
  and stop here.** Not every repo uses GitButler, and running `but` in a
  plain-git repo is wrong. The dotfiles repo, for one, is plain git.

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
