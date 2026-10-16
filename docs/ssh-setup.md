# SSH Setup

SSH keys are set up manually since they're machine-specific and require careful handling.

## Key Naming Convention

Keys follow the pattern: `id_<algorithm>.<service>.<account>.<purpose>`

Examples:
- `id_ed25519.github.personal.auth` - GitHub personal account, authentication
- `id_ed25519.github.personal.sign` - GitHub personal account, commit signing
- `id_ed25519.github.myorg.auth` - GitHub, an org's authentication key
- `id_ed25519.aws.myproject` - AWS access for a specific project
- `id_ed25519.gigalixir.myapp` - Gigalixir deployment access

## Generating a Key

```shell
ssh-keygen -t ed25519 -f ~/.ssh/id_ed25519.<service>.<account>.<purpose>
```

Use a passphrase when prompted.

Reference: https://docs.github.com/en/authentication/connecting-to-github-with-ssh/generating-a-new-ssh-key-and-adding-it-to-the-ssh-agent

## SSH Config Structure

Edit `~/.ssh/config`:

```
# Global settings
Host *
  AddKeysToAgent yes
  UseKeychain yes
  IdentitiesOnly yes

# GitHub - personal (the default)
Host github.com
  Hostname github.com
  User git
  IdentityFile ~/.ssh/id_ed25519.github.personal.auth

# GitHub - an org's key (use a custom host alias)
Host myorg.github.com
  Hostname github.com
  User git
  IdentityFile ~/.ssh/id_ed25519.github.myorg.auth

# Other services follow the same pattern
Host ssh.example.com
  Hostname ssh.example.com
  IdentityFile ~/.ssh/id_ed25519.example.myaccount
```

**`IdentitiesOnly yes` matters.** Without it, ssh offers every key loaded
in the ssh-agent *before* the host's own `IdentityFile`, and `AddKeysToAgent`
means the agent fills up as you work. GitHub accepts any key on your
account, so a push to `myorg.github.com` can quietly authenticate with
another org's key, and a key you never added to GitHub goes unnoticed.
With it, each host uses only the keys it names.

**Order matters for `Host *`.** For most settings ssh keeps the *first*
value it finds, so whatever `Host *` sets at the top of the file wins over
the specific blocks below it. Put only true defaults there (like the three
above), or move `Host *` to the bottom so specific blocks get first say.
`IdentityFile` is the exception: ssh collects it from every matching block.
The order of the specific blocks doesn't matter: `Host github.com` only
matches the name `github.com`, never `myorg.github.com`.

## Several Keys for GitHub

Each org (or account) gets its own key and host alias, as above. They can
all belong to one GitHub account: the alias only picks which key is used.

Clone with the alias:
```shell
# Personal (default)
git clone git@github.com:username/repo.git

# An org's key
git clone git@myorg.github.com:myorg/repo.git
```

To publish a new local repo under an alias, create it on GitHub and add the
remote yourself (`gh repo create --push` always uses plain `github.com`):
```shell
gh repo create myorg/repo --private
git remote add origin git@myorg.github.com:myorg/repo.git
git push -u origin main
```

## Adding Keys to GitHub

1. Copy the public key:
   ```shell
   cat ~/.ssh/id_ed25519.github.personal.auth.pub | pbcopy
   ```

2. Add at https://github.com/settings/keys

   Add `.auth` keys as **Authentication** keys and `.sign` keys as
   **Signing** keys; commits only show as Verified if the signing key is
   there. With gh: `gh ssh-key add <key>.pub --type signing`.

## Verifying Setup

Check each alias, not just `github.com`:

```shell
ssh -T git@github.com
ssh -T git@myorg.github.com
```

Should see: "Hi username! You've successfully authenticated..."

To see which key actually authenticated:

```shell
ssh -v -T git@myorg.github.com 2>&1 | grep -E "Offering|accepts"
```
