# Load machine-local fish state that lives OUTSIDE the dotfiles git tree.
#
# ~/.local/state/nh/*.fish holds per-machine, gitignored fish snippets —
# notably secrets.fish (managed by `nh secrets`). We source them here in
# conf.d so they load BEFORE config.fish, making any exported variables
# available for the rest of shell startup.
#
# This file contains NO secrets itself — it's just the loader, and is safe
# to track in git. The values live only in ~/.local/state/nh/ (chmod 600),
# which is never committed.
if test -d $HOME/.local/state/nh
    for f in $HOME/.local/state/nh/*.fish
        test -r $f; and source $f
    end
end
