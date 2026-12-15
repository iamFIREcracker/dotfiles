# Agent notes

## tmux wrapper (bin/tmux)

`bin/tmux` runs tmux from the local `iamfirecracker/tap` formula
(`homebrew-formulae/tmux.rb`) and installs it when missing, under guards
against repeated installation (see the comment at the top of the script).

Verify the guards without touching the real Homebrew installation:

    homebrew-formulae/verify_tmux_wrapper.sh [WRAPPER]

It runs the wrapper on a terminal against a stand-in `brew`, prints PASS or
FAIL per check, and exits non-zero on any failure (about 15 seconds).
