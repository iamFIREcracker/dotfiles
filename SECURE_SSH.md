# Secure ssh for coding agents

Status as of 2026-10-24.  Work recovery notes: everything another session
needs to pick this up.

## Goal

Limit what a coding agent (Claude Code, pi) can do over ssh: commands it
runs via `ssh HOST COMMAND` are allowed, denied, or put to the user for
approval.  Explicitly a speed bump, not a sandbox -- the user accepts that
an agent can get around it.

Requirements stated by the user, in order:

1. Gate via ssh config (block the identity or prompt to review the command).
2. Keep `~/.ssh/config` minimal; all logic (detect / allow / deny) in a
   script.
3. Must work when the user is connected over ssh (no access to the macOS
   desktop).
4. Must also cover the pi agent, not only Claude Code.

## Current state

- `bin/ssh-authorize-command` -- written, executable, tested (see below).
  **Not committed.**  (`~/bin` is a symlink to this repo's `bin/`.)
- `~/.ssh/config` -- **not modified**.  It is not tracked in this repo.  The
  user has not yet been asked to / agreed to install the block.
- This file (`SECURE_SSH.md`) -- not committed either.

Next steps, pending the user's go-ahead:

1. Add the block below to the very top of `~/.ssh/config`.
2. Commit `bin/ssh-authorize-command` (and possibly this file).
3. Try the macOS dialog fallback once by hand (never exercised).

## Installation

At the very top of `~/.ssh/config` (first obtained value wins, so it must
precede every `Host` block):

```
Match !exec "~/bin/ssh-authorize-command %n"
    ProxyCommand /usr/bin/false
    ControlPath none
```

- Script exit 0: the block does not apply, ssh proceeds normally.
- Script exit non-zero: `ProxyCommand /usr/bin/false` makes the connection
  fail (`Connection closed by UNKNOWN port 65535`, exit 255).
- `ControlPath none`: without it, a denied command would ride an existing
  ControlMaster connection, where ProxyCommand never runs.

## How the script works

1. **Agent detection** (`is_agent`): `CLAUDECODE` (Claude Code),
   `PI_CODING_AGENT` (pi), or `AI_AGENT` (set by both).  Not an agent ->
   exit 0 immediately, so git, unison and the user's own ssh are unaffected.
2. **Finding the command**: `Match exec` has no token for the remote
   command.  The script's parent is ssh, so it reads
   `ps -ww -o args= -p $PPID` (walking up to 3 ancestors until `comm` ends
   in `ssh`; fails closed if none found).
3. **Parsing**: word-split the invocation, skip options (value-taking flags
   `BbcDEeFIiJLlmOoPpQRSWw`, clustered or separate), first non-option is the
   destination, options after the destination are skipped too (ssh re-runs
   getopt after the host), first non-option after that starts the command.
   `--` handled.  ssh itself joins command words with spaces, so the
   rejoined string is what the remote shell receives.
4. **Policy** (`decide`): a `case` on `$host` / `$command` printing
   `allow`, `deny` or `ask`.  Current example rules:
   - allow `git-upload-pack *` on github.com / gitlab.com (fetch only);
   - deny anything containing `rm -rf` (checked before allows);
   - allow `uptime`, `df -h`, `free -h`, `systemctl status *`,
     `journalctl *`;
   - everything else: ask.
5. **Overrides**: `allow` is downgraded to `ask` when the command contains
   any of `; & | $ \` ( ) < > \` or is empty (empty = interactive shell, or
   commands fed on stdin: `echo ... | ssh host`).
6. **Prompt**:
   - `ask_tmux`: picks the most recently active tmux client
     (`list-clients -F '#{client_activity} #{client_name}' | sort -rn`),
     writes the message to a `mktemp -d` dir, runs
     `tmux display-popup -c CLIENT -E "'$0' --prompt 'DIR'"`.  The script
     re-invoked with `--prompt` shows the message (folded to popup width)
     and reads one key with `read -s -n 1 -t $TIMEOUT`; only `y` creates
     `DIR/allow`.  Decision = existence of that file (fail closed even if a
     tmux version does not propagate the popup's exit status).  Returns 2
     when no client is attached.
   - `ask_macos` (only if `ask_tmux` returned 2): `osascript` dialog,
     Deny is default and cancel button, `giving up after TIMEOUT`; allowed
     only if the button returned is exactly `Allow`.
   - `TIMEOUT=120`.
7. **Denial message**: prints
   `ssh-authorize-command: HOST: not authorized: COMMAND` to stderr (it
   reaches the agent's terminal), then exits 1.

## Known limitations / open items

- Bypasses: `ssh -F /dev/null`, `-o ProxyCommand=none`, `-o ControlPath=...`,
  unsetting the environment variables, other ssh clients (paramiko), reading
  key files directly.
- macOS dialog fallback is **untested** (would have popped up on the user's
  screen).
- ProxyJump spawns an inner `ssh -W host:port jump` with an empty command:
  expect a second prompt for the jump host.  Add an allow rule if needed.
- pi passes its whole environment to user `!cmd` shell commands too, so the
  user's own ssh typed inside pi will probably be gated.  Not verified.
- If `CanonicalizeHostname` or `Match final` is ever used, the config is
  parsed twice and the script (and prompt) may run twice.  Not an issue
  with the current config.
- Quoting inside options/host is lost by `ps` word-splitting (irrelevant for
  the command part, see step 3).
- Only tested on this Mac (OpenSSH_10.6p1, tmux 3.8, bash via
  `/usr/bin/env bash`).  Linux untested; `ps -ww -o args=/comm=/ppid=` should
  be portable.

## Findings (why it is built this way)

- OpenSSH 10.x ssh_config `Match` supports `exec`, `command` (matches the
  remote command or subsystem name; `""` = none), `sessiontype`
  (shell/exec/subsystem/none), `tagged`, `version`.  An earlier draft put
  the allowlist in `Match command`; moved into the script at the user's
  request.
- `Match` criteria are evaluated left to right and stop at the first
  failure: an `exec` after a failing criterion is not run (verified).
- `ssh -G` evaluates `Match exec` too -- handy for testing without
  connecting.
- `tmux display-popup -E`, invoked from a shell (tmux 3.8), **blocks until
  the popup closes** and propagated the popup command's exit status (rc=3
  in a test).  The script still decides by marker file, to fail closed.
- Claude Code's Bash tool: `CLAUDECODE=1`,
  `AI_AGENT=claude-code_<version>_agent`, no tty (`tty` -> "not a tty"), so
  prompting on /dev/tty is impossible; hence tmux popup / GUI dialog.
- pi (Homebrew `pi-coding-agent` 1.1.0, package `@earendil-works/pi-coding-agent`):
  `dist/cli/setup.js:5` sets `process.env.PI_CODING_AGENT = "true"` and
  `AI_AGENT = "pi"`; the bash tool (`dist/core/tools/bash.js`, `getShellEnv()`
  in `dist/utils/shell.js`) spawns with a copy of `process.env`, adding
  `PI_SESSION_ID` etc.
- macOS `script(1)` needs a tty on stdin (`tcgetattr/ioctl: Operation not
  supported on socket`), so a headless tmux client is attached with a
  Python pty instead (below).

## Stronger alternatives (discussed, not implemented)

- Hardware-backed keys needing presence per signature: FIDO
  (`ssh-keygen -t ed25519-sk`) or Secretive (Secure Enclave + Touch ID).
  The only option an agent cannot route around.
- `ssh-add -c`: agent-side confirmation per key use; needs `SSH_ASKPASS`
  in the ssh-agent's environment (awkward with launchd); run a dedicated
  agent and point `IdentityAgent` at it.  Shows the key, not the command.
- Server side: a separate key for agents, restricted in `authorized_keys`
  with `restrict,command="..."`, `from=`.
- Claude Code: `ask` permission rule for `Bash(ssh *)` or a PreToolUse hook
  (misses ssh run from inside scripts).

## Test harness

Everything ran against a scratch config and a private tmux server (`-L
gatetest`), never the user's live server.  Recreate in a scratch dir `$S`.

Scratch ssh config (`$S/cfg`); the trailing `Host *` shows whether the
gate let the connection through:

```
Match !exec "/Users/matteolandi/my-env/dotfiles/bin/ssh-authorize-command %n"
    ProxyCommand /usr/bin/false
    ControlPath none
Host *
    ProxyCommand /bin/echo reached
```

Decision helper (allowed -> `proxycommand /bin/echo reached`; denied ->
the stderr message plus `proxycommand /usr/bin/false`):

```bash
t() { ssh -F $S/cfg -G "$@" 2>&1 | grep -E 'authorize|^proxycommand' | tr '\n' ' '; echo; }
t box uptime                 # allow
t box rm -rf /tmp/x          # deny
t box -p 2222 -tt uptime     # options after host: allow
t -l root -- box uptime      # allow
t -o SendEnv=GIT_PROTOCOL git@github.com "git-upload-pack 'x/y.git'"   # allow
env -u CLAUDECODE -u AI_AGENT -u PI_CODING_AGENT \
    ssh -F $S/cfg -G box rm -rf /x       # not an agent: allow
env -u CLAUDECODE -u AI_AGENT PI_CODING_AGENT=true \
    ssh -F $S/cfg -G box rm -rf /x       # pi: deny
```

Prompt path: point the script's `tmux` at the private server and attach a
pty client that types a key after a delay.

```bash
export TMUX=/private/tmp/tmux-501/gatetest,0,0
tmux -L gatetest -f /dev/null new -d -x 100 -y 30 'sleep 600'
python3 -I $S/pty_client.py gatetest 2 y 4 & sleep 1
t box cat /etc/hosts         # y -> allow; repeat with n / x -> deny
wait
tmux -L gatetest kill-server
```

`$S/pty_client.py` (args: socket name, delay before typing, keys, total
duration; the logging variant appended a 5th arg, a file receiving the
client's screen output, used to check the popup text):

```python
# Attach a tmux client on a pty; after DELAY seconds type KEYS; run for DURATION.
import os, pty, sys, time, select, fcntl, termios, struct
sock, delay, keys, duration = sys.argv[1], float(sys.argv[2]), sys.argv[3], float(sys.argv[4])
pid, fd = pty.fork()
if pid == 0:
    os.environ["TERM"] = "xterm-256color"
    os.execvp("tmux", ["tmux", "-L", sock, "attach"])
fcntl.ioctl(fd, termios.TIOCSWINSZ, struct.pack("HHHH", 30, 100, 0, 0))
start = time.time(); sent = False
while time.time() - start < duration:
    r, _, _ = select.select([fd], [], [], 0.1)
    if r:
        try: os.read(fd, 65536)
        except OSError: break
    if not sent and time.time() - start >= delay:
        os.write(fd, keys.encode()); sent = True
```

Results (all as expected): allow rules pass without prompt; `rm -rf`
denied, even chained after `uptime` with `y` pressed (deny wins);
`uptime && ls` prompts and passes on `y`; `cat /etc/hosts` passes on `y`,
denied on `n`; empty command denied on `x`; non-agent passes; pi variables
detected.  Popup text checked by stripping escapes from the captured
client output:

```
An agent requests ssh to box

  Command:    uptime && ls
  Invocation: ssh -F ... -G box -p 2222 uptime && ls

Allow? [y/N]
```
