# A person at a terminal, for the no-core-dump test: run a program on a
# terminal of its own, wait for the passphrase prompt, say so, and type the
# passphrase only when told to. What the terminal shows is kept in a file,
# and the program's process number in another.
#
#   PASSPHRASE_FILE STATE_DIRECTORY PROGRAM ARGUMENT...

import os
import pty
import sys
import time

passphrase, state, command = sys.argv[1], sys.argv[2], sys.argv[3:]
pid, terminal = pty.fork()
if pid == 0:
    os.execv(command[0], command)
with open(state + "/pid", "w") as out:
    out.write(str(pid))


def show() -> bool:
    """Keep what the terminal shows next; false once the program is gone."""
    try:
        shown = os.read(terminal, 4096)
    except OSError:
        return False
    with open(state + "/screen", "ab") as screen:
        screen.write(shown)
    return bool(shown)


with open(state + "/screen", "wb"):
    pass
while b"Vault passphrase: " not in open(state + "/screen", "rb").read():
    if not show():
        sys.exit("the program ended before it asked for the passphrase")
open(state + "/prompted", "w").close()
while not os.path.exists(state + "/go"):
    time.sleep(0.1)
with open(passphrase, "rb") as typed:
    os.write(terminal, typed.readline())
while show():
    pass
_, status = os.waitpid(pid, 0)
with open(state + "/status", "w") as out:
    out.write(str(os.WTERMSIG(status)) if os.WIFSIGNALED(status) else "exited")
