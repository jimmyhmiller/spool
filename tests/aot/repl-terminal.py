"""repl-terminal.py SPOOL: type at the REPL in a terminal of its own."""
import fcntl, os, pty, re, select, struct, sys, tempfile, termios, time

history = tempfile.mktemp()
pid, tty = pty.fork()
if pid == 0:
    os.environ.update(TERM="xterm-256color", SPOOL_REPL_HISTORY=history, SPOOL_NO_USER_DEPS="1")
    os.environ.pop("NO_COLOR", None)
    os.execv(sys.argv[1], [sys.argv[1], "repl"])
fcntl.ioctl(tty, termios.TIOCSWINSZ, struct.pack("HHHH", 40, 60, 0, 0))
seen = ""

def read_until(pattern, seconds=10):
    global seen
    end = time.time() + seconds
    while time.time() < end:
        plain = re.sub(r"\x1b\[[0-9;?]*[A-Za-z]", "", seen)
        if re.search(pattern, plain, re.S):
            return plain
        if select.select([tty], [], [], 0.1)[0]:
            try:
                seen += os.read(tty, 65536).decode("utf-8", "replace")
            except OSError:
                break
    sys.exit("waited for %r, got: %r" % (pattern, seen[-600:]))

def pause(seconds):
    global seen
    end = time.time() + seconds
    while time.time() < end:
        if select.select([tty], [], [], 0.05)[0]:
            seen += os.read(tty, 65536).decode("utf-8", "replace")

def typed(text, pattern):
    global seen
    seen = ""
    os.write(tty, text.encode())
    return read_until(pattern)

start = time.time()
read_until("user=> ")
ready = time.time() - start
typed("(+ 40 2)\r", r"\n42\r?\n")
assert "\x1b[36m42" in seen, "a number has a color: %r" % seen
typed("(str \"h\u00e9\" \"\U0001F600\")\r", "\n\"h\u00e9\U0001F600\"")
typed("(/ 1 0)\r", "Divide by zero")
typed("(class *e)\r", "ArithmeticException")
typed("(zipmap (range 12) (repeat \"abcdefgh\"))\r", r"\{0 \"abcdefgh\",\r?\n")
typed("(range)\r", r"\(0 1 2 .*198 199\s+\.\.\.\)")
# Interrupted, twice, and what was defined is still there.
typed("(def kept 7)\r", "#'user/kept")
for code in ["(loop [] (recur))", "(Thread/sleep 60000)"]:
    typed(code + "\r", r"\r\r\n")
    # A terminal goes on reading; the program waits for that when it changes modes.
    pause(0.5)
    typed("\x03", "Interrupted.*user=> ")
typed("kept\r", r"\n7\r?\n")
# Completion, an entry of two lines, and the history.
# Keys that come together are a paste, in which a tab is only a tab.
typed("(reduce-k", r"\(reduce-k")
pause(0.2)
typed("\t", r"reduce-kv")
pause(0.2)
typed(" + 0 [1 2])\r", r"\n4\r?\n")
typed("(let [x 5]\n(* x x))\r", r"\n25\r?\n")
typed("\x1b[A\r", r"\n25\r?\n")
typed("(ns other)\r", "other=> ")
os.write(tty, b"\x04")
end = time.time() + 5
while time.time() < end:
    done, status = os.waitpid(pid, os.WNOHANG)
    if done:
        break
    if select.select([tty], [], [], 0.05)[0]:
        try: os.read(tty, 65536)
        except OSError: pass
else:
    os.kill(pid, 9); sys.exit("^D did not leave")
assert status == 0, status
os.unlink(history)
print("REPL in a terminal OK")
print("ready after %d ms" % (ready * 1000), file=sys.stderr)
