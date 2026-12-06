"""smoke.py SCROLL_BINARY: start Scroll in an 80x24 pseudo-terminal from
another directory, with an empty HOME and a scratch XDG_STATE_HOME, pick
the Easy scroll, dive in, crawl about and quit, and fail unless the
tutorial was drawn, the game quit cleanly and nothing was written to HOME,
the state folder or the working directory (Scroll keeps no files)."""
import fcntl, os, pty, select, struct, sys, tempfile, termios, time

binary = os.path.abspath(sys.argv[1])
home = tempfile.mkdtemp()
state = tempfile.mkdtemp()
work = tempfile.mkdtemp()
os.chdir(work)
pid, fd = pty.fork()
if pid == 0:
    os.environ.clear()
    os.environ.update(TERM="xterm-256color", HOME=home, XDG_STATE_HOME=state,
                      PATH="/usr/bin:/bin", LANG="C.UTF-8")
    os.execv(binary, [binary])
fcntl.ioctl(fd, termios.TIOCSWINSZ, struct.pack("HHHH", 24, 80, 0, 0))

def read_for(seconds):
    out, end = b"", time.time() + seconds
    while time.time() < end:
        r, _, _ = select.select([fd], [], [], 0.2)
        if r:
            try:
                out += os.read(fd, 65536)
            except OSError:
                break
    return out

out = read_for(2)
# Q asks to make sure; y says "Bye!", and the next key closes the game
for key in (b"j", b"d", b"j", b"j", b"l", b"Q", b"y", b" "):
    os.write(fd, key)
    out += read_for(0.7)
out += read_for(1)
done, status = os.waitpid(pid, os.WNOHANG)
if done == 0:
    os.kill(pid, 9)
    os.waitpid(pid, 0)
text = out.decode("utf-8", "replace")
print(f"{len(out)} bytes of output")
if "Easy" not in text or "bookworm" not in text:
    print(text[-2000:])
    sys.exit("smoke test failed: the level choice or the tutorial was not drawn")
if done == 0:
    sys.exit("smoke test failed: the game did not quit on Q, y")
for d in (home, state, work):
    if os.listdir(d):
        sys.exit(f"smoke test failed: files written in {d}: {os.listdir(d)}")
print("ok: the tutorial was drawn, the game quit, and no files were written")
