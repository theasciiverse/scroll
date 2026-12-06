#!/usr/bin/env python3
"""Records asciiverse/scroll.cast, Scroll's catalog preview, at 100x30
(hub/RECORDING.md): the scroll-shaped level choice, a dive into the Easy
scroll, and the worm following the paths of blank paper Joey left through
the tutorial's story (marked '#' in Level/Tutorial.hs) down to where the
spells begin, then swallowing its way into the words. Needs pyte and asciinema 3. Usage, from
the repo root after asciiverse/build.sh:
    python3 asciiverse/record-preview.py [SEED]"""
import collections, os, pty, select, struct, sys, fcntl, termios, time
import pyte

COLS, ROWS = 100, 30
SEED = sys.argv[1] if len(sys.argv) > 1 else "7"
root = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
env = dict(os.environ, TERM="xterm-256color", COLORTERM="truecolor",
           LANG="C.UTF-8", USER="player", LOGNAME="player",
           PATH=os.path.join(root, "stage") + ":/snap/bin:/usr/bin:/bin")


# ncurses draws runs of one character with REP (CSI n b), which pyte lacks
class Screen(pyte.Screen):
    last = " "
    def draw(self, data):
        if data: self.last = data[-1]
        super().draw(data)
    def rep(self, n=1, *args, **kwargs):
        self.draw(self.last * max(n, 1))

class Stream(pyte.ByteStream):
    csi = dict(pyte.ByteStream.csi, b="rep")

screen = Screen(COLS, ROWS)
stream = Stream(screen)

pid, fd = pty.fork()
if pid == 0:
    os.chdir(root)
    os.execvpe("asciinema", ["asciinema", "rec", "--overwrite", "-q", "-i", "2",
        "--window-size", f"{COLS}x{ROWS}", "--capture-env", "TERM,COLORTERM,LANG",
        "--title", "Scroll", "-c", f"scroll -r {SEED}", "asciiverse/scroll.cast"], env)
fcntl.ioctl(fd, termios.TIOCSWINSZ, struct.pack("HHHH", ROWS, COLS, 0, 0))

def pump(t):
    end = time.time() + t
    while time.time() < end:
        r, _, _ = select.select([fd], [], [], 0.01)
        if r:
            try: stream.feed(os.read(fd, 65536))
            except OSError: return

def key(k, wait=0.25):
    os.write(fd, k); pump(wait)

def head():
    for y in range(ROWS):
        x = screen.display[y].find("@")
        if x >= 0: return x, y
    return None

def status():
    return screen.display[ROWS - 1]

MOVES = {(0, 1): b"j", (0, -1): b"k", (-1, 0): b"h", (1, 0): b"l"}

def step_down(letters):
    """The first step on the way to the lowest cell within reach: through
    blank paper only, or, with letters set, also through letters to
    swallow, each costing as much as several blank cells."""
    import heapq
    h = head()
    if not h: return None
    dist = {h: 0}
    prev = {}
    q = [(0, h)]
    best = h
    while q:
        d, (x, y) = heapq.heappop(q)
        if d > dist[(x, y)]: continue
        if y > best[1] or (y == best[1] and d < dist[best]): best = (x, y)
        for dx, dy in MOVES:
            n = (x + dx, y + dy)
            if not (0 <= n[0] < COLS and 1 <= n[1] < ROWS - 2): continue
            c = screen.display[n[1]][n[0]]
            if c == " ": cost = 1
            elif letters and c.isalpha(): cost = 6
            else: continue
            if d + cost < dist.get(n, 1 << 30):
                dist[n] = d + cost
                prev[n] = (x, y)
                heapq.heappush(q, (d + cost, n))
    if best == h or best[1] < h[1]: return None
    while prev[best] != h: best = prev[best]
    return MOVES[(best[0] - h[0], best[1] - h[1])]

pump(1.5)
# the level choice: into the Easy scroll, then dive
for k in b"j":
    key(bytes([k]), 0.18)
pump(1.0)
key(b"d", 1.5)

# Joey wrote the tutorial with straight-through paths of whitespace, marked
# '#' in Level/Tutorial.hs: follow them from where the worm lands, reading
# the story on the way down, as far as the spells begin.
import ast, re
src = open(os.path.join(root, "Level", "Tutorial.hs")).read()
body = src[src.index("tutorial = map"):src.index("replace ::")]
text = [ast.literal_eval(m) for m in re.findall(r'^\s*[\[,] (".*?")\s*(?:--.*)?$', body, re.M)]
def opening(c, r):
    return 0 <= r < len(text) and 0 <= c < len(text[r]) and text[r][c] in " #"
shown = [t.replace("#", " ").rstrip() for t in text]

def where():
    """The worm's head in tutorial coordinates, found from a line of the
    story that is on the screen just now (the scroll moves as it is read)."""
    h = head()
    if not h: return None
    for y in range(ROWS):
        for r, t in enumerate(shown):
            if len(t.strip()) > 25 and t in screen.display[y]:
                return h[0] - screen.display[y].index(t), h[1] - (y - r)
    return None

def first_step(start):
    prev, q = {start: None}, collections.deque([start])
    while q:
        c, r = q.popleft()
        if r == goal_row and text[r][c] == "#":
            n = (c, r)
            if n == start: return None
            while prev[n] != start: n = prev[n]
            return MOVES[(n[0] - start[0], n[1] - start[1])]
        for dx, dy in MOVES:
            n = (c + dx, r + dy)
            if n not in prev and opening(*n):
                prev[n] = (c, r); q.append(n)
    return None

goal_row = text.index("                           #####")
t0 = time.time()
while time.time() - t0 < 40:
    if "[More]" in status():
        key(b" ", 0.5); continue
    pos = where()
    k = pos and first_step(pos)
    if os.environ.get("DEBUG"): print(pos, k, file=sys.stderr)
    if not k: break
    key(k, 0.15)
pump(1.5)
# then into the words: swallow straight down until the worm is stuck
for _ in range(8):
    if "[More]" in status(): key(b" ", 0.5)
    key(b"j", 0.35)
pump(2.0)
pump(1.0)
for k in (b"Q", b"y", b" ", b" "):
    key(k, 0.6)
end = time.time() + 3
while time.time() < end and not os.waitpid(pid, os.WNOHANG)[0]:
    pump(0.2)
else:
    pass
try:
    os.kill(pid, 0)
    os.system("pkill -f '^scroll -r " + SEED + "$'")
    os.waitpid(pid, 0)
except (ProcessLookupError, ChildProcessError):
    pass
