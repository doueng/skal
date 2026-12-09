"""Where the cursor lands after wide text, as Ghostty draws it.

  python3 -I test/width_session.py [-- CMD...]   (default: bb -cp src -m skal.main)

Runs skal in a pseudo-terminal (bench/pty.py), types lines of the hard
cases (CJK, emoji ZWJ sequences, flags, keycaps, skin tones, combining
marks), and replays everything skal wrote through libghostty-vt, the library
Ghostty draws with, grapheme clustering on (mode 2027). skal puts the
cursor by its own measure of the text (skal.width); Ghostty puts the text by
its own. They agree when the cursor sits just after the last character
drawn, and on a character's first cell after each Left. Exit 2 without
libghostty-vt.
"""
import ctypes, importlib.util, os, sys, tempfile, time

here = os.path.dirname(os.path.abspath(__file__))
def load(name, path):
    spec = importlib.util.spec_from_file_location(name, path)
    m = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(m)
    return m
gw = load('ghostty_width', os.path.join(here, 'ghostty_width.py'))
pty = load('pty_session', os.path.join(here, '..', 'bench', 'pty.py'))
L = gw.L

class GridRef(ctypes.Structure):
    _fields_ = [('node', ctypes.c_void_p), ('x', ctypes.c_uint16), ('y', ctypes.c_uint16)]
class Coord(ctypes.Structure):
    _fields_ = [('x', ctypes.c_uint16), ('y', ctypes.c_uint32)]
class PointValue(ctypes.Union):
    _fields_ = [('coordinate', Coord), ('_padding', ctypes.c_uint64 * 2)]
class Point(ctypes.Structure):
    _fields_ = [('tag', ctypes.c_int), ('value', PointValue)]

COLS, ROWS = 120, 40
CURSOR_X, CURSOR_Y = 3, 4
CELL_CODEPOINT, CELL_WIDE = 1, 3
SPACER_TAIL, SPACER_HEAD = 2, 3

class Screen:
    """A libghostty-vt terminal fed what skal wrote."""
    def __init__(self, data):
        self.t = ctypes.c_void_p()
        assert L.ghostty_terminal_new(None, ctypes.byref(self.t), COLS, ROWS) == 0
        self.write(b'\x1b[?2027h')  # grapheme clustering, as Ghostty runs by default
        self.write(data)
    def write(self, b):
        L.ghostty_terminal_vt_write(self.t, ctypes.c_char_p(b), ctypes.c_size_t(len(b)))
    def cursor(self):
        x, y = ctypes.c_uint16(), ctypes.c_uint16()
        L.ghostty_terminal_get(self.t, CURSOR_X, ctypes.byref(x))
        L.ghostty_terminal_get(self.t, CURSOR_Y, ctypes.byref(y))
        return x.value, y.value
    def cell(self, x, y):
        """(codepoint, wide) of the cell at column x, row y of the active area."""
        p = Point(0, PointValue(Coord(x, y)))
        ref = GridRef()
        assert L.ghostty_terminal_grid_ref(self.t, p, ctypes.byref(ref)) == 0
        c = ctypes.c_uint64()
        L.ghostty_grid_ref_cell(ctypes.byref(ref), ctypes.byref(c))
        cp, wide = ctypes.c_uint32(), ctypes.c_int()
        L.ghostty_cell_get(c, CELL_CODEPOINT, ctypes.byref(cp))
        L.ghostty_cell_get(c, CELL_WIDE, ctypes.byref(wide))
        return cp.value, wide.value
    def free(self):
        L.ghostty_terminal_free(self.t)

def settle(s, quiet=0.4, limit=10.0):
    """Reads until skal has written nothing for quiet seconds."""
    end = time.monotonic() + limit
    while time.monotonic() < end:
        try:
            if not s.pump(quiet):
                return
        except EOFError:
            return

def starts_of(scr, row, after):
    """Columns of row from after on where a drawn character begins."""
    out = []
    for x in range(after, COLS):
        cp, wide = scr.cell(x, row)
        if cp and wide not in (SPACER_TAIL, SPACER_HEAD):
            out.append(x)
    return out

LINES = [
    'echo 日本語 x',
    'echo 👨‍👩‍👧 🇸🇪 ❤️ 1️⃣ 👍🏻 x',
    'echo é ｱ 한 क्ष λ … │ x',
]

def check(cmd, text, fails):
    s = pty.Session(cmd)
    try:
        s.wait_for('\u00a0  '.encode('utf-8'))
        settle(s)
        s.send(text.encode('utf-8'))
        s.wait_for(b' x', 10.0)
        settle(s)
        scr = Screen(s.buf)
        cx, cy = scr.cursor()
        # The last x typed: the cursor must be just after it.
        last = max((x for x in range(COLS) if scr.cell(x, cy)[0] == ord('x')), default=None)
        if last is None or cx != last + 1:
            fails.append(f'{text!r}: cursor at column {cx}, the last x at {last}')
        # Each Left: the cursor on the first cell of a character (or the
        # input's start), never inside one, and never moving right.
        first = last - (gw.width(text))  + 1 if last is not None else 0
        starts = set(starts_of(scr, cy, max(0, first))) | {max(0, first)}
        scr.free()
        prev = cx
        for k in range(len(text)):
            mark = len(s.buf)
            s.send(b'\x1b[D')
            settle(s, 0.15)
            scr = Screen(s.buf)
            x, y = scr.cursor()
            scr.free()
            if y != cy or x > prev or (x not in starts and x != prev):
                fails.append(f'{text!r}: after {k + 1} Left the cursor is at column {x} row {y}, not on a character (starts {sorted(starts)})')
                break
            prev = x
    finally:
        s.close()

def main():
    args = sys.argv[1:]
    cmd = args[args.index('--') + 1:] if '--' in args else ['bb', '-cp', os.path.join(here, '..', 'src'), '-m', 'skal.main']
    # No init.clj and no history: the built-in λ prompt, no suggestions.
    os.environ['XDG_CONFIG_HOME'] = tempfile.mkdtemp()
    os.environ['XDG_DATA_HOME'] = tempfile.mkdtemp()
    fails = []
    for text in LINES:
        check(cmd, text, fails)
    for f in fails:
        print('width session:', f)
    print('width session', 'FAILED' if fails else 'ok')
    sys.exit(1 if fails else 0)

if __name__ == '__main__':
    main()
