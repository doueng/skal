#!/usr/bin/env python3
"""The history autosuggestion stays on the input line: typing, deleting and
dismissing it with Ctrl+C never moves the prompt or leaves lines behind,
even for a history line that ends in a newline, a duplicate, or a
multi-line form. Drives cljsh in a pty and reads the screen it leaves
(test/vt.py). Run from the project root by ./check.sh; CLJSH_BB picks the bb."""
import importlib.util, os, shutil, sys, tempfile, time

def load(name, path):
    spec = importlib.util.spec_from_file_location(name, path)
    m = importlib.util.module_from_spec(spec); spec.loader.exec_module(m); return m

ptydrv = load('ptydrv', 'bench/pty.py')
vt = load('vt', 'test/vt.py')
MARK = '\u00a0  '.encode()

home = tempfile.mkdtemp()
try:
    os.makedirs(home + '/data/cljsh'); os.makedirs(home + '/config')
    # Oldest first, as cljsh writes them: \\n is a newline in the line.
    with open(home + '/data/cljsh/history', 'w') as f:
        f.write('1:rex sessions\n2:rex server status\\n\n3:rex server status\\n\n'
                '4:(+ 1\\n   2)\n5:rex session\n')
    os.environ['XDG_DATA_HOME'] = home + '/data'
    os.environ['XDG_CONFIG_HOME'] = home + '/config'
    os.chdir(os.path.dirname(os.path.abspath(__file__)) + '/..')
    s = ptydrv.Session([os.environ.get('CLJSH_BB', 'bb'), '-cp', 'src', '-m', 'cljsh.main'])
    fails = []
    try:
        s.wait_for(MARK); time.sleep(1.5); s.pump(0.2)

        def screen():
            try:
                s.pump(0.3)
                while s.pump(0.1): pass
            except EOFError:
                pass
            return vt.Screen(40, 120).feed(s.buf.decode('utf-8', 'replace'))

        def keys(text):
            for ch in text:
                s.send(ch.encode()); time.sleep(0.08)

        home_row = screen().r

        def check(what, want):
            sc = screen()
            rows = sc.lines()
            if sc.r != home_row:
                fails.append('%s: the cursor moved from row %d to %d' % (what, home_row, sc.r))
            extra = [l for i, l in enumerate(rows) if i != sc.r and 'rex' in l]
            if extra:
                fails.append('%s: lines left below or above the input: %r' % (what, extra))
            line = rows[sc.r] if sc.r < len(rows) else ''
            if not line.endswith(want):
                fails.append('%s: input row %r, wanted it to end with %r' % (what, line, want))

        keys('rex ser'); check('typed rex ser', 'rex server status')
        keys('v'); check('typed v', 'rex server status')
        keys('\x7f'); check('one backspace', 'rex server status')
        keys('\x7f'); check('two backspaces', 'rex session')
        keys('\x7f\x7f\x7f'); check('back to rex', 'rex session')
        s.send(b'\x03'); time.sleep(0.5)
        # Ctrl+C keeps the line as typed, without its suggestion, and a new prompt.
        rows = screen().lines()
        if [l for l in rows if 'status' in l or 'session' in l]:
            fails.append('after Ctrl+C a suggestion is left: %r' % rows)
        if len([l for l in rows if l.rstrip().endswith('rex')]) != 1:
            fails.append('after Ctrl+C wanted the line once: %r' % rows)
        home_row = screen().r
        keys('(+ '); sc = screen()
        if sc.r != home_row or len(sc.lines()) > home_row + 1:
            fails.append('multi-line suggestion drew below the input: %r' % sc.lines())
        s.send(b'\x03'); time.sleep(0.3)
        s.send(b'\x04'); time.sleep(0.3)
        if fails:
            print('\n'.join(screen().lines()))
            sys.exit('suggestion: ' + '; '.join(fails))
    finally:
        s.close()
    print('suggestion ok')
finally:
    shutil.rmtree(home, ignore_errors=True)
