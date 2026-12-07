#!/usr/bin/env python3
"""Balanced typing and = at the prompt, read off the screen (test/vt.py):
typing a form with brackets in strings and comments, Backspace in an empty
pair, a bracketed paste kept as pasted, Enter before the closers that typing
left, and = in normal mode formatting a pasted form. Each case runs its line
and checks the value too. Run from the project root by ./check.sh; SKAL_BB
picks the bb."""
import importlib.util, os, shutil, sys, tempfile, time

def load(name, path):
    spec = importlib.util.spec_from_file_location(name, path)
    m = importlib.util.module_from_spec(spec); spec.loader.exec_module(m); return m

ptydrv = load('ptydrv', 'bench/pty.py')
vt = load('vt', 'test/vt.py')
MARK = '\u00a0  '.encode()
PASTE = (b'\x1b[200~', b'\x1b[201~')

home = tempfile.mkdtemp()
try:
    os.makedirs(home + '/data'); os.makedirs(home + '/config')
    os.environ['XDG_DATA_HOME'] = home + '/data'
    os.environ['XDG_CONFIG_HOME'] = home + '/config'
    os.chdir(os.path.dirname(os.path.abspath(__file__)) + '/..')
    s = ptydrv.Session([os.environ.get('SKAL_BB', 'bb'), '-cp', 'src', '-m', 'skal.main'])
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
                s.send(ch.encode()); time.sleep(0.05)

        def paste(text):
            s.send(PASTE[0] + text.encode() + PASTE[1]); time.sleep(0.2)

        def start():
            # A fresh prompt: the row it starts on.
            return screen().r

        def rows(top):
            # The input as drawn, from the prompt's row down, without the prompt.
            sc = screen()
            out = [l.rstrip() for l in sc.lines()[top:]]
            # The prompt ends in a no-break space and two spaces; a continuation
            # line starts with a no-break space, a dot and a space.
            out = [l.split('\u00a0  ', 1)[-1] if i == 0 else l[3:] if l.startswith('\u00a0. ') else l
                   for i, l in enumerate(out)]
            while out and not out[-1]:
                out.pop()
            return out

        def check(what, top, want):
            got = rows(top)
            if got != want:
                fails.append('%s: input %r, wanted %r' % (what, got, want))

        def run(what, want):
            s.send(b'\r')
            try:
                s.wait_for(want.encode(), timeout=10)
            except Exception:
                fails.append('%s: no %r after Enter' % (what, want))
            time.sleep(0.4)

        # Typed as keys: each opener brings its closer, each typed closer steps
        # over it, and brackets in strings stay as typed.
        top = start(); keys('(str "<" (count "a(b[c{") ">")')
        check('typing', top, ['(str "<" (count "a(b[c{") ">")'])
        run('typing', '<6>\r\n')

        # Backspace in an empty pair deletes both.
        top = start(); keys('(str "<d" (')
        check('pair typed', top, ['(str "<d" ())'])
        keys('\x7f')
        check('pair deleted', top, ['(str "<d" )'])
        keys('">")'); run('backspace', '<d>\r\n')

        # In a comment ( is plain; Enter before the closers starts a new line
        # under the form, and the closers move down with the cursor.
        top = start(); keys('(str "<c" ; (')
        check('comment', top, ['(str "<c" ; ()'])
        keys('\r')
        check('enter before closers', top, ['(str "<c" ; (', '     )'])
        keys('">")'); run('comment', '<c>\r\n')

        # A bracketed paste is kept as pasted: no closers added.
        top = start(); paste('(str "<q" "(["')
        check('paste', top, ['(str "<q" "(["'])
        keys(' ">")'); run('paste', '<q([>\r\n')

        # = in normal mode: == formats the pasted form at the cursor.
        top = start(); paste('(let [x 1]\n        (str "<f"\nx ">")\n)')
        keys('\x1b'); time.sleep(0.5); keys('==')
        check('==', top, ['(let [x 1]', '  (str "<f"', '       x ">"))'])
        run('==', '<f1>\r\n')

        s.send(b'\x04'); time.sleep(0.3)
        if fails:
            print('\n'.join(screen().lines()))
            sys.exit('paren session: ' + '; '.join(fails))
    finally:
        s.close()
    print('paren session ok')
finally:
    shutil.rmtree(home, ignore_errors=True)
