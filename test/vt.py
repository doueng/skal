#!/usr/bin/env python3
"""A small terminal emulator for tests: feeds the bytes a program wrote and
keeps the screen they leave, for the escapes cljsh's editor writes (cursor
moves, erase, SGR, modes, OSC). Every character takes one column."""
import re

CSI = re.compile(r'\x1b\[([0-9;?]*)([ -/]*)([@-~])')
OSC = re.compile(r'\x1b\][^\x07\x1b]*(\x07|\x1b\\)')

class Screen:
    def __init__(self, rows=40, cols=120):
        self.rows, self.cols = rows, cols
        self.grid = [[' '] * cols for _ in range(rows)]
        self.r = self.c = 0
        self.pending = False  # the cursor sits past the last column

    def _lf(self):
        if self.r == self.rows - 1:
            self.grid.pop(0); self.grid.append([' '] * self.cols)
        else:
            self.r += 1

    def _put(self, ch):
        if self.pending:
            self.c = 0; self._lf(); self.pending = False
        self.grid[self.r][self.c] = ch
        if self.c == self.cols - 1:
            self.pending = True
        else:
            self.c += 1

    def _csi(self, params, final):
        ps = [int(p) if p.isdigit() else 0 for p in params.lstrip('?').split(';')] if params else []
        n = (ps[0] if ps and ps[0] else 1)
        self.pending = False
        if final == 'A': self.r = max(0, self.r - n)
        elif final == 'B': self.r = min(self.rows - 1, self.r + n)
        elif final == 'C': self.c = min(self.cols - 1, self.c + n)
        elif final == 'D': self.c = max(0, self.c - n)
        elif final == 'G': self.c = min(self.cols - 1, n - 1)
        elif final == 'H':
            self.r = min(self.rows - 1, (ps[0] if ps and ps[0] else 1) - 1)
            self.c = min(self.cols - 1, (ps[1] if len(ps) > 1 and ps[1] else 1) - 1)
        elif final == 'J':
            mode = ps[0] if ps else 0
            if mode == 0:
                self.grid[self.r][self.c:] = [' '] * (self.cols - self.c)
                for i in range(self.r + 1, self.rows): self.grid[i] = [' '] * self.cols
            elif mode in (2, 3):
                self.grid = [[' '] * self.cols for _ in range(self.rows)]
        elif final == 'K':
            mode = ps[0] if ps else 0
            if mode == 0: self.grid[self.r][self.c:] = [' '] * (self.cols - self.c)
            elif mode == 2: self.grid[self.r] = [' '] * self.cols
        # m, h, l, q, n, c, u and the rest change no cells.

    def feed(self, text):
        i = 0
        while i < len(text):
            ch = text[i]
            if ch == '\x1b':
                m = CSI.match(text, i)
                if m:
                    self._csi(m.group(1), m.group(3)); i = m.end(); continue
                m = OSC.match(text, i)
                if m:
                    i = m.end(); continue
                i += 2; continue
            if ch == '\r': self.c = 0; self.pending = False
            elif ch == '\n': self._lf(); self.pending = False
            elif ch == '\b': self.c = max(0, self.c - 1); self.pending = False
            elif ch == '\t': self.c = min(self.cols - 1, (self.c // 8 + 1) * 8)
            elif ord(ch) >= 32: self._put(ch)
            i += 1
        return self

    def lines(self):
        """The screen's rows, trailing blanks and blank rows at the end dropped."""
        ls = [''.join(r).rstrip() for r in self.grid]
        while ls and not ls[-1]: ls.pop()
        return ls
