//! Ghostty's text widths and screens, through libghostty-vt (the library
//! Ghostty draws with), for skal's tests. Built by zig build ghostty-probe
//! -Dghostty-vt=PREFIX (`guix build libghostty-vt`) into build/ghostty-probe.
//!
//!   ghostty-probe table          print src/skal/width_table.clj
//!   ghostty-probe oracle         per stdin line (a JSON string): its columns
//!                                with grapheme clustering on (mode 2027), as
//!                                Ghostty draws it
//!   ghostty-probe screen COLS ROWS   stdin's bytes written to a COLS x ROWS
//!                                terminal, grapheme clustering on: prints
//!                                {"cursor":[x,y],"cells":[[[cp,wide]...]...]}
//!
//! The table classifies every code point by probing Ghostty, not the Unicode
//! files: its width alone, how it joins a grapheme cluster, whether it is an
//! emoji. skal.width measures clusters from it by the same rules Ghostty uses.
const std = @import("std");
const linux = std.os.linux;

// ghostty/vt/unicode.h, terminal.h, grid_ref.h, point.h and screen.h.
extern fn ghostty_unicode_codepoint_width(cp: u32) u8;
extern fn ghostty_unicode_grapheme_width(cps: [*]const u32, len: usize, width: ?*u8) usize;
const Terminal = ?*anyopaque;
const GridRef = extern struct { node: ?*anyopaque, x: u16, y: u16 };
const Coord = extern struct { x: u16, y: u32 };
const PointValue = extern union { coordinate: Coord, _padding: [2]u64 };
const Point = extern struct { tag: c_int, value: PointValue };
extern fn ghostty_terminal_new(allocator: ?*const anyopaque, terminal: *Terminal, cols: u16, rows: u16) c_int;
extern fn ghostty_terminal_free(terminal: Terminal) void;
extern fn ghostty_terminal_vt_write(terminal: Terminal, data: [*]const u8, len: usize) void;
extern fn ghostty_terminal_get(terminal: Terminal, data: c_int, out: *anyopaque) c_int;
extern fn ghostty_terminal_grid_ref(terminal: Terminal, point: Point, out: *GridRef) c_int;
extern fn ghostty_grid_ref_cell(ref: *const GridRef, out: *u64) c_int;
extern fn ghostty_cell_get(cell: u64, data: c_int, out: *anyopaque) c_int;

// The store's libghostty-vt.a is built against glibc, whose large-file
// names musl spells without the 64 (off_t is 64 bits on aarch64 in both),
// and arc4random_buf, which musl 1.2 lacks: getrandom fills the same need.
extern fn mmap(addr: ?*anyopaque, len: usize, prot: c_int, flags: c_int, fd: c_int, off: i64) ?*anyopaque;
extern fn lseek(fd: c_int, off: i64, whence: c_int) i64;
extern fn preadv(fd: c_int, iov: ?*const anyopaque, n: c_int, off: i64) isize;
extern fn openat(dirfd: c_int, path: [*:0]const u8, flags: c_int, ...) c_int;
export fn mmap64(addr: ?*anyopaque, len: usize, prot: c_int, flags: c_int, fd: c_int, off: i64) ?*anyopaque {
    return mmap(addr, len, prot, flags, fd, off);
}
export fn lseek64(fd: c_int, off: i64, whence: c_int) i64 {
    return lseek(fd, off, whence);
}
export fn preadv64(fd: c_int, iov: ?*const anyopaque, n: c_int, off: i64) isize {
    return preadv(fd, iov, n, off);
}
export fn openat64(dirfd: c_int, path: [*:0]const u8, flags: c_int, mode: c_uint) c_int {
    return openat(dirfd, path, flags, mode);
}
export fn arc4random_buf(buf: [*]u8, n: usize) void {
    var off: usize = 0;
    while (off < n) {
        const rc = linux.getrandom(buf + off, n - off, 0);
        if (linux.errno(rc) == .SUCCESS) off += rc;
    }
}

const data_cursor_x = 3;
const data_cursor_y = 4;
const cell_codepoint = 1;
const cell_wide = 3;

// ---------------------------------------------------------------- output

var out_buf: [1 << 16]u8 = undefined;
var out_len: usize = 0;

fn flush() void {
    var off: usize = 0;
    while (off < out_len) {
        const rc = linux.write(1, out_buf[off..].ptr, out_len - off);
        if (linux.errno(rc) != .SUCCESS) linux.exit(1);
        off += rc;
    }
    out_len = 0;
}

fn put(s: []const u8) void {
    for (s) |c| {
        if (out_len == out_buf.len) flush();
        out_buf[out_len] = c;
        out_len += 1;
    }
}

fn print(comptime fmt: []const u8, args: anytype) void {
    var b: [256]u8 = undefined;
    put(std.fmt.bufPrint(&b, fmt, args) catch unreachable);
}

fn die(msg: []const u8) noreturn {
    _ = linux.write(2, msg.ptr, msg.len);
    linux.exit(1);
}

fn readAll(a: std.mem.Allocator) []u8 {
    var list: std.ArrayListUnmanaged(u8) = .empty;
    var buf: [1 << 16]u8 = undefined;
    while (true) {
        const rc = linux.read(0, &buf, buf.len);
        if (linux.errno(rc) == .INTR) continue;
        if (linux.errno(rc) != .SUCCESS) die("read failed\n");
        if (rc == 0) return list.items;
        list.appendSlice(a, buf[0..rc]) catch die("out of memory\n");
    }
}

// ---------------------------------------------------------------- widths

const Gw = struct { n: usize, w: u8 };

/// Codepoints the first cluster of cps takes, and its width.
fn gw(cps: []const u32) Gw {
    var w: u8 = 0;
    const n = ghostty_unicode_grapheme_width(cps.ptr, cps.len, &w);
    return .{ .n = n, .w = w };
}

fn isControl(c: u32) bool {
    return c < 0x20 or (0x7f <= c and c < 0xa0);
}

/// Columns of cps: clusters measured as Ghostty does, control characters 0.
fn width(cps: []const u32) usize {
    var total: usize = 0;
    var i: usize = 0;
    while (i < cps.len) {
        if (isControl(cps[i])) {
            i += 1;
            continue;
        }
        var j = i;
        while (j < cps.len and !isControl(cps[j])) j += 1;
        const g = gw(cps[i..j]);
        total += g.w;
        i += g.n;
    }
    return total;
}

// Grapheme classes, as skal.width numbers them (bits 2-5 of a table value).
// EXTEND continues the cluster before it (Extend and SpacingMark alike); it
// widens the cluster to 2 when its own width is not 0, as Ghostty measures.
// SYLLABLE is a Hangul syllable: LV or LVT, which skal.width tells apart.
// MODIFIER, a skin tone, continues only an emoji that takes one (MODBASE).
const OTHER = 0;
const EXTEND = 1;
const ZWJ = 2;
const PREPEND = 3;
const RI = 4;
const L_ = 5;
const V_ = 6;
const T_ = 7;
const SYLLABLE = 8;
const CONTROL = 9;
const MODIFIER = 10;
const EXTPICT = 1 << 6;
const VSBASE = 1 << 7;
const CONSONANT = 1 << 8;
const LINKER = 1 << 9;
const MODBASE = 1 << 10;

fn classify(c: u32) u32 {
    if (isControl(c)) return CONTROL << 2;
    if (0xd800 <= c and c <= 0xdfff) return 1; // a lone surrogate: one column, as Java strings show it
    const w: u32 = ghostty_unicode_codepoint_width(c);
    var v: u32 = w;
    if (c == 0x200d) {
        v |= ZWJ << 2;
    } else if (0x1f1e6 <= c and c <= 0x1f1ff) {
        v |= RI << 2;
    } else if ((0x1100 <= c and c <= 0x115f) or (0xa960 <= c and c <= 0xa97c)) {
        v |= L_ << 2;
    } else if ((0x1160 <= c and c <= 0x11a7) or (0xd7b0 <= c and c <= 0xd7c6)) {
        v |= V_ << 2;
    } else if ((0x11a8 <= c and c <= 0x11ff) or (0xd7cb <= c and c <= 0xd7fb)) {
        v |= T_ << 2;
    } else if (0xac00 <= c and c <= 0xd7a3) {
        v |= SYLLABLE << 2;
    } else {
        const g = gw(&.{ 0x61, c });
        if (g.n == 2) {
            // What skal.width assumes.
            if ((g.w == 2) != (w > 0)) die("an Extend whose width skal.width does not expect\n");
            v |= EXTEND << 2;
        } else if (gw(&.{ c, 0x61 }).n == 2) {
            v |= PREPEND << 2;
        } else if (gw(&.{ 0x1f44d, c }).n == 2) {
            v |= MODIFIER << 2;
        }
    }
    const class = (v >> 2) & 15;
    if (gw(&.{ c, 0x200d, 0x1f600 }).n == 3 and (class == OTHER or class == EXTEND)) v |= EXTPICT;
    if (c != 0x200d) {
        const a = gw(&.{ c, 0xfe0f });
        const b = gw(&.{ c, 0xfe0e });
        if (a.n == 2 and a.w == 2 and b.n == 2 and b.w == 1) v |= VSBASE;
    }
    if ((v >> 2) & 15 == OTHER and gw(&.{ 0x915, 0x94d, c }).n == 3) v |= CONSONANT;
    if (gw(&.{ 0x915, c, 0x937 }).n == 3 and c != 0x200d) v |= LINKER;
    if (gw(&.{ c, 0x1f3fb }).n == 2 and (v >> 2) & 15 == OTHER) v |= MODBASE;
    return v;
}

fn table(a: std.mem.Allocator) void {
    // [start value] for each run of equal values.
    var starts: std.ArrayListUnmanaged(u32) = .empty;
    var vals: std.ArrayListUnmanaged(u32) = .empty;
    var prev: ?u32 = null;
    var c: u32 = 0;
    while (c < 0x110000) : (c += 1) {
        const v = classify(c);
        if (prev == null or v != prev.?) {
            starts.append(a, c) catch die("out of memory\n");
            vals.append(a, v) catch die("out of memory\n");
            prev = v;
        }
    }
    put(";; Generated by build/ghostty-probe table (test/ghostty/probe.zig) from libghostty-vt: do not edit.\n");
    put("(ns skal.width-table\n");
    put("  \"Every code point by runs: where each run starts, and its value: bits 0-1\n");
    put("  its width alone, bits 2-5 its grapheme class, bit 6 emoji (Extended\n");
    put("  Pictographic), 7 an emoji variation base, 8 an Indic consonant, 9 a\n");
    put("  virama that joins consonants, 10 an emoji a skin tone modifies.\n");
    put("  blocks: for each 256 code points of planes 0-3, the run of the first.\n");
    put("  skal.width reads it; see its classes.\")\n\n");
    put("(def starts [");
    for (starts.items, 0..) |s, i| {
        if (i > 0) put(" ");
        print("0x{X}", .{s});
    }
    put("])\n\n(def values [");
    for (vals.items, 0..) |v, i| {
        if (i > 0) put(" ");
        print("{d}", .{v});
    }
    // For each 256 code points of planes 0-3, the run its first one is in.
    put("])\n\n(def blocks [");
    var r: usize = 0;
    var blk: u32 = 0;
    while (blk < 0x400) : (blk += 1) {
        while (r + 1 < starts.items.len and starts.items[r + 1] <= blk * 256) r += 1;
        if (blk > 0) put(" ");
        print("{d}", .{r});
    }
    put("])\n");
}

/// The code points of UTF-8 text; a byte that starts no character counts
/// as U+FFFD, as a decoder that replaces does.
fn codepoints(a: std.mem.Allocator, s: []const u8) []u32 {
    var out: std.ArrayListUnmanaged(u32) = .empty;
    var i: usize = 0;
    while (i < s.len) {
        const n = std.unicode.utf8ByteSequenceLength(s[i]) catch 1;
        const cp: u32 = if (i + n <= s.len) (std.unicode.utf8Decode(s[i .. i + n]) catch 0xfffd) else 0xfffd;
        out.append(a, cp) catch die("out of memory\n");
        i += if (cp == 0xfffd and n > s.len - i) 1 else n;
    }
    return out.items;
}

/// Answers each line as it comes: a test asks one at a time.
fn oracle(a: std.mem.Allocator) void {
    var pending: std.ArrayListUnmanaged(u8) = .empty;
    var buf: [1 << 16]u8 = undefined;
    while (true) {
        const rc = linux.read(0, &buf, buf.len);
        if (linux.errno(rc) == .INTR) continue;
        if (linux.errno(rc) != .SUCCESS) die("read failed\n");
        if (rc == 0) break;
        pending.appendSlice(a, buf[0..rc]) catch die("out of memory\n");
        while (std.mem.indexOfScalar(u8, pending.items, '\n')) |nl| {
            var scratch = std.heap.ArenaAllocator.init(std.heap.c_allocator);
            defer scratch.deinit();
            const line = pending.items[0..nl];
            if (line.len > 0) {
                const parsed = std.json.parseFromSlice([]const u8, scratch.allocator(), line, .{}) catch die("oracle: a line is not a JSON string\n");
                print("{d}\n", .{width(codepoints(scratch.allocator(), parsed.value))});
                flush();
            }
            pending.replaceRange(a, 0, nl + 1, &.{}) catch die("out of memory\n");
        }
    }
}

fn screen(a: std.mem.Allocator, cols: u16, rows: u16) void {
    var t: Terminal = null;
    if (ghostty_terminal_new(null, &t, cols, rows) != 0) die("ghostty_terminal_new failed\n");
    defer ghostty_terminal_free(t);
    const mode = "\x1b[?2027h"; // grapheme clustering, as Ghostty runs by default
    ghostty_terminal_vt_write(t, mode, mode.len);
    const data = readAll(a);
    ghostty_terminal_vt_write(t, data.ptr, data.len);
    var x: u16 = 0;
    var y: u16 = 0;
    _ = ghostty_terminal_get(t, data_cursor_x, &x);
    _ = ghostty_terminal_get(t, data_cursor_y, &y);
    print("{{\"cursor\":[{d},{d}],\"cells\":[", .{ x, y });
    var row: u32 = 0;
    while (row < rows) : (row += 1) {
        if (row > 0) put(",");
        put("[");
        var col: u16 = 0;
        while (col < cols) : (col += 1) {
            var ref: GridRef = undefined;
            const p = Point{ .tag = 0, .value = .{ .coordinate = .{ .x = col, .y = row } } };
            if (ghostty_terminal_grid_ref(t, p, &ref) != 0) die("ghostty_terminal_grid_ref failed\n");
            var cell: u64 = 0;
            _ = ghostty_grid_ref_cell(&ref, &cell);
            var cp: u32 = 0;
            var wide: c_int = 0;
            _ = ghostty_cell_get(cell, cell_codepoint, &cp);
            _ = ghostty_cell_get(cell, cell_wide, &wide);
            if (col > 0) put(",");
            print("[{d},{d}]", .{ cp, wide });
        }
        put("]");
    }
    put("]}\n");
}

pub fn main(init: std.process.Init.Minimal) void {
    var arena = std.heap.ArenaAllocator.init(std.heap.c_allocator);
    defer arena.deinit();
    const a = arena.allocator();
    const argv = init.args.toSlice(a) catch die("out of memory\n");
    var next: usize = 1;
    const args = struct {
        fn get(v: []const [:0]const u8, i: *usize) ?[]const u8 {
            if (i.* >= v.len) return null;
            i.* += 1;
            return v[i.* - 1];
        }
    };
    const cmd = args.get(argv, &next) orelse die(usage);
    if (std.mem.eql(u8, cmd, "table")) {
        table(a);
    } else if (std.mem.eql(u8, cmd, "oracle")) {
        oracle(a);
    } else if (std.mem.eql(u8, cmd, "screen")) {
        const cols = std.fmt.parseInt(u16, args.get(argv, &next) orelse die(usage), 10) catch die(usage);
        const rows = std.fmt.parseInt(u16, args.get(argv, &next) orelse die(usage), 10) catch die(usage);
        screen(a, cols, rows);
    } else die(usage);
    flush();
}

const usage = "usage: ghostty-probe table | oracle | screen COLS ROWS\n";
