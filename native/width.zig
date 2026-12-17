//! skal.width in Zig, for build/skal: display-width and cut as natives
//! (skal.native/display-width, skal.native/cut), by the same rules and the
//! same table as src/skal/width.clj, which snabb runs. The table,
//! src/skal/width_table.clj (generated from Ghostty by
//! build/ghostty-probe table), is parsed at compile time. bench/main.zig checks
//! the two agree on random text before it measures them.
const std = @import("std");
const table_src = @import("embedded").width_table;

fn count(comptime name: []const u8) usize {
    @setEvalBranchQuota(100_000_000);
    var it = std.mem.tokenizeScalar(u8, body(name), ' ');
    var n: usize = 0;
    while (it.next()) |_| n += 1;
    return n;
}

fn body(comptime name: []const u8) []const u8 {
    const key = "(def " ++ name ++ " [";
    const i = std.mem.indexOf(u8, table_src, key).? + key.len;
    return table_src[i..std.mem.indexOfScalarPos(u8, table_src, i, ']').?];
}

fn parse(comptime Int: type, comptime name: []const u8) [count(name)]Int {
    @setEvalBranchQuota(100_000_000);
    var out: [count(name)]Int = undefined;
    var it = std.mem.tokenizeScalar(u8, body(name), ' ');
    var k: usize = 0;
    while (it.next()) |t| : (k += 1) out[k] = std.fmt.parseInt(Int, t, 0) catch unreachable;
    return out;
}

const starts = parse(u32, "starts");
const values = parse(u16, "values");
const blocks = parse(u16, "blocks");

// Grapheme classes, bits 2-5 of a value (see skal.width).
const OTHER = 0;
const EXTEND = 1;
const ZWJ = 2;
const PREPEND = 3;
const RI = 4;
const L = 5;
const V = 6;
const T = 7;
const SYLLABLE = 8;
const CONTROL = 9;
const MODIFIER = 10;

fn props(cp: u32) u16 {
    var lo: usize = if (cp < 0x40000) blocks[cp >> 8] else 0;
    var hi: usize = if (cp < 0x3FF00) blocks[(cp >> 8) + 1] else starts.len - 1;
    while (lo < hi) {
        const mid = (lo + hi + 1) / 2;
        if (starts[mid] <= cp) lo = mid else hi = mid - 1;
    }
    return values[lo];
}

/// props of the ASCII characters, looked up without a search.
const ascii_props = blk: {
    @setEvalBranchQuota(1_000_000);
    var t: [128]u16 = undefined;
    for (0..128) |c| t[c] = props(c);
    break :blk t;
};

inline fn klass(v: u16) u16 {
    return (v >> 2) & 15;
}
inline fn bit(v: u16, comptime b: u4) bool {
    return (v >> b) & 1 == 1;
}

/// Grapheme clusters of UTF-8 text, as skal.width cuts them: escape
/// sequences are clusters of no width, and a cluster never continues into
/// printable ASCII.
const Walker = struct {
    b: []const u8,
    i: usize = 0,
    // The cluster being built: where it starts, its width, its last code point.
    start: usize = 0,
    cw: u8 = 0,
    pcp: i64 = -1,
    pv: u16 = 0,
    ri: u32 = 0,
    emoji: u8 = 0,
    incb: u8 = 0,

    const Cluster = struct { start: usize, end: usize, width: u8 };

    fn flush(w: *Walker, at: usize) ?Cluster {
        if (w.pcp < 0) return null;
        const c: Cluster = .{ .start = w.start, .end = at, .width = w.cw };
        w.pcp = -1;
        return c;
    }

    fn begin(w: *Walker, at: usize, cp: u32, v: u16) void {
        w.start = at;
        w.cw = @intCast(v & 3);
        w.pcp = cp;
        w.pv = v;
    }

    fn escapeEnd(b: []const u8, i: usize) usize {
        var j = i + 1;
        if (j >= b.len) return j;
        switch (b[j]) {
            '[' => {
                j += 1;
                while (j < b.len and b[j] >= 0x30 and b[j] <= 0x3F) j += 1;
                while (j < b.len and b[j] >= 0x20 and b[j] <= 0x2F) j += 1;
                // Not a CSI: ESC [ alone, as the regex's last choice reads it.
                return if (j < b.len and b[j] >= 0x40 and b[j] <= 0x7E) j + 1 else i + 2;
            },
            ']' => {
                j += 1;
                while (j < b.len and b[j] != 0x07 and b[j] != 0x1B) j += 1;
                if (j < b.len and b[j] == 0x07) return j + 1;
                if (j + 1 < b.len and b[j] == 0x1B and b[j + 1] == '\\') return j + 2;
                return j;
            },
            else => {
                while (j < b.len and b[j] >= 0x20 and b[j] <= 0x2F) j += 1;
                return if (j < b.len and b[j] >= 0x30 and b[j] <= 0x7E) j + 1 else i + 1;
            },
        }
    }

    /// Skips a run of printable ASCII at i, two characters or more: all but
    /// the last are clusters of width 1, returned as their count, and the
    /// last begins one (a keycap's digit may go on). 0 when there is no run.
    /// The cluster before, if any, is returned in done.
    fn skipPrintable(w: *Walker, done: *?Cluster) usize {
        const b = w.b;
        var j = w.i;
        while (j + 16 <= b.len and printable16(b[j..][0..16])) j += 16;
        while (j < b.len and b[j] >= 0x20 and b[j] < 0x7F) j += 1;
        if (j < w.i + 2) return 0;
        done.* = w.flush(w.i);
        const n = j - 1 - w.i;
        const last = j - 1;
        w.begin(last, w.b[last], ascii_props[w.b[last]]);
        w.ri = 0;
        w.emoji = 0;
        w.incb = 0;
        w.i = last + 1;
        return n;
    }

    /// The next cluster, or null at the end.
    fn next(w: *Walker) ?Cluster {
        const b = w.b;
        while (w.i < b.len) {
            const at = w.i;
            const c0 = b[at];
            if (c0 == 0x1B) {
                const e = escapeEnd(b, at);
                if (w.flush(at)) |c| return c;
                // Clusters do not join across an escape: start afresh.
                w.ri = 0;
                w.emoji = 0;
                w.incb = 0;
                w.i = e;
                return .{ .start = at, .end = e, .width = 0 };
            }
            var cp: u32 = c0;
            var n: usize = 1;
            if (c0 >= 0x80) {
                const seq_len = std.unicode.utf8ByteSequenceLength(c0) catch 1;
                if (at + seq_len <= b.len) {
                    if (std.unicode.utf8Decode(b[at .. at + seq_len])) |decoded| {
                        cp = decoded;
                        n = seq_len;
                    } else |_| {
                        cp = c0;
                        n = 1;
                    }
                } else {
                    cp = c0;
                    n = 1;
                }
            }
            w.i = at + n;
            const v = if (cp < 0x80) ascii_props[cp] else props(cp);
            if (c0 >= 0x20 and c0 < 0x7F) {
                // Printable ASCII starts a cluster.
                const done = w.flush(at);
                w.begin(at, cp, v);
                w.ri = 0;
                w.emoji = 0;
                w.incb = 0;
                if (done) |c| return c;
                continue;
            }
            const k = klass(v);
            const ri2: u32 = if (k == RI) w.ri + 1 else 0;
            const emoji2: u8 = if (bit(v, 6)) 1 else if (k == EXTEND and w.emoji == 1) 1 else if (k == ZWJ and w.emoji == 1) 2 else 0;
            const incb2: u8 = if (bit(v, 9)) 2 else if ((k == EXTEND or k == ZWJ) and w.incb == 2) 2 else 0;
            if (w.pcp >= 0 and joins(@intCast(w.pcp), w.pv, cp, v, w.ri, w.emoji, w.incb)) {
                if ((cp == 0xFE0F or cp == 0xFE0E) and !bit(w.pv, 7)) continue;
                if (cp == 0xFE0F) w.cw = 2 else if (cp == 0xFE0E) w.cw = 1 else if ((v & 3) > 0 and k != MODIFIER) w.cw = 2;
                w.pcp = cp;
                w.pv = v;
            } else {
                const done = w.flush(at);
                w.begin(at, cp, v);
                w.ri = ri2;
                w.emoji = emoji2;
                w.incb = incb2;
                if (done) |c| return c;
                continue;
            }
            w.ri = ri2;
            w.emoji = emoji2;
            w.incb = incb2;
        }
        return w.flush(b.len);
    }
};

fn joins(pcp: u32, pv: u16, cp: u32, v: u16, ri: u32, emoji: u8, incb: u8) bool {
    _ = cp;
    const pk = klass(pv);
    const k = klass(v);
    if (pk == CONTROL or k == CONTROL) return false;
    if (k == EXTEND or k == ZWJ) return true;
    if (pk == PREPEND) return true;
    const lv = pk == SYLLABLE and (pcp - 0xAC00) % 28 == 0;
    return (pk == L and (k == L or k == V or k == SYLLABLE)) or
        ((pk == V or lv) and (k == V or k == T)) or
        ((pk == T or pk == SYLLABLE) and k == T) or
        (incb == 2 and bit(v, 8)) or
        (pk == ZWJ and emoji == 2 and bit(v, 6)) or
        (pk == RI and k == RI and ri % 2 == 1) or
        (k == MODIFIER and bit(pv, 10));
}

const Vec = @Vector(16, u8);

/// Whether 16 bytes are all printable ASCII (0x20-0x7E).
inline fn printable16(p: *const [16]u8) bool {
    const v: Vec = p.*;
    return @reduce(.And, (v -% @as(Vec, @splat(0x20))) < @as(Vec, @splat(0x5F)));
}

/// Columns UTF-8 text s takes on a terminal.
pub fn displayWidth(s: []const u8) usize {
    // All printable ASCII, as most text is: 16 bytes at a time.
    var i: usize = 0;
    while (i + 16 <= s.len and printable16(s[i..][0..16])) i += 16;
    while (i < s.len and s[i] >= 0x20 and s[i] < 0x7F) i += 1;
    if (i == s.len) return i;
    // The last printable character may begin a cluster (a keycap's digit).
    const from = if (i > 0) i - 1 else 0;
    var w: Walker = .{ .b = s, .i = from };
    var total: usize = from;
    while (true) {
        var done: ?Walker.Cluster = null;
        const n = w.skipPrintable(&done);
        if (n > 0) {
            if (done) |c| total += c.width;
            total += n;
            continue;
        }
        const c = w.next() orelse break;
        total += c.width;
    }
    return total;
}

/// Bytes of the longest start of s that fits in cols columns.
pub fn cutBytes(s: []const u8, cols: usize) usize {
    var w: Walker = .{ .b = s };
    var used: usize = 0;
    while (true) {
        const at = w.i;
        var done: ?Walker.Cluster = null;
        const n = w.skipPrintable(&done);
        if (n > 0) {
            const before = if (done) |c| c.width else 0;
            if (used + before + n > cols) {
                // Too far: walk from the cluster before one at a time.
                w = .{ .b = s, .i = if (done) |c| c.start else at };
                break;
            }
            used += before + n;
            continue;
        }
        const c = w.next() orelse return s.len;
        if (used + c.width > cols) return c.start;
        used += c.width;
    }
    while (w.next()) |c| {
        if (used + c.width > cols) return c.start;
        used += c.width;
    }
    return s.len;
}

test "widths" {
    const cases = .{
        .{ "abc", 3 },   .{ "日本", 4 },        .{ "😀x", 3 },  .{ "été", 3 },  .{ "λ", 1 },
        .{ "\x1b[1;36mλ \x1b[0m", 2 }, .{ "👨‍👩‍👧", 2 }, .{ "❤️", 2 }, .{ "1️⃣", 2 }, .{ "🇸🇪", 2 },
        .{ "👍🏻", 2 },    .{ "क्ष", 2 },        .{ "e\u{301}", 1 }, .{ "\tx", 1 }, .{ "\x1b]133;A\x07$ ", 2 },
        .{ "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa1\u{FE0F}", 33 },
    };
    inline for (cases) |c| try std.testing.expectEqual(@as(usize, c[1]), displayWidth(c[0]));
    try std.testing.expectEqual(@as(usize, 3), cutBytes("日本語", 3));
    try std.testing.expectEqual(@as(usize, 1), cutBytes("a👨‍👩‍👧b", 2));
    // Invalid UTF-8 lead byte followed by ASCII must advance by 1 byte, not swallow 'a'.
    try std.testing.expectEqual(@as(usize, 3), displayWidth("\xC3ab"));
}
