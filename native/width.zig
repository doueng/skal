//! skal.width in Zig, for build/skal: display-width and cut as natives
//! (skal.native/display-width, skal.native/cut), by the same rules and the
//! same table as src/skal/width.clj, which snabb runs. The table,
//! src/skal/width_table.clj (generated from Ghostty by
//! build/ghostty-probe table), is parsed at compile time. bench/main.zig checks
//! the two agree on random text before it measures them.
const std = @import("std");
const table_src = @import("embedded").width_table;
const core = @import("width_core_malm.zig");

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

fn props(cp: u32) u16 {
    return core.lookup_props(&starts, &values, &blocks, cp);
}

/// props of the ASCII characters, looked up without a search.
const ascii_props = blk: {
    @setEvalBranchQuota(1_000_000);
    var t: [128]u16 = undefined;
    for (0..128) |c| t[c] = props(c);
    break :blk t;
};

/// Grapheme clusters of UTF-8 text, as skal.width cuts them: escape
/// sequences are clusters of no width, and a cluster never continues into
/// printable ASCII.
const Walker = struct {
    b: []const u8,
    i: usize = 0,
    st: core.ClusterState = .{},

    const Cluster = core.Cluster;

    fn flush(w: *Walker, at: usize) ?Cluster {
        return core.cluster_flush(&w.st, at);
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
        core.cluster_begin(&w.st, last, w.b[last], ascii_props[w.b[last]]);
        core.cluster_reset_ext(&w.st);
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
                const e = core.escape_end(b, at);
                if (w.flush(at)) |c| return c;
                // Clusters do not join across an escape: start afresh.
                core.cluster_reset_ext(&w.st);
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
                if (core.cluster_step_ascii(&w.st, at, cp, v)) |c| return c;
                continue;
            }
            if (core.cluster_step(&w.st, at, cp, v)) |c| return c;
        }
        return w.flush(b.len);
    }
};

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
