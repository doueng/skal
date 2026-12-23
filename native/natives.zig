//! skal's direct Zig natives in `skal.native`: /proc process inspection,
//! the terminal size ioctl, the embedded keymap.edn, and skal.width's
//! display-width and cut (native/width.zig). native/main.zig registers them
//! for skal, bench/main.zig for the benchmarks.
const std = @import("std");
const sys = @import("sys");
const posix = std.posix;
const snabb = @import("snabb");
const embedded = @import("embedded");
const api = snabb.api;
const Value = api.value.Value;
const E = api.err.Error;
/// Display width as Ghostty draws it; bench/main.zig checks it against skal.width.
pub const width = @import("width.zig");
const sgtg2 = @import("sgtg2.zig");

// ---------------------------------------------------------------- native functions

fn keymapEdnF(args: []Value) E!Value {
    if (args.len != 0) return api.err.throwf(.ArityException, "Wrong number of args ({d}) passed to: skal.native/keymap-edn", .{args.len});
    return api.str.fromBytes(embedded.keymap_edn);
}

fn termSizeF(args: []Value) E!Value {
    if (args.len != 0) return api.err.throwf(.ArityException, "Wrong number of args ({d}) passed to: skal.native/term-size", .{args.len});
    const fds = [_]posix.fd_t{ 0, 1, 2 };
    for (fds) |fd| {
        var ws: posix.winsize = .{ .row = 0, .col = 0, .xpixel = 0, .ypixel = 0 };
        const rc = std.os.linux.ioctl(fd, std.os.linux.T.IOCGWINSZ, @intFromPtr(&ws));
        if (rc == 0 and ws.col > 0) {
            return api.coll.vectorFrom(&.{ Value.makeFix(ws.col), Value.makeFix(ws.row) });
        }
    }
    return api.coll.vectorFrom(&.{ Value.makeFix(0), Value.makeFix(0) });
}

fn readProcFile(path: []const u8, buf: []u8) ?[]const u8 {
    const fd = sys.open(path, .{ .ACCMODE = .RDONLY, .CLOEXEC = true }, 0) catch return null;
    defer sys.close(fd);
    var total: usize = 0;
    while (total < buf.len) {
        const n = posix.read(fd, buf[total..]) catch return null;
        if (n == 0) break;
        total += n;
    }
    return buf[0..total];
}

/// (skal.native/proc-info pid-str) -> ShapeMap {:pid :ppid :name :state :uid :cpu-s :mem :threads :command} or nil
fn procInfoF(args: []Value) E!Value {
    if (args.len != 1) return api.err.throwf(.ArityException, "Wrong number of args ({d}) passed to: skal.native/proc-info", .{args.len});
    if (!args[0].is(.string)) return .nil;
    const pid_s = api.str.bytesOf(args[0]);
    const pid = std.fmt.parseInt(i64, pid_s, 10) catch return .nil;

    var path_buf: [64]u8 = undefined;
    var stat_buf: [2048]u8 = undefined;
    const stat_path = std.fmt.bufPrint(&path_buf, "/proc/{s}/stat", .{pid_s}) catch return .nil;
    const stat_txt = readProcFile(stat_path, &stat_buf) orelse return .nil;

    const l = std.mem.indexOfScalar(u8, stat_txt, '(') orelse return .nil;
    const r = std.mem.lastIndexOfScalar(u8, stat_txt, ')') orelse return .nil;
    if (r <= l or r + 2 >= stat_txt.len) return .nil;
    const comm = stat_txt[l + 1 .. r];
    const rest = stat_txt[r + 2 ..];

    var fields: [24][]const u8 = undefined;
    var nf: usize = 0;
    var it = std.mem.splitScalar(u8, rest, ' ');
    while (it.next()) |tok| {
        if (nf < fields.len) {
            fields[nf] = tok;
            nf += 1;
        }
    }
    if (nf < 18) return .nil;

    const st_ch = if (fields[0].len > 0) fields[0][0] else '?';
    const state_kw = try api.ns.kw(switch (st_ch) {
        'R' => "running",
        'S' => "sleeping",
        'D' => "disk",
        'Z' => "zombie",
        'T' => "stopped",
        't' => "traced",
        'I' => "idle",
        else => fields[0],
    });
    const ppid = std.fmt.parseInt(i64, fields[1], 10) catch 0;
    const utime = std.fmt.parseInt(i64, fields[11], 10) catch 0;
    const stime = std.fmt.parseInt(i64, fields[12], 10) catch 0;
    const threads = std.fmt.parseInt(i64, fields[17], 10) catch 1;

    // Parse Uid and VmRSS from /proc/<pid>/status
    var status_buf: [4096]u8 = undefined;
    const status_path = std.fmt.bufPrint(&path_buf, "/proc/{s}/status", .{pid_s}) catch return .nil;
    const status_txt = readProcFile(status_path, &status_buf) orelse "";
    var uid_str: []const u8 = "0";
    var rss_kb: i64 = 0;
    var sit = std.mem.splitScalar(u8, status_txt, '\n');
    while (sit.next()) |line| {
        if (std.mem.startsWith(u8, line, "Uid:")) {
            var lit = std.mem.tokenizeAny(u8, line[4..], " \t");
            if (lit.next()) |u| uid_str = u;
        } else if (std.mem.startsWith(u8, line, "VmRSS:")) {
            var lit = std.mem.tokenizeAny(u8, line[6..], " \t");
            if (lit.next()) |kb| rss_kb = std.fmt.parseInt(i64, kb, 10) catch 0;
        }
    }

    // Read /proc/<pid>/cmdline
    var cmd_buf: [4096]u8 = undefined;
    const cmd_path = std.fmt.bufPrint(&path_buf, "/proc/{s}/cmdline", .{pid_s}) catch return .nil;
    const cmd_raw = readProcFile(cmd_path, &cmd_buf) orelse "";
    var cmd_clean: [4096]u8 = undefined;
    var cmd_len: usize = 0;
    for (cmd_raw) |b| {
        if (cmd_len >= cmd_clean.len) break;
        cmd_clean[cmd_len] = if (b == 0) ' ' else b;
        cmd_len += 1;
    }
    const trimmed_cmd = std.mem.trim(u8, cmd_clean[0..cmd_len], " \t\r\n");
    var bracket_buf: [256]u8 = undefined;
    const final_cmd = if (trimmed_cmd.len > 0)
        trimmed_cmd
    else
        std.fmt.bufPrint(&bracket_buf, "[{s}]", .{comm}) catch comm;

    const cpu_d = try api.heap.alloc(api.value.Double, 0);
    cpu_d.v = @as(f64, @floatFromInt(utime + stime)) / 100.0;

    return api.coll.mapFromKvs(&.{
        try api.ns.kw("pid"),     Value.makeFix(pid),
        try api.ns.kw("ppid"),    Value.makeFix(ppid),
        try api.ns.kw("name"),    try api.str.fromBytes(comm),
        try api.ns.kw("state"),   state_kw,
        try api.ns.kw("uid"),     try api.str.fromBytes(uid_str),
        try api.ns.kw("cpu-s"),   Value.fromObj(cpu_d),
        try api.ns.kw("mem"),     Value.makeFix(rss_kb * 1024),
        try api.ns.kw("threads"), Value.makeFix(threads),
        try api.ns.kw("command"), try api.str.fromBytes(final_cmd),
    }, false);
}

/// (skal.native/display-width s): columns s takes on a terminal (native/width.zig).
fn displayWidthF(args: []Value) E!Value {
    if (args.len != 1) return api.err.throwf(.ArityException, "Wrong number of args ({d}) passed to: skal.native/display-width", .{args.len});
    if (!args[0].is(.string)) return api.err.throwf(.IllegalArgumentException, "display-width takes a string", .{});
    return Value.makeFix(@intCast(width.displayWidth(api.str.bytesOf(args[0]))));
}

/// (skal.native/cut s cols): the longest start of s that fits in cols columns.
fn cutF(args: []Value) E!Value {
    if (args.len != 2) return api.err.throwf(.ArityException, "Wrong number of args ({d}) passed to: skal.native/cut", .{args.len});
    if (!args[0].is(.string) or !args[1].isFix()) return api.err.throwf(.IllegalArgumentException, "cut takes a string and a number", .{});
    const b = api.str.bytesOf(args[0]);
    const n = width.cutBytes(b, @intCast(@max(0, args[1].fix())));
    return if (n == b.len) args[0] else api.str.fromBytes(b[0..n]);
}

/// (skal.native/sgtg2-active?): true when publishing natively over SGTG v2 SHM.
fn sgtg2ActiveF(args: []Value) E!Value {
    if (args.len != 0) return api.err.throwf(.ArityException, "Wrong number of args ({d}) passed to: skal.native/sgtg2-active?", .{args.len});
    return if (sgtg2.global.isActive()) .true else .false;
}

/// (skal.native/sgtg2-put-value! edn-str fd): publish bounded *1..*3 EDN snapshot to kaj on fd.
fn sgtg2PutValueF(args: []Value) E!Value {
    if (args.len != 2) return api.err.throwf(.ArityException, "Wrong number of args ({d}) passed to: skal.native/sgtg2-put-value!", .{args.len});
    if (!args[0].is(.string) or !args[1].isFix()) return api.err.throwf(.IllegalArgumentException, "sgtg2-put-value! takes an EDN string and an fd", .{});
    const fd = args[1].fix();
    return if (sgtg2.global.putValueSnapshot(if (fd >= 0 and fd <= std.math.maxInt(i32)) @intCast(fd) else -1, api.str.bytesOf(args[0]))) .true else .false;
}

/// (skal.native/sgtg2-hand-off!): detach skal's own SGTG v2 surface, if
/// bound, before a foreground child gets KAJ_NATIVE_FD. True when it was.
fn sgtg2HandOffF(args: []Value) E!Value {
    if (args.len != 0) return api.err.throwf(.ArityException, "Wrong number of args ({d}) passed to: skal.native/sgtg2-hand-off!", .{args.len});
    return if (sgtg2.global.handOff()) .true else .false;
}

/// (skal.native/sgtg2-take-back! fd): after the foreground child, rebind
/// skal's surface, or detach whatever the child left bound on fd.
fn sgtg2TakeBackF(args: []Value) E!Value {
    if (args.len != 1) return api.err.throwf(.ArityException, "Wrong number of args ({d}) passed to: skal.native/sgtg2-take-back!", .{args.len});
    if (!args[0].isFix()) return api.err.throwf(.IllegalArgumentException, "sgtg2-take-back! takes an fd", .{});
    const fd = args[0].fix();
    return if (sgtg2.global.takeBack(if (fd >= 0 and fd <= std.math.maxInt(i32)) @intCast(fd) else -1)) .true else .false;
}

/// Defines the natives in the skal.native namespace.
pub fn register() !void {
    const native_ns = try api.ns.findOrCreateNs(try api.ns.intern(null, "skal.native"));
    _ = try api.ns.defNative(native_ns, "keymap-edn", try api.builtins.makeNative("skal.native/keymap-edn", keymapEdnF));
    _ = try api.ns.defNative(native_ns, "term-size", try api.builtins.makeNative("skal.native/term-size", termSizeF));
    _ = try api.ns.defNative(native_ns, "proc-info", try api.builtins.makeNative("skal.native/proc-info", procInfoF));
    _ = try api.ns.defNative(native_ns, "display-width", try api.builtins.makeNative("skal.native/display-width", displayWidthF));
    _ = try api.ns.defNative(native_ns, "cut", try api.builtins.makeNative("skal.native/cut", cutF));
    _ = try api.ns.defNative(native_ns, "sgtg2-active?", try api.builtins.makeNative("skal.native/sgtg2-active?", sgtg2ActiveF));
    _ = try api.ns.defNative(native_ns, "sgtg2-put-value!", try api.builtins.makeNative("skal.native/sgtg2-put-value!", sgtg2PutValueF));
    _ = try api.ns.defNative(native_ns, "sgtg2-hand-off!", try api.builtins.makeNative("skal.native/sgtg2-hand-off!", sgtg2HandOffF));
    _ = try api.ns.defNative(native_ns, "sgtg2-take-back!", try api.builtins.makeNative("skal.native/sgtg2-take-back!", sgtg2TakeBackF));
}

/// Every embedded skal namespace, for snabb.embed's libs.
pub const libs = blk: {
    var out: [embedded.libs.len]snabb.Lib = undefined;
    for (embedded.libs, 0..) |l, i| {
        out[i] = .{ .name = l.name, .src = l.src };
    }
    break :blk out;
};
