//! skal's microbenchmarks: the work behind each keystroke and each command,
//! in process on snabb's runtime, on a P-core with counters and the heap's
//! allocations per op (virke's bench harness; docs/zig-perf-tooling.html in
//! ~/guix). bench/bench.clj stays the whole-shell benchmark against fish and
//! nu, with its budgets in bench/budgets.edn.
//!
//!   zig build bench [-- --filter parse --long]
//!   zig build perf                 the gate check.sh runs, vs bench/baseline.json
//!   zig build check-allocations    the cases that must not allocate
//!   zig build profile -- --filter highlight
//!
//! skal.width's budget: printable ASCII and a prompt seen before allocate
//! nothing, and check.sh holds width/ascii-60 under 1 us.
const std = @import("std");
const snabb = @import("snabb");
const bench = @import("bench");
const natives = @import("natives");
const width = natives.width;
const api = snabb.api;
const Value = api.value.Value;

/// Turns on the heap's allocation counters (heap.count_allocs).
pub const snabb_count_allocs = true;

var process_init: std.process.Init = undefined;

pub fn main(init: std.process.Init) !void {
    process_init = init;
    snabb.embed = .{ .init = natives.register, .main = run, .libs = &natives.libs };
    return snabb.main(init.minimal);
}

fn heapProbe() bench.Probe {
    return .{ .allocs = api.heap.alloc_count, .bytes = api.heap.alloc_total_bytes };
}

fn load(src: []const u8) !Value {
    return api.rt.loadString(src, .nil);
}

/// Calls a Clojure function of one or two arguments.
const Call = struct {
    f: Value,
    args: [2]Value = .{ .nil, .nil },
    n: usize = 1,
    fn op(c: *Call) !void {
        bench.keep(try api.eval.call(c.f, c.args[0..c.n]));
    }
};

fn call(src: []const u8, arg: []const u8) !Call {
    return .{ .f = try load(src), .args = .{ try api.str.fromBytes(arg), .nil } };
}

/// Pieces of the hard cases, as test/skal/width_test.clj draws them.
const pieces = [_][]const u8{
    "a", "Z", "1", "#", " ", "~", "λ", "é", "\u{301}", "\u{93E}", "日", "ｱ", "한", "\u{1100}", "\u{1161}", "\u{11A8}",
    "😀", "👍", "\u{1F3FB}", "\u{200D}", "❤", "\u{FE0F}", "\u{FE0E}", "\u{20E3}", "\u{1F1F8}", "\u{1F1EA}",
    "👨", "👩", "\u{915}", "\u{94D}", "\u{937}", "\u{AD}", "\u{200B}", "\u{FE00}", "©", "│", "…",
    "\t", "\n", "\u{85}", "\x7f", "\x1b[31m", "\x1b[1;36m", "\x1b[0m", "\x1b]133;A\x07", "\x1b]7;file://h/日\x1b\\",
    "\x1b[", "\x1b(B", "\x1b", "\u{E0067}", "\u{1F3F4}", "\u{10FFFD}", "\u{20000}",
};

/// Exits 1 unless the natives measure and cut random text of the hard
/// cases as skal.width's Clojure does (which width_test.clj holds to
/// Ghostty's widths).
fn agree(clj_width: Value, clj_cut: Value) !void {
    var prng = std.Random.DefaultPrng.init(398);
    const r = prng.random();
    var buf: [512]u8 = undefined;
    for (0..5000) |_| {
        var n: usize = 0;
        for (0..r.uintLessThan(usize, 24)) |_| {
            const p = pieces[r.uintLessThan(usize, pieces.len)];
            @memcpy(buf[n..][0..p.len], p);
            n += p.len;
        }
        const s = buf[0..n];
        const sv = try api.str.fromBytes(s);
        const want = (try api.eval.call(clj_width, @constCast(&[_]Value{sv}))).fix();
        const got: i64 = @intCast(width.displayWidth(s));
        const cols = Value.makeFix(r.uintLessThan(u32, 30));
        const want_cut = api.str.bytesOf(try api.eval.call(clj_cut, @constCast(&[_]Value{ sv, cols })));
        const got_cut = s[0..width.cutBytes(s, @intCast(cols.fix()))];
        if (want != got or !std.mem.eql(u8, want_cut, got_cut)) {
            std.debug.print("native/width.zig and skal.width disagree on {any}: width {d} vs {d}, cut {d} to {any} vs {any}\n", .{ s, got, want, cols.fix(), got_cut, want_cut });
            std.process.exit(1);
        }
    }
}

pub fn run(args: []const [:0]const u8) anyerror!void {
    _ = args;
    var h = try bench.Harness.init(process_init);
    h.probe = heapProbe;
    h.before_sample = api.gc.collectMajor;
    h.isolate = true;

    // natives.register ran first (snabb.embed.init), so skal.width binds
    // build/skal's natives, as it does there.
    _ = try load("(require 'skal.parse 'skal.highlight 'skal.width)");

    // A command line as typed: Enter parses it.
    const line = "ls -la src | grep -v test | sort -k5 -n > /tmp/out.txt && echo done; cat README.md | head -20 &";
    var parse = try call("(fn [s] (skal.parse/parse s))", line);
    // Allocation ceilings: today's counts, which are exact, plus a little.
    try h.run("parse/pipeline", .{ .max_allocs = 500, .bytes = line.len }, &parse, Call.op);

    // Every keystroke repaints the buffer's syntax colours.
    const clj = "(->> (ls) (filter #(> (:size %) 1000)) (map :name) (take 5))";
    var spans = try call("(fn [s] (skal.highlight/spans s 20))", clj);
    try h.run("highlight/spans-clj", .{ .max_allocs = 280, .bytes = clj.len }, &spans, Call.op);
    var spans_cmd = try call("(fn [s] (skal.highlight/spans s 20))", line);
    try h.run("highlight/spans-cmd", .{ .max_allocs = 80, .bytes = line.len }, &spans_cmd, Call.op);

    // The prompt and the editor measure text in columns.
    const wide = "λ ~/projects/skal  ✓ 日本語のテキスト and some ASCII after it";
    var wide_width = try call("(fn [s] (skal.width/display-width s))", wide);
    try h.run("width/display-unicode", .{ .max_allocs = 0, .bytes = wide.len }, &wide_width, Call.op);

    const display_width = try load("skal.width/display-width");
    const clj_width = try load("@#'skal.width/clj-width");
    const measure = try load("@#'skal.width/measure");
    const cut = try load("skal.width/cut");
    const clj_cut = try load("@#'skal.width/clj-cut");
    try agree(clj_width, clj_cut);
    const ascii = try load("(apply str (repeat 60 \"a\"))");
    // A prompt as skal draws it: cwd, git branch, the λ; and in colour.
    const lambda = try load(
        \\"engstrand@laptop ~/projects/skal (main) λ some more text here"
    );
    const coloured = try load(
        \\"\u001b[1;36m~/projects/skal\u001b[0m \u001b[35m(main)\u001b[0m λ "
    );
    const cjk = try load("(apply str (repeat 30 \"日\"))");
    const emoji = try load(
        \\"build 👍🏻 done 🇸🇪 👨‍👩‍👧 ❤️ 1️⃣ ok"
    );

    // build/skal: the natives (native/width.zig).
    var c: Call = .{ .f = display_width, .args = .{ ascii, .nil } };
    try h.run("width/ascii-60", .{ .max_allocs = 0, .bytes = 60 }, &c, Call.op);
    c = .{ .f = display_width, .args = .{ lambda, .nil } };
    try h.run("width/prompt-lambda-60", .{ .max_allocs = 0 }, &c, Call.op);
    c = .{ .f = display_width, .args = .{ coloured, .nil } };
    try h.run("width/prompt-coloured", .{ .max_allocs = 0 }, &c, Call.op);
    c = .{ .f = display_width, .args = .{ cjk, .nil } };
    try h.run("width/cjk-30", .{ .max_allocs = 0 }, &c, Call.op);
    c = .{ .f = display_width, .args = .{ emoji, .nil } };
    try h.run("width/emoji", .{ .max_allocs = 0 }, &c, Call.op);
    c = .{ .f = cut, .args = .{ ascii, Value.makeFix(80) }, .n = 2 };
    try h.run("width/cut-ascii-fits", .{ .max_allocs = 0 }, &c, Call.op);
    c = .{ .f = cut, .args = .{ lambda, Value.makeFix(40) }, .n = 2 };
    try h.run("width/cut-lambda-40", .{ .max_allocs = 1 }, &c, Call.op);

    // bb and snabb-bb: skal.width's Clojure, the cache in front of it.
    c = .{ .f = clj_width, .args = .{ ascii, .nil } };
    try h.run("clj-width/ascii-60", .{ .max_allocs = 0, .bytes = 60 }, &c, Call.op);
    c = .{ .f = clj_width, .args = .{ lambda, .nil } };
    try h.run("clj-width/prompt-lambda-60", .{ .max_allocs = 0 }, &c, Call.op);
    c = .{ .f = clj_width, .args = .{ coloured, .nil } };
    try h.run("clj-width/prompt-coloured", .{ .max_allocs = 0 }, &c, Call.op);
    // The first time a string is measured; after that it comes from the cache.
    c = .{ .f = measure, .args = .{ lambda, .nil } };
    try h.run("clj-width/measure-lambda-60", .{}, &c, Call.op);
    c = .{ .f = measure, .args = .{ cjk, .nil } };
    try h.run("clj-width/measure-cjk-30", .{}, &c, Call.op);
    c = .{ .f = measure, .args = .{ emoji, .nil } };
    try h.run("clj-width/measure-emoji", .{}, &c, Call.op);
    c = .{ .f = clj_cut, .args = .{ ascii, Value.makeFix(80) }, .n = 2 };
    try h.run("clj-width/cut-ascii-fits", .{ .max_allocs = 0 }, &c, Call.op);
    c = .{ .f = clj_cut, .args = .{ lambda, Value.makeFix(40) }, .n = 2 };
    try h.run("clj-width/cut-lambda-40", .{}, &c, Call.op);

    // ps reads /proc for each process: three files and a map.
    var pid_buf: [16]u8 = undefined;
    const pid = try std.fmt.bufPrint(&pid_buf, "{d}", .{std.os.linux.getpid()});
    var proc = try call("(fn [p] (skal.native/proc-info p))", pid);
    try h.run("native/proc-info-self", .{ .max_allocs = 10 }, &proc, Call.op);

    const code = try h.finish();
    h.deinit();
    std.process.exit(code);
}
