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
const std = @import("std");
const snabb = @import("snabb");
const bench = @import("bench");
const natives = @import("natives");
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

/// Calls a Clojure function of one argument.
const Call = struct {
    f: Value,
    arg: Value,
    fn op(c: *Call) !void {
        bench.keep(try api.eval.call(c.f, &.{c.arg}));
    }
};

fn call(src: []const u8, arg: []const u8) !Call {
    return .{ .f = try api.rt.loadString(src, .nil), .arg = try api.str.fromBytes(arg) };
}

pub fn run(args: []const [:0]const u8) anyerror!void {
    _ = args;
    var h = try bench.Harness.init(process_init);
    h.probe = heapProbe;
    h.before_sample = api.gc.collectMajor;
    h.isolate = true;

    _ = try api.rt.loadString("(require 'skal.parse 'skal.highlight 'skal.width)", .nil);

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
    var width = try call("(fn [s] (skal.width/display-width s))", wide);
    try h.run("width/display-unicode", .{ .max_allocs = 30, .bytes = wide.len }, &width, Call.op);

    // ps reads /proc for each process: three files and a map.
    var pid_buf: [16]u8 = undefined;
    const pid = try std.fmt.bufPrint(&pid_buf, "{d}", .{std.os.linux.getpid()});
    var proc = try call("(fn [p] (skal.native/proc-info p))", pid);
    try h.run("native/proc-info-self", .{ .max_allocs = 10 }, &proc, Call.op);

    const code = try h.finish();
    h.deinit();
    std.process.exit(code);
}
