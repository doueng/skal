//! Native static binary entry point for skal embedded directly in snabb.
//!
//! Pre-loads all core skal namespaces into the appended core image at build
//! time (--dump-image) and exposes direct Zig natives in `skal.native`
//! (native/natives.zig) for /proc process inspection, terminal size ioctl,
//! embedded keymap.edn, and skal.width's display-width and cut.
const std = @import("std");
const snabb = @import("snabb");
const natives = @import("natives.zig");
const api = snabb.api;
const Value = api.value.Value;

// ---------------------------------------------------------------- Embed hooks

/// Hot startup namespaces pre-loaded into the static core image for ~1 ms
/// prompt and `-c` startup; all other skal namespaces stay embedded in
/// skal_libs (zero disk I/O) and load from memory on first use.
const preload_nss = [_][]const u8{
    "skal.state",
    "skal.width-table",
    "skal.width",
    "skal.term",
    "skal.screen",
    "skal.parse",
    "skal.prompt",
    "skal.editor",
    "skal.api",
    "skal.repl",
    "skal.main",
};

fn skalInit() anyerror!void {
    try natives.register();
    for (preload_nss) |name| {
        const n = api.ns.findNs(try api.ns.intern(null, name)) orelse continue;
        try api.rt.ensureLoaded(n);
    }
}

fn skalMain(args: []const [:0]const u8) anyerror!void {
    const main_ns = api.ns.findNs(try api.ns.intern(null, "skal.main")) orelse return error.MissingMain;
    try api.rt.ensureLoaded(main_ns);
    const v = api.ns.data(main_ns).mappings.get(try api.ns.intern(null, "-main")) orelse return error.MissingMain;
    const f = try api.eval.deref(v.as(api.value.Var));
    var stack_vals: [128]Value = undefined;
    const vals: []Value = if (args.len <= stack_vals.len)
        stack_vals[0..args.len]
    else
        try std.heap.page_allocator.alloc(Value, args.len);
    defer if (args.len > stack_vals.len) std.heap.page_allocator.free(vals);
    for (args, 0..) |a, i| vals[i] = try api.str.fromBytes(a);
    _ = try api.eval.call(f, vals);
}

pub fn main(init: std.process.Init.Minimal) !void {
    snabb.embed = .{
        .init = skalInit,
        .main = skalMain,
        .libs = &natives.libs,
    };
    return snabb.main(init);
}
