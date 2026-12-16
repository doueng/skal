const std = @import("std");

/// Builds skal as a single static native aarch64 binary (`build/skal`) by
/// embedding snabb's runtime (the `snabb` package, deps/snabb), adding direct
/// Zig natives (`skal.native`), embedding every `src/skal/*.clj` namespace,
/// and appending a pre-booted core image so startup takes ~1 ms.
/// sys, the posix wrappers, is virke's (github.com/doueng/virke), shared
/// with snabb, Tern and segel. build.zig.zon names both.
pub fn build(b: *std.Build) void {
    const target = b.standardTargetOptions(.{ .default_target = .{ .abi = .musl, .cpu_model = .native } });
    const optimize = b.standardOptimizeOption(.{ .preferred_optimize_mode = .safe });
    const home = b.graph.environ_map.get("HOME") orelse "/";
    const pcre2_dir = b.option([]const u8, "pcre2", "unpacked pcre2 source directory") orelse
        b.pathJoin(&.{ home, ".cache/snabb/src/pcre2-10.47" });
    const sqlite_dir = b.option([]const u8, "sqlite", "unpacked sqlite-autoconf source directory") orelse
        b.pathJoin(&.{ home, ".cache/snabb/src/sqlite-autoconf-3530400" });
    const zlib_dir = b.option([]const u8, "zlib", "unpacked zlib source directory") orelse
        b.pathJoin(&.{ home, ".cache/snabb/src/zlib-1.3.1" });
    const strip = b.option(bool, "strip", "strip debug info (default false)");
    // -Dprofile keeps symbols and frame pointers (perf, samply); -Dtracy
    // turns on snabb's Tracy zones (read, macroexpand, compile, GC)
    // through virke's trace module. docs/zig-perf-tooling.html in ~/guix.
    const prof = @import("virke").profileOption(b);
    const tracy = b.option(bool, "tracy", "Tracy zones (virke's trace module)") orelse false;

    // .tracy too, so snabb's virke is skal's and sys exists once.
    const snabb = b.dependency("snabb", .{ .target = target, .release = optimize != .debug, .pcre2 = pcre2_dir, .sqlite = sqlite_dir, .zlib = zlib_dir, .tracy = tracy }).module("snabb");
    const virke = b.dependency("virke", .{ .target = target, .optimize = optimize, .tracy = tracy });
    const virke_sgtg2 = b.dependency("virke_sgtg2", .{ .target = target, .optimize = optimize });
    const sys = virke.module("sys");
    const sgtg2 = virke_sgtg2.module("sgtg2");

    // Expose src/skal as an import root for @embedFile in native/main.zig.
    const skal_src_mod = b.createModule(.{
        .root_source_file = b.path("src/embedded.zig"),
        .target = target,
        .optimize = optimize,
    });

    const root_mod = b.createModule(.{
        .root_source_file = b.path("native/main.zig"),
        .target = target,
        .optimize = optimize,
        .link_libc = true,
        .stack_protector = false,
        .strip = if (prof) |p| p.strip else strip,
        .omit_frame_pointer = if (prof) |p| p.omit_frame_pointer else null,
        .imports = &.{
            .{ .name = "snabb", .module = snabb },
            .{ .name = "sys", .module = sys },
            .{ .name = "sgtg2", .module = sgtg2 },
            .{ .name = "embedded", .module = skal_src_mod },
        },
    });

    const exe = b.addExecutable(.{
        .name = "skal",
        .root_module = root_mod,
        .linkage = .static,
    });

    // The benchmarks (bench/main.zig): skal's parse, highlight, width and
    // /proc natives on snabb's release runtime: zig build bench, perf,
    // check-allocations and profile (virke's benchSteps); bench/baseline.json
    // is the gate's baseline. bench/bench.clj stays the whole-shell one.
    const snabb_rel = b.dependency("snabb", .{ .target = target, .release = true, .pcre2 = pcre2_dir, .sqlite = sqlite_dir, .zlib = zlib_dir, .tracy = tracy }).module("snabb");
    const bench_skal_src = b.createModule(.{ .root_source_file = b.path("src/embedded.zig"), .target = target, .optimize = .ReleaseSafe });
    const natives = b.createModule(.{
        .root_source_file = b.path("native/natives.zig"),
        .target = target,
        .optimize = .ReleaseSafe,
        .link_libc = true,
        .strip = false,
        .omit_frame_pointer = false,
        .imports = &.{
            .{ .name = "snabb", .module = snabb_rel },
            // snabb's own sys: one module, whatever mode snabb's virke has.
            .{ .name = "sys", .module = snabb_rel.import_table.get("sys").? },
            .{ .name = "sgtg2", .module = virke_sgtg2.module("sgtg2") },
            .{ .name = "embedded", .module = bench_skal_src },
        },
    });
    @import("virke").benchSteps(b, virke, .{
        .project = "skal",
        .root_source_file = b.path("bench/main.zig"),
        .target = target,
        .optimize = .ReleaseSafe,
        .link_libc = true,
        .imports = &.{ .{ .name = "snabb", .module = snabb_rel }, .{ .name = "natives", .module = natives } },
    });

    // deps/snabb and deps/virke until pinned packages are pushed.
    const test_step = b.step("test", "that skal reaches into no other project, and native/width.zig + native/sgtg2.zig tests");
    test_step.dependOn(@import("virke").guard(b, virke, &.{ "deps/snabb", "deps/virke" }));

    const sgtg2_tests = b.addTest(.{ .root_module = b.createModule(.{
        .root_source_file = b.path("native/sgtg2.zig"),
        .target = target,
        .optimize = optimize,
        .link_libc = true,
        .imports = &.{
            .{ .name = "sys", .module = sys },
            .{ .name = "sgtg2", .module = sgtg2 },
        },
    }) });
    test_step.dependOn(&b.addRunArtifact(sgtg2_tests).step);

    // native/width.zig's own tests run in zig build test.
    const width_tests = b.addTest(.{ .root_module = b.createModule(.{
        .root_source_file = b.path("native/width.zig"),
        .target = target,
        .optimize = optimize,
        .imports = &.{.{ .name = "embedded", .module = skal_src_mod }},
    }) });
    test_step.dependOn(&b.addRunArtifact(width_tests).step);

    // build/ghostty-probe (test/ghostty/probe.zig): Ghostty's widths and
    // screens through libghostty-vt, for the width table and tests. Needs
    // -Dghostty-vt=PREFIX, a libghostty-vt (guix build libghostty-vt).
    const probe_step = b.step("ghostty-probe", "build/ghostty-probe over libghostty-vt (-Dghostty-vt=PREFIX)");
    if (b.option([]const u8, "ghostty-vt", "libghostty-vt's prefix, for zig build ghostty-probe")) |gvt| {
        const probe_mod = b.createModule(.{
            .root_source_file = b.path("test/ghostty/probe.zig"),
            .target = target,
            .optimize = .ReleaseSafe,
            .link_libc = true,
        });
        probe_mod.addObjectFile(.{ .cwd_relative = b.pathJoin(&.{ gvt, "lib/libghostty-vt.a" }) });
        const probe = b.addExecutable(.{ .name = "ghostty-probe", .root_module = probe_mod, .linkage = .static });
        probe_step.dependOn(&b.addInstallArtifact(probe, .{ .dest_dir = .{ .override = .prefix } }).step);
    } else probe_step.dependOn(&b.addFail("zig build ghostty-probe needs -Dghostty-vt=PREFIX (guix build libghostty-vt)").step);

    if (b.option(bool, "image", "append pre-booted skal core image (default true)") orelse true) {
        const dump = b.addRunArtifact(exe);
        dump.addArg("--dump-image");
        const img = dump.addOutputFileArg("skal.img");
        const join = b.addSystemCommand(&.{ "sh", "-c", "cp \"$1\" \"$3\" && chmod u+w \"$3\" && truncate -s %65536 \"$3\" && cat \"$2\" >> \"$3\"", "_" });
        join.addArtifactArg(exe);
        join.addFileArg(img);
        const out = join.addOutputFileArg("skal");
        const install = b.addInstallFileWithDir(out, .prefix, "skal");
        b.getInstallStep().dependOn(&install.step);
    } else {
        const install = b.addInstallArtifact(exe, .{ .dest_dir = .{ .override = .prefix } });
        b.getInstallStep().dependOn(&install.step);
    }
}
