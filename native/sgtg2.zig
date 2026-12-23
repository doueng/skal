//! Native SGTG v2 GPU surface publisher & structured value bridge for Skal.
//!
//! Activates when `KAJ_NATIVE_FD` or `SGTG2_SOCKET` is set (unless `SKAL_VT=1`).
//! Writes native `TableDesc` + clipped column `TextSpan`s + prompt/overlay spans
//! directly into a triple-buffered sealed `memfd` slab, and publishes bounded
//! (<= 4 MiB) `*1..*3` structured value EDN snapshots to `kaj` via `native_value_put`.
const std = @import("std");
const linux = std.os.linux;
const sys = @import("sys");
const proto = @import("sgtg2");

pub const MAX_VALUE_BYTES: usize = 4 * 1024 * 1024;

pub const Client = struct {
    active: bool = false,
    probed: bool = false,
    via_kaj: bool = false,
    ctrl_fd: i32 = -1,
    slab_fd: i32 = -1,
    wake_fd: i32 = -1,
    input_fd: i32 = -1,
    slab: ?*proto.Sgtg2Slab = null,
    input_ring: ?*proto.InputRing = null,
    writer: proto.SlabWriter = undefined,
    surface_id: u64 = 0,
    req_seq: u64 = 1,
    /// Detached for a foreground child (handOff); takeBack rebinds.
    handed_off: bool = false,

    pub fn probe(self: *Client) bool {
        if (self.probed) return self.active;
        self.probed = true;
        if (sys.getenv("SKAL_VT")) |v| {
            if (std.mem.eql(u8, v, "1")) return false;
        }
        if (sys.getenv("KAJ_NATIVE_FD")) |fd_str| {
            const fd = std.fmt.parseInt(i32, fd_str, 10) catch return false;
            return self.attachSocket(fd, true);
        }
        if (sys.getenv("SGTG2_SOCKET")) |sock_path| {
            const sfd_rc = linux.socket(linux.AF.UNIX, linux.SOCK.STREAM | linux.SOCK.CLOEXEC, 0);
            if (@as(isize, @bitCast(sfd_rc)) < 0) return false;
            const sfd: i32 = @intCast(sfd_rc);
            var addr: linux.sockaddr.un = .{ .family = linux.AF.UNIX, .path = @splat(0) };
            if (sock_path.len >= addr.path.len) {
                _ = linux.close(sfd);
                return false;
            }
            @memcpy(addr.path[0..sock_path.len], sock_path);
            if (@as(isize, @bitCast(linux.connect(sfd, @ptrCast(&addr), @sizeOf(linux.sockaddr.un)))) < 0) {
                _ = linux.close(sfd);
                return false;
            }
            if (!self.attachSocket(sfd, false)) {
                _ = linux.close(sfd);
                return false;
            }
            return true;
        }
        return false;
    }

    fn attachSocket(self: *Client, ctrl_fd: i32, via_kaj: bool) bool {
        const slab_fd = proto.createSealedMemfd("skal-sgtg2", @sizeOf(proto.Sgtg2Slab)) catch return false;
        const wake_fd = proto.createWakeEventfd() catch {
            _ = linux.close(slab_fd);
            return false;
        };
        const input_fd = proto.createSealedMemfd("skal-sgtg2-in", @sizeOf(proto.InputRing)) catch {
            _ = linux.close(slab_fd);
            _ = linux.close(wake_fd);
            return false;
        };
        const slab = proto.mmapSlabReadWrite(slab_fd) catch {
            _ = linux.close(slab_fd);
            _ = linux.close(wake_fd);
            _ = linux.close(input_fd);
            return false;
        };
        const ring = proto.mmapInputRing(input_fd, true) catch {
            proto.munmapSlab(slab);
            _ = linux.close(slab_fd);
            _ = linux.close(wake_fd);
            _ = linux.close(input_fd);
            return false;
        };
        ring.* = .{};

        const pid: u64 = @intCast(@max(linux.getpid(), 1));
        const sid: u64 = 0x534B414C_00000000 | pid;
        self.writer = proto.SlabWriter.init(slab, sid);
        slab.hdr.caps = proto.CAP_GRID | proto.CAP_PROSE_SPANS | proto.CAP_TABLES;

        self.surface_id = sid;
        const op: proto.KajOp = if (via_kaj) .native_bind else .attach_surface;
        self.sendBind(ctrl_fd, op, slab_fd, wake_fd, input_fd) catch {
            proto.munmapInputRing(ring);
            proto.munmapSlab(slab);
            _ = linux.close(slab_fd);
            _ = linux.close(wake_fd);
            _ = linux.close(input_fd);
            return false;
        };
        self.req_seq += 1;

        self.ctrl_fd = ctrl_fd;
        self.slab_fd = slab_fd;
        self.wake_fd = wake_fd;
        self.input_fd = input_fd;
        self.slab = slab;
        self.input_ring = ring;
        self.via_kaj = via_kaj;
        self.active = true;
        return true;
    }

    fn sendBind(self: *Client, ctrl_fd: i32, op: proto.KajOp, slab_fd: i32, wake_fd: i32, input_fd: i32) !void {
        var payload: proto.AttachSurfacePayload = .{ .surface_id = self.surface_id, .wl_surface_id = 0, .flags = 1 };
        _ = std.fmt.bufPrint(&payload.tag, "sgtg2-skal-{d}", .{self.surface_id & 0xFFFFFFFF}) catch {};
        try proto.sendMsgWithFds(ctrl_fd, .{ .opcode = @intFromEnum(op), .req_id = self.req_seq }, std.mem.asBytes(&payload), &.{ slab_fd, wake_fd, input_fd });
    }

    fn sendDetach(self: *Client, ctrl_fd: i32) bool {
        proto.sendMsgWithFds(ctrl_fd, .{ .opcode = @intFromEnum(proto.KajOp.detach_surface), .req_id = self.req_seq }, &.{}, &.{}) catch return false;
        self.req_seq += 1;
        return true;
    }

    /// Before a foreground child gets KAJ_NATIVE_FD: when skal's own
    /// surface is bound in kaj, detach it so the child can bind its own.
    /// Never probes: a shell that never attached has nothing to hand off.
    pub fn handOff(self: *Client) bool {
        if (!self.active or !self.via_kaj or self.ctrl_fd < 0) return false;
        if (!self.sendDetach(self.ctrl_fd)) return false;
        self.active = false;
        self.handed_off = true;
        return true;
    }

    /// After the foreground child exits or stops: rebind skal's surface
    /// when handOff detached it, else detach whatever the child left bound
    /// on ctrl_fd (the shared KAJ_NATIVE_FD; -1 for none) so the pane is VT again.
    pub fn takeBack(self: *Client, ctrl_fd: i32) bool {
        if (self.handed_off) {
            self.handed_off = false;
            self.sendBind(self.ctrl_fd, .native_bind, self.slab_fd, self.wake_fd, self.input_fd) catch return false;
            self.req_seq += 1;
            self.active = true;
            return true;
        }
        if (ctrl_fd < 0) return false;
        return self.sendDetach(ctrl_fd);
    }

    pub fn isActive(self: *Client) bool {
        if (!self.probed) _ = self.probe();
        return self.active;
    }

    /// Publish a structured *1..*3 EDN value snapshot (capped at 4 MiB) to
    /// kaj on ctrl_fd (the shared KAJ_NATIVE_FD). Never probes or binds: a
    /// bound surface with no frames would blank a pane that draws as VT.
    pub fn putValueSnapshot(self: *Client, ctrl_fd: i32, edn_bytes: []const u8) bool {
        if (ctrl_fd < 0) return false;
        if (edn_bytes.len == 0 or edn_bytes.len > MAX_VALUE_BYTES) return false;
        proto.sendMsgWithFds(
            ctrl_fd,
            .{ .opcode = @intFromEnum(proto.KajOp.native_value_put), .req_id = self.req_seq },
            edn_bytes,
            &.{},
        ) catch return false;
        self.req_seq += 1;
        return true;
    }

    pub fn publishSpansAndTables(
        self: *Client,
        bg_rgba: u32,
        fg_rgba: u32,
        scroll_y_px: f32,
        spans_in: []const SpanInput,
        tables_in: []const proto.TableDesc,
    ) bool {
        if (!self.active or self.slab == null) return false;
        const slot = self.writer.beginFrame();
        writeFrame(slot, bg_rgba, fg_rgba, scroll_y_px, spans_in, tables_in);
        _ = self.writer.commitFrame();
        if (self.wake_fd >= 0) proto.signalWake(self.wake_fd);
        return true;
    }

    pub fn pollInput(self: *Client) ?proto.InputEvent {
        const ring = self.input_ring orelse return null;
        return ring.pop();
    }
};

pub const SpanInput = struct {
    x_px: f32,
    y_px: f32,
    clip_x: i16 = 0,
    clip_y: i16 = 0,
    clip_w: u16 = 0,
    clip_h: u16 = 0,
    font_px: u16 = 20,
    face_id: u8 = 0,
    layer: u8 = 0,
    flags: u8 = proto.SPAN_APPLY_SCROLL,
    fg_rgba: u32 = 0xFFE5E9F0,
    bg_rgba: u32 = 0,
    text: []const u8,
};

pub fn writeFrame(
    slot: *proto.FrameSlot,
    bg_rgba: u32,
    fg_rgba: u32,
    scroll_y_px: f32,
    spans_in: []const SpanInput,
    tables_in: []const proto.TableDesc,
) void {
    slot.meta.flags = proto.FLAG_READY | proto.FLAG_FOCUSED | proto.FLAG_OPAQUE | proto.FLAG_FULL_DAMAGE;
    slot.meta.bg_rgba = bg_rgba;
    slot.meta.fg_rgba = fg_rgba;
    slot.meta.scroll_y_px = scroll_y_px;

    var sp_n: u32 = 0;
    var u_off: u32 = 0;
    for (spans_in) |s| {
        if (sp_n >= proto.MAX_SPANS) break;
        if (u_off + s.text.len > proto.MAX_UTF8_BYTES) break;
        @memcpy(slot.utf8_arena[u_off .. u_off + s.text.len], s.text);
        slot.spans[sp_n] = .{
            .x_px = s.x_px,
            .y_px = s.y_px,
            .clip_x = s.clip_x,
            .clip_y = s.clip_y,
            .clip_w = s.clip_w,
            .clip_h = s.clip_h,
            .utf8_off = u_off,
            .utf8_len = @intCast(s.text.len),
            .font_px = s.font_px,
            .face_id = s.face_id,
            .layer = s.layer,
            .flags = s.flags,
            .fg_rgba = s.fg_rgba,
            .bg_rgba = s.bg_rgba,
        };
        u_off += @intCast(s.text.len);
        sp_n += 1;
    }
    slot.meta.span_count = sp_n;
    slot.meta.utf8_len = u_off;

    const tn: usize = @min(tables_in.len, proto.MAX_TABLES);
    for (0..tn) |i| slot.tables[i] = tables_in[i];
    slot.meta.table_count = @intCast(tn);
}

pub var global: Client = .{};

test "skal SGTG v2 writeFrame writes TableDesc and clipped column TextSpans" {
    const slot = try std.heap.page_allocator.create(proto.FrameSlot);
    defer std.heap.page_allocator.destroy(slot);
    slot.meta = .{};

    var tbl: proto.TableDesc = .{
        .table_id = 1,
        .x_px = 16,
        .y_px = 40,
        .w_px = 600,
        .h_px = 200,
        .row_h_px = 26,
        .header_h_px = 30,
        .col_count = 2,
        .vis_rows = 2,
        .selected_row = 0,
        .total_rows = 2,
    };
    tbl.col_x_px[0] = 240;
    tbl.col_x_px[1] = 600;

    const spans = [_]SpanInput{
        .{ .x_px = 20, .y_px = 62, .clip_x = 16, .clip_y = 40, .clip_w = 240, .clip_h = 30, .face_id = @intFromEnum(proto.FontFaceId.prose_bold), .layer = 1, .flags = 0, .text = "name" },
        .{ .x_px = 260, .y_px = 62, .clip_x = 256, .clip_y = 40, .clip_w = 360, .clip_h = 30, .face_id = @intFromEnum(proto.FontFaceId.prose_bold), .layer = 1, .flags = 0, .text = "size" },
    };
    writeFrame(slot, 0xFF141820, 0xFFE5E9F0, 0, &spans, &.{tbl});
    try std.testing.expectEqual(@as(u32, 2), slot.meta.span_count);
    try std.testing.expectEqual(@as(u32, 1), slot.meta.table_count);
    try std.testing.expectEqualStrings("name", proto.spanText(slot, &slot.meta, &slot.spans[0]).?);
    try std.testing.expectEqualStrings("size", proto.spanText(slot, &slot.meta, &slot.spans[1]).?);
    // Click on header col 1 -> sort trigger
    const hit = slot.tables[0].hitTest(300, 50).?;
    try std.testing.expect(hit.in_header);
    try std.testing.expectEqual(@as(u16, 1), hit.col);
}

fn expectOp(fd: i32, op: proto.KajOp, n_fds: usize) !void {
    var fds: [proto.MAX_CTRL_FDS]i32 = @splat(-1);
    const res = try proto.recvMsgWithFdsAlloc(fd, std.testing.allocator, 4096, &fds);
    defer std.testing.allocator.free(res.payload);
    for (0..res.fd_count) |k| _ = linux.close(fds[k]);
    try std.testing.expectEqual(@intFromEnum(op), res.hdr.opcode);
    try std.testing.expectEqual(n_fds, res.fd_count);
}

test "handOff detaches skal's surface over KAJ_NATIVE_FD and takeBack rebinds the same slab" {
    var sv: [2]i32 = .{ -1, -1 };
    try std.testing.expectEqual(@as(usize, 0), linux.socketpair(linux.AF.UNIX, linux.SOCK.STREAM | linux.SOCK.CLOEXEC, 0, &sv));
    defer _ = linux.close(sv[0]);
    defer _ = linux.close(sv[1]);

    var c: Client = .{ .probed = true };
    try std.testing.expect(c.attachSocket(sv[1], true));
    try expectOp(sv[0], .native_bind, 3);

    try std.testing.expect(c.handOff());
    try std.testing.expect(!c.active);
    try expectOp(sv[0], .detach_surface, 0);
    // A second handOff while the child runs sends nothing.
    try std.testing.expect(!c.handOff());

    try std.testing.expect(c.takeBack(sv[1]));
    try std.testing.expect(c.active);
    try expectOp(sv[0], .native_bind, 3);
    // The slab survived the hand-off: skal can still publish frames.
    try std.testing.expect(c.publishSpansAndTables(0, 0, 0, &.{}, &.{}));
}

test "putValueSnapshot reaches kaj from a shell that never bound a surface" {
    var sv: [2]i32 = .{ -1, -1 };
    try std.testing.expectEqual(@as(usize, 0), linux.socketpair(linux.AF.UNIX, linux.SOCK.STREAM | linux.SOCK.CLOEXEC, 0, &sv));
    defer _ = linux.close(sv[0]);
    defer _ = linux.close(sv[1]);

    var c: Client = .{};
    const edn = "{:version 1 :v1 42}";
    try std.testing.expect(c.putValueSnapshot(sv[1], edn));
    try std.testing.expect(!c.probed and !c.active);

    // The first message is the value: no native_bind came before it.
    var fds: [proto.MAX_CTRL_FDS]i32 = @splat(-1);
    var buf: [64]u8 = undefined;
    const res = try proto.recvMsgWithFds(sv[0], &buf, &fds);
    try std.testing.expectEqual(@intFromEnum(proto.KajOp.native_value_put), res.hdr.opcode);
    try std.testing.expectEqualStrings(edn, buf[0..res.payload_len]);

    try std.testing.expect(!c.putValueSnapshot(-1, edn));
}

test "takeBack without a hand-off detaches what the child left bound" {
    var sv: [2]i32 = .{ -1, -1 };
    try std.testing.expectEqual(@as(usize, 0), linux.socketpair(linux.AF.UNIX, linux.SOCK.STREAM | linux.SOCK.CLOEXEC, 0, &sv));
    defer _ = linux.close(sv[0]);
    defer _ = linux.close(sv[1]);

    var c: Client = .{ .probed = true };
    try std.testing.expect(!c.handOff());
    try std.testing.expect(c.takeBack(sv[1]));
    try expectOp(sv[0], .detach_surface, 0);
    try std.testing.expect(!c.takeBack(-1));
}
