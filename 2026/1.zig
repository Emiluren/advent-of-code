const std = @import("std");
const Io = std.Io;

pub fn main(init: std.process.Init) !void {
    const io = init.io;
    const file = try Io.Dir.cwd().openFile(io, "1input", .{});
    defer file.close(io);

    var read_buffer: [1024]u8 = undefined;
    var fr = file.reader(init.io, &read_buffer);
    var reader = &fr.interface;

    var arena = std.heap.ArenaAllocator.init(std.heap.page_allocator);
    defer arena.deinit();

    const allocator = arena.allocator();

    var nums = std.hash_map.AutoHashMap(u16, u16).init(allocator);
    defer nums.deinit();

    while (try reader.takeDelimiter('\n')) |line| {
        const n = try std.fmt.parseInt(u16, line, 10);
        if (nums.getEntry(n)) |entry| {
            entry.value_ptr.* += 1;
        } else {
            try nums.put(n, 1);
        }
    }

    var num_list = std.ArrayList([2]u32).empty;
    defer num_list.deinit(allocator);

    var it = nums.iterator();
    while (it.next()) |kv| {
        const k = kv.key_ptr.*;
        const v = kv.value_ptr.*;

        try num_list.append(allocator, [_]u32{k, v});
    }

    std.mem.sort([2]u32, num_list.items, {}, greater_tuple);

    std.debug.print("{}, {}, {}\n", .{
        num_list.items[0][0],
        num_list.items[1][0],
        num_list.items[2][0]
    });
    const result1 =
        num_list.items[0][0] *
        num_list.items[1][0] *
        num_list.items[2][0];
    std.debug.print("Part 1: {}\n", .{result1});

    const len = num_list.items.len;
    const result2 =
        num_list.items[len - 1][0] *
        num_list.items[len - 2][0] *
        num_list.items[len - 3][0];
    std.debug.print("Part 2: {}\n", .{result2});
}

pub fn greater_tuple(_: void, a: [2]u32, b: [2]u32) bool {
    return a[1] > b[1];
}
