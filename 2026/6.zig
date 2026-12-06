const std = @import("std");
const ArrayList = std.ArrayList;
const HashMap = std.hash_map.AutoHashMap;
const Io = std.Io;

const NumMap = HashMap(usize, ArrayList(usize));

pub fn main(init: std.process.Init) !void {
    const io = init.io;
    const file = try Io.Dir.cwd().openFile(io, "6input", .{});
    defer file.close(io);

    var read_buffer: [1024]u8 = undefined;
    var fr = file.reader(init.io, &read_buffer);
    var reader = &fr.interface;

    var arena = std.heap.ArenaAllocator.init(std.heap.page_allocator);
    defer arena.deinit();

    const allocator = arena.allocator();

    var nums = NumMap.init(allocator);
    defer nums.deinit();

    while (try reader.takeDelimiter('\n')) |line| {
        var it = std.mem.splitScalar(u8, line, '-');
        const n = try std.fmt.parseInt(usize, it.first(), 10);

        var it2 = std.mem.splitScalar(u8, it.rest(), ',');
        while (it2.next()) |m_str| {
            const m = try std.fmt.parseInt(usize, m_str, 10);
            try add_edge(&nums, n, m);
        }
    }

    var corners = ArrayList(usize).empty;
    {
        var it = nums.iterator();
        while (it.next()) |entry| {
            const others = entry.value_ptr.items;
            std.debug.print("{}: {any}\n", .{entry.key_ptr.*, others});
            if (others.len == 2) {
                try corners.append(allocator, entry.key_ptr.*);
            }
        }
    }

    std.debug.print("corners: {any}\n", .{corners.items});

    // Free arrays
    {
        var it = nums.iterator();
        while (it.next()) |entry| {
            entry.value_ptr.deinit(allocator);
        }
    }
}

fn add_edge(nums: *NumMap, n: usize, m: usize) !void {
    try add_edge_one_way(nums, n, m);
    try add_edge_one_way(nums, m, n);
}

fn add_edge_one_way(nums: *NumMap, n: usize, m: usize) !void {
    if (nums.getPtr(n)) |others| {
        try others.append(nums.allocator, m);
    } else {
        var others = ArrayList(usize).empty;
        try others.append(nums.allocator, m);
        try nums.put(n, others);
    }
}
