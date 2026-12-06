const std = @import("std");
const Io = std.Io;

pub fn main(init: std.process.Init) !void {
    const io = init.io;
    const file = try Io.Dir.cwd().openFile(io, "3input", .{});
    defer file.close(io);

    var read_buffer: [1024]u8 = undefined;
    var fr = file.reader(init.io, &read_buffer);
    var reader = &fr.interface;

    var arena = std.heap.ArenaAllocator.init(std.heap.page_allocator);
    defer arena.deinit();

    const allocator = arena.allocator();

    var height: usize = 0;
    var width: usize = undefined;

    var map = std.ArrayList(bool).empty;
    defer map.deinit(allocator);

    while (try reader.takeDelimiter('\n')) |line| {
        height += 1;
        width = 0;
        for (line) |c| {
            width += 1;
            try map.append(allocator, c == '#');
        }
    }

    std.debug.print("{} {}\n", .{width, height});

    // for (map.items[0..width]) |t| {
    //     const c: u8 = if (t) '#' else '.';
    //     std.debug.print("{c}", .{c});
    // }
    // std.debug.print("\n", .{});

    var square_count: usize = 0;
    for (0..(height-1)) |y| {
        for (0..(width-1)) |x| {
            const max_side = @min(height - y, width - x);

            for (2..max_side+1) |side| {
                // print_square(x, y, side, width, height);

                const top_left = y*width + x;
                const top_right = top_left + side - 1;
                const bottom_left = top_left + ((side - 1) * width);
                const bottom_right = bottom_left + (side - 1);
                if (map.items[top_left] and map.items[top_right] and
                        map.items[bottom_left] and map.items[bottom_right]) {
                    //std.debug.print("{} {} {}\n", .{x, y, side});
                    square_count += 1;
                }
            }
        }
    }

    std.debug.print("Part 1: {}\n", .{square_count});
}

fn print_square(start_x: usize, start_y: usize, side: usize, width: usize, height: usize) void {
    for (0..start_y) |_| {
        for (0..width) |_| {
            std.debug.print(".", .{});
        }
        std.debug.print("\n", .{});
    }

    for (0..side) |_| {
        for (0..start_x) |_| {
            std.debug.print(".", .{});
        }
        std.debug.print("*", .{});
        for (0..side-2) |_| {
            std.debug.print("*", .{}); // change to "." for empty sides
        }
        std.debug.print("*", .{});
        for (start_x+side..width) |_| {
            std.debug.print(".", .{});
        }
        std.debug.print("\n", .{});
    }

    for (start_y+side..height) |_| {
        for (0..width) |_| {
            std.debug.print(".", .{});
        }
        std.debug.print("\n", .{});
    }

    std.debug.print("\n", .{});
}

// fn print_slice(items: []const bool) void {
//     for (items) |t| {
//         const c: u8 = if (t) '#' else '.';
//         std.debug.print("{c}", .{c});
//     }
// }
