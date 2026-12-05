const std = @import("std");
const parseInt = std.fmt.parseInt;
const Io = std.Io;

const ButtonTag = enum {
    num, mul, div, replace, oct, bksp
};

const ButtonInt = usize;

const Button = union(ButtonTag) {
    num: ButtonInt,
    mul: ButtonInt,
    div: ButtonInt,
    replace: [2]ButtonInt,
    oct: void,
    bksp: void,
};

const NumSet = std.AutoHashMap(ButtonInt, void);

pub fn main(init: std.process.Init) !void {
    const io = init.io;
    const file = try Io.Dir.cwd().openFile(io, "5input", .{});
    defer file.close(io);

    var read_buffer: [1024]u8 = undefined;
    var fr = file.reader(init.io, &read_buffer);
    var reader = &fr.interface;

    var arena = std.heap.ArenaAllocator.init(std.heap.page_allocator);
    defer arena.deinit();

    const allocator = arena.allocator();

    var buttons = std.ArrayList(Button).empty;
    while (try reader.takeDelimiter('\n')) |line| {
        var it = std.mem.tokenizeAny(u8, line, "[] ");
        while (it.next()) |button_str| {
            std.debug.print("{s}\n", .{button_str});

            const parsed_button = switch (button_str.len) {
                1 => Button{ .num = try parseInt(ButtonInt, button_str, 10)},
                2 => blk: {
                    const val = try parseInt(ButtonInt, button_str[1..], 10);
                    if (button_str[0] == '*') {
                        break :blk Button{ .mul = val };
                    } else {
                        break :blk Button{ .div = val };
                    }
                },
                3 => Button.oct,
                else => blk: {
                    if (button_str[0] == 'b') { // bksp
                        break :blk Button.bksp;
                    } else {
                        const v1 = try parseInt(ButtonInt, button_str[0..1], 10);
                        const v2 = try parseInt(ButtonInt, button_str[3..], 10);
                        break :blk Button{ .replace = [_]ButtonInt{ v1, v2 } };
                    }
                },
            };
            try buttons.append(allocator, parsed_button);
        }
    }

    for (buttons.items) |b| {
        std.debug.print("{}\n", .{b});
    }

    std.debug.print("\n", .{});

    const num_set = try nums_with_buttons(3, buttons.items, allocator);
    var num_sum: ButtonInt = 0;
    var it = num_set.keyIterator();
    while (it.next()) |n| {
        std.debug.print("{}\n", .{n.*});
        num_sum += n.*;
    }
    std.debug.print("Part 1: {}\n", .{ num_sum });

    const num_set2 = try nums_with_buttons(16, buttons.items, allocator);
    var num_sum2: ButtonInt = 0;
    var it2 = num_set2.keyIterator();
    while (it2.next()) |n| {
        //std.debug.print("{}\n", .{n.*});
        num_sum2 += n.*;
    }
    std.debug.print("Part 2: {}\n", .{ num_sum2 });
}

fn nums_with_buttons(num_buttons: usize, buttons: []const Button, allocator: std.mem.Allocator) !NumSet {
    if (num_buttons == 0) {
        var num_set = NumSet.init(allocator);
        try num_set.put(0, {});
        return num_set;
    }

    const smaller_set = try nums_with_buttons(num_buttons - 1, buttons, allocator);
    var num_set = try smaller_set.clone();

    var it = smaller_set.keyIterator();
    while (it.next()) |np| {
        const n: usize = np.*;
        //std.debug.print("{}\n", .{n});
        for (buttons) |b| {
            const new_n = switch (b) {
                .num => |m| n*10 + m,
                .mul => |m| n*m,
                .div => |m| n/m,
                .replace => |ms| replace(n, ms),
                .oct => blk: {
                    var buffer: [10]u8 = undefined;
                    const s = buffer[0..std.fmt.printInt(&buffer, n, 8, .lower, .{})];
                    break :blk try parseInt(ButtonInt, s, 10);
                },
                .bksp => n / 10,
            };

            if (new_n < 10_000) {
                //std.debug.print("inserting {}\n", .{new_n});
                try num_set.put(new_n, {});
            }
        }
    }
    return num_set;
}

fn replace(n: ButtonInt, ms: [2]ButtonInt) ButtonInt {
    if (n < 10) {
        if (n == ms[0]) {
            return ms[1];
        }
        return n;
    }

    const recured = replace(n/10, ms);
    return recured * 10 + if (n % 10 == ms[0]) ms[1] else (n % 10);
}
