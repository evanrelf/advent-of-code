//usr/bin/env zig run "$0" -- "$@"; exit

const std = @import("std");

pub fn main() !void {
    var pointing_at: i16 = 50;
    var zero_count: i16 = 0;

    // std.debug.print("\tp={}\tz={}\n", .{ pointing_at, zero_count });

    var stdin_buffer: [1024]u8 = undefined;
    var stdin_reader = std.fs.File.stdin().reader(&stdin_buffer);
    const stdin = &stdin_reader.interface;

    while (try stdin.takeDelimiter('\n')) |line| {
        const direction = line[0];
        const distance = try std.fmt.parseInt(i16, line[1..], 10);

        switch (direction) {
            'L' => {
                if (pointing_at == 0) {
                    zero_count -= 1;
                }
                zero_count += @divTrunc((100 - pointing_at) + distance, 100);
                pointing_at = @mod(pointing_at - distance, 100);
            },
            'R' => {
                zero_count += @divTrunc(pointing_at + distance, 100);
                pointing_at = @mod(pointing_at + distance, 100);
            },
            else => unreachable,
        }

        // std.debug.print("{s}\tp={}\tz={}\n", .{ line, pointing_at, zero_count });
    }

    var stdout_buffer: [1024]u8 = undefined;
    var stdout_writer = std.fs.File.stdout().writer(&stdout_buffer);
    const stdout = &stdout_writer.interface;
    try stdout.print("{}\n", .{zero_count});
    try stdout.flush();
}
