const std = @import("std");
const object = @import("object.zig");

pub const Value = union(enum) {
    Float: f64,
    Int: i64,
    Bool: bool,
    Unit,
    Obj: *object.Obj,
    None,

    pub fn format(
        self: @This(),
        writer: *std.Io.Writer,
    ) std.Io.Writer.Error!void {
        switch (self) {
            .Float => |val| {
                if (val == @trunc(val)) {
                    try writer.print("{d:.1}", .{val});
                } else {
                    try writer.print("{d}", .{val});
                }
            },
            .Int => |val| try writer.print("{d}", .{val}),
            .Bool => |val| try writer.print("{}", .{val}),
            .Unit => try writer.print("()", .{}),
            .Obj => |val| try val.format(writer),
            .None => try writer.print("None", .{}),
        }
    }

    pub fn getType(self: @This()) []const u8 {
        return @tagName(self);
    }

    pub inline fn isObjType(self: @This(), expected_type: object.ObjType) bool {
        return self == .Obj and self.Obj.type == expected_type;
    }

    pub inline fn isObj(self: @This()) bool {
        return self == .Obj;
    }

    pub inline fn asObj(self: @This()) *object.Obj {
        return self.Obj;
    }

    pub fn hash(self: Value) u64 {
        return switch (self) {
            .Int => |val| std.hash.Wyhash.hash(0, std.mem.asBytes(&val)),
            .Float => |val| {
                const v = if (val == 0) 0 else val;
                return std.hash.Wyhash.hash(0, std.mem.asBytes(&v));
            },
            .Bool => |val| if (val) 1 else 0,
            .Unit, .None => 0,
            .Obj => |obj| {
                return switch (obj.type) {
                    .String => std.hash.Wyhash.hash(0, obj.asString().chars),
                    .Some => obj.asSome().value.hash(),
                    .List => {
                        var h = std.hash.Wyhash.init(0);
                        var it = obj.asList().iterator();
                        while (it.next()) |item| std.hash.autoHash(&h, item.value.hash());
                        return h.final();
                    },
                    .ListItem => obj.asListItem().value.hash(),
                    .Record => {
                        var h = std.hash.Wyhash.init(0);
                        for (obj.asRecord().fields) |val| std.hash.autoHash(&h, val.hash());
                        return h.final();
                    },
                    .Result => switch (obj.asResult().value) {
                        .Ok => |v| v.hash(),
                        .Err => |s| std.hash.Wyhash.hash(0, s.chars),
                    },
                    .Function, .NativeFn, .Closure, .Upvalue, .Array, .Table => {
                        const addr: usize = @intFromPtr(obj);
                        return std.hash.Wyhash.hash(0, std.mem.asBytes(&addr));
                    },
                };
            },
        };
    }
};

pub inline fn wrapObj(val: *object.Obj) Value {
    return Value{ .Obj = val };
}

pub inline fn wrapInt(val: i64) Value {
    return Value{ .Int = val };
}

pub inline fn wrapFloat(val: f64) Value {
    return Value{ .Float = val };
}

pub inline fn wrapBool(val: bool) Value {
    return Value{ .Bool = val };
}

pub inline fn valueUnit() Value {
    return .Unit;
}

pub inline fn valueNone() Value {
    return .None;
}

pub fn isFalsey(val: Value) bool {
    return val == .Bool and !val.Bool;
}

fn strEqual(a: *object.ObjString, b: *object.ObjString) bool {
    if (a == b) return true;
    if (a.interned and b.interned) return false;
    if (a.chars.len != b.chars.len) return false;
    if (a.hash_valid and b.hash_valid and a.hash != b.hash) return false;
    return std.mem.eql(u8, a.chars, b.chars);
}

fn listEqual(a: *object.ObjList, b: *object.ObjList) bool {
    var it_a = a.iterator();
    var it_b = b.iterator();
    while (true) {
        const first = it_a.next();
        const second = it_b.next();
        if (first == null and second == null) return true;
        if (first == null or second == null) return false;
        if (!isEqual(first.?.value, second.?.value)) return false;
    }
}

fn recordEqual(a: *object.ObjRecord, b: *object.ObjRecord) bool {
    if (a.fields.len != b.fields.len) return false;
    for (0..a.fields.len) |i| if (!isEqual(a.fields[i], b.fields[i])) return false;
    return true;
}

fn objectEqual(a: *object.Obj, b: *object.Obj) bool {
    return switch (a.type) {
        .String => strEqual(a.asString(), b.asString()),
        .Some => isEqual(a.asSome().value, b.asSome().value),
        .List => listEqual(a.asList(), b.asList()),
        .ListItem => isEqual(a.asListItem().value, b.asListItem().value),
        .Record => recordEqual(a.asRecord(), b.asRecord()),
        .Result => switch (a.asResult().value) {
            .Ok => |v| isEqual(v, b.asResult().value.Ok),
            .Err => |s| strEqual(s, b.asResult().value.Err),
        },
        .Function, .NativeFn, .Closure, .Upvalue, .Array, .Table => a == b,
    };
}

pub fn isEqual(a: Value, b: Value) bool {
    if (std.meta.activeTag(a) != std.meta.activeTag(b)) return false;
    return switch (a) {
        .Int => a.Int == b.Int,
        .Float => a.Float == b.Float,
        .Bool => a.Bool == b.Bool,
        .Unit, .None => true,
        .Obj => |obj| objectEqual(obj, b.asObj()),
    };
}

const testing = std.testing;

fn expectHashConsistent(a: Value, b: Value) !void {
    try testing.expect(isEqual(a, b));
    try testing.expectEqual(a.hash(), b.hash());
}

test "hash: ints are deterministic and consistent with isEqual" {
    try expectHashConsistent(wrapInt(42), wrapInt(42));
    try expectHashConsistent(wrapInt(0), wrapInt(0));
    try expectHashConsistent(wrapInt(-7), wrapInt(-7));
    try expectHashConsistent(wrapInt(std.math.maxInt(i64)), wrapInt(std.math.maxInt(i64)));
    try expectHashConsistent(wrapInt(std.math.minInt(i64)), wrapInt(std.math.minInt(i64)));
}

test "hash: different ints hash differently" {
    try testing.expect(wrapInt(0).hash() != wrapInt(1).hash());
    try testing.expect(wrapInt(1).hash() != wrapInt(-1).hash());
    try testing.expect(wrapInt(1).hash() != wrapInt(2).hash());
}

test "hash: ints do not cluster" {
    var seen = std.AutoHashMap(u64, void).init(testing.allocator);
    defer seen.deinit();

    const n: i64 = 10_000;
    var i: i64 = 0;
    while (i < n) : (i += 1) try seen.put(wrapInt(i).hash(), {});

    try testing.expectEqual(@as(usize, @intCast(n)), @as(usize, seen.count()));
}

test "hash: floats are deterministic and consistent with isEqual" {
    try expectHashConsistent(wrapFloat(1.5), wrapFloat(1.5));
    try expectHashConsistent(wrapFloat(-3.25), wrapFloat(-3.25));
    try expectHashConsistent(wrapFloat(1e300), wrapFloat(1e300));
    try expectHashConsistent(wrapFloat(std.math.inf(f64)), wrapFloat(std.math.inf(f64)));
}

test "hash: 0.0 and -0.0 hash identically (they are isEqual)" {
    const pos = wrapFloat(0.0);
    const neg = wrapFloat(-0.0);
    try expectHashConsistent(pos, neg);
}

test "hash: different floats hash differently" {
    try testing.expect(wrapFloat(1.0).hash() != wrapFloat(2.0).hash());
    try testing.expect(wrapFloat(0.5).hash() != wrapFloat(-0.5).hash());
    try testing.expect(wrapFloat(std.math.inf(f64)).hash() != wrapFloat(-std.math.inf(f64)).hash());
}

test "hash: bools" {
    try expectHashConsistent(wrapBool(true), wrapBool(true));
    try expectHashConsistent(wrapBool(false), wrapBool(false));
    try testing.expect(wrapBool(true).hash() != wrapBool(false).hash());
    try testing.expectEqual(@as(u64, 0), wrapBool(false).hash());
    try testing.expectEqual(@as(u64, 1), wrapBool(true).hash());
}

test "hash: unit and none" {
    try expectHashConsistent(valueUnit(), valueUnit());
    try expectHashConsistent(valueNone(), valueNone());
    try testing.expect(!isEqual(valueUnit(), valueNone()));
}

test "hash: values of different types are not equal even if numerically alike" {
    try testing.expect(!isEqual(wrapInt(1), wrapFloat(1.0)));
    try testing.expect(!isEqual(wrapInt(1), wrapBool(true)));
    try testing.expect(!isEqual(wrapInt(0), wrapBool(false)));
    try testing.expect(!isEqual(valueNone(), wrapBool(false)));
}
