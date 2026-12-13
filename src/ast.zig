const std = @import("std");
const scanner = @import("scanner.zig");

pub const Span = struct {
    start: usize,
    end: usize,

    pub fn init(start: usize, end: usize) Span {
        return .{ .start = start, .end = end };
    }
};

pub const Expression = struct {
    span: Span,
    data: ExpressionData,

    pub fn init(data: ExpressionData, span: Span) @This() {
        return .{ .data = data, .span = span };
    }

    pub fn format(self: @This(), writer: *std.Io.Writer) std.Io.Writer.Error!void {
        try writer.print("{s}", .{@tagName(self.data)});
        switch (self.data) {
            .Declaration => |v| try writer.print(" \"{s}\"", .{v.left}),
            .Identifier => |v| try writer.print(" \"{s}\"", .{v}),
            .Integer => |v| try writer.print(" {d}", .{v}),
            .Float => |v| try writer.print(" {d}", .{v}),
            .String => |v| try writer.print(" \"{s}\"", .{v}),
            .Boolean => |v| try writer.print(" {}", .{v}),
            .Call => |call| {
                switch (call.function.data) {
                    .Identifier => |name| try writer.print(" of {s}", .{name}),
                    .Function => try writer.print(" of anonymous function", .{}),
                    else => {},
                }
            },
            .Access => |access| try writer.print(" of field {s}", .{access.right}),
            else => {},
        }
    }

    pub fn toJson(self: *const Expression, arena: std.mem.Allocator, writer: *std.Io.Writer) !void {
        const val = try self.toObj(arena);
        try val.write(writer, 0, true);
    }

    fn toObj(self: *const Expression, arena: std.mem.Allocator) std.mem.Allocator.Error!*const JsonValue {
        return try JsonValue.obj(arena, &.{
            .{ .key = "kind", .value = try JsonValue.create(arena, .{ .String = @tagName(self.data) }) },
            .{ .key = "start", .value = try JsonValue.create(arena, .{ .Int = @intCast(self.span.start) }) },
            .{ .key = "end", .value = try JsonValue.create(arena, .{ .Int = @intCast(self.span.end) }) },
            .{ .key = "value", .value = try self.toValue(arena) },
        });
    }

    fn toValue(self: *const Expression, arena: std.mem.Allocator) std.mem.Allocator.Error!*const JsonValue {
        return switch (self.data) {
            .String, .Identifier => |expr| try JsonValue.create(arena, .{ .String = expr }),
            .Integer => |expr| try JsonValue.create(arena, .{ .Int = expr }),
            .Float => |expr| try JsonValue.create(arena, .{ .Float = expr }),
            .Boolean => |expr| try JsonValue.create(arena, .{ .Bool = expr }),
            .Unit => try JsonValue.create(arena, .{ .String = "()" }),
            .Declaration => |expr| try JsonValue.obj(arena, &.{
                .{ .key = "name", .value = try JsonValue.create(arena, .{ .String = expr.left }) },
                .{ .key = "expr", .value = try expr.right.toObj(arena) },
            }),
            .Grouping => |expr| {
                var list = try arena.alloc(*const JsonValue, expr.len);
                for (expr, 0..) |e, i| list[i] = try e.toObj(arena);
                return try JsonValue.create(arena, .{ .Array = list });
            },
            .Unary => |expr| try JsonValue.obj(arena, &.{
                .{ .key = "operator", .value = try JsonValue.create(arena, .{ .String = expr.operator.toString() }) },
                .{ .key = "right", .value = try expr.right.toObj(arena) },
            }),
            .Postfix => |expr| try JsonValue.obj(arena, &.{
                .{ .key = "operator", .value = try JsonValue.create(arena, .{ .String = expr.operator.toString() }) },
                .{ .key = "left", .value = try expr.left.toObj(arena) },
            }),
            .Binary => |expr| try JsonValue.obj(arena, &.{
                .{ .key = "left", .value = try expr.left.toObj(arena) },
                .{ .key = "operator", .value = try JsonValue.create(arena, .{ .String = expr.operator.toString() }) },
                .{ .key = "right", .value = try expr.right.toObj(arena) },
            }),
            .Function => |expr| {
                var params = try arena.alloc(*const JsonValue, expr.params.len);
                for (expr.params, 0..) |param, i| {
                    params[i] =
                        switch (param) {
                            .Required => try JsonValue.create(arena, .{ .String = param.Required }),
                            .Default => |default| try JsonValue.obj(arena, &.{
                                .{ .key = "name", .value = try JsonValue.create(arena, .{ .String = default.name }) },
                                .{ .key = "default", .value = try default.value.toObj(arena) },
                            }),
                        };
                }
                return try JsonValue.obj(arena, &.{
                    .{ .key = "name", .value = if (expr.name) |name| try JsonValue.create(arena, .{ .String = name }) else try JsonValue.create(arena, .{ .Null = {} }) },
                    .{ .key = "params", .value = try JsonValue.create(arena, .{ .Array = params }) },
                    .{ .key = "body", .value = try expr.body.toObj(arena) },
                });
            },
            .Call => |expr| {
                var args = try arena.alloc(*const JsonValue, expr.args.len);
                for (expr.args, 0..) |arg, i| args[i] = try arg.toObj(arena);
                return try JsonValue.obj(arena, &.{
                    .{ .key = "function", .value = try expr.function.toObj(arena) },
                    .{ .key = "args", .value = try JsonValue.create(arena, .{ .Array = args }) },
                });
            },
            .List => |expr| {
                var list = try arena.alloc(*const JsonValue, expr.len);
                for (expr, 0..) |item, i| list[i] = try item.toObj(arena);
                return try JsonValue.create(arena, .{ .Array = list });
            },
            .Record => |expr| {
                var entries = try arena.alloc(*const JsonValue, expr.len);
                for (expr, 0..) |entry, i| {
                    entries[i] = try JsonValue.obj(arena, &.{
                        .{ .key = "key", .value = try JsonValue.create(arena, .{ .String = entry.key }) },
                        .{ .key = "value", .value = try entry.value.toObj(arena) },
                    });
                }
                return try JsonValue.create(arena, .{ .Array = entries });
            },
            .Match => |expr| {
                var arms = try arena.alloc(*const JsonValue, expr.arms.len);
                for (expr.arms, 0..) |arm, i| {
                    arms[i] = try JsonValue.obj(arena, &.{
                        .{ .key = "pattern", .value = try arm.pattern.toObj(arena) },
                        .{ .key = "expr", .value = try arm.expression.toObj(arena) },
                    });
                }
                return try JsonValue.obj(arena, &.{
                    .{ .key = "target", .value = try expr.target.toObj(arena) },
                    .{ .key = "arms", .value = try JsonValue.create(arena, .{ .Array = arms }) },
                });
            },
            .If => |expr| {
                var arms = try arena.alloc(*const JsonValue, expr.arms.len);
                for (expr.arms, 0..) |arm, i| {
                    arms[i] = try JsonValue.obj(arena, &.{
                        .{ .key = "condition", .value = try arm.condition.toObj(arena) },
                        .{ .key = "then", .value = try arm.then.toObj(arena) },
                    });
                }
                return try JsonValue.obj(arena, &.{
                    .{ .key = "arms", .value = try JsonValue.create(arena, .{ .Array = arms }) },
                    .{ .key = "else", .value = if (expr.alt) |alt| try alt.toObj(arena) else try JsonValue.create(arena, .{ .Null = {} }) },
                });
            },
            .Access => |expr| try JsonValue.obj(arena, &.{
                .{ .key = "left", .value = try expr.left.toObj(arena) },
                .{ .key = "right", .value = try JsonValue.create(arena, .{ .String = expr.right }) },
            }),
            .Option => |expr| {
                switch (expr) {
                    .Some => |e| return try JsonValue.obj(arena, &.{
                        .{ .key = "kind", .value = try JsonValue.create(arena, .{ .String = "Some" }) },
                        .{ .key = "value", .value = try e.toObj(arena) },
                    }),
                    .None => return try JsonValue.obj(arena, &.{
                        .{ .key = "kind", .value = try JsonValue.create(arena, .{ .String = "None" }) },
                        .{ .key = "value", .value = try JsonValue.create(arena, .{ .Null = {} }) },
                    }),
                }
            },
            .Result => |expr| {
                switch (expr) {
                    .Ok => |e| return try JsonValue.obj(arena, &.{
                        .{ .key = "kind", .value = try JsonValue.create(arena, .{ .String = "Ok" }) },
                        .{ .key = "value", .value = try e.toObj(arena) },
                    }),
                    .Err => |e| return try JsonValue.obj(arena, &.{
                        .{ .key = "kind", .value = try JsonValue.create(arena, .{ .String = "Err" }) },
                        .{ .key = "value", .value = try e.toObj(arena) },
                    }),
                }
            },
        };
    }
};

pub const ExpressionData = union(enum) {
    Declaration: Declaration,
    Grouping: Grouping,
    Identifier: []const u8,
    String: []const u8,
    Integer: i64,
    Float: f64,
    Boolean: bool,
    Unary: Unary,
    Binary: Binary,
    Postfix: Postfix,
    Function: Function,
    Call: Call,
    List: []const *const Expression,
    Record: []const RecordItem,
    Match: Match,
    If: If,
    Access: Access,
    Unit,
    Option: Option,
    Result: Result,
};

pub const Option = union(enum) {
    Some: *const Expression,
    None,
};

pub const Result = union(enum) {
    Ok: *const Expression,
    Err: *const Expression,
};

pub const Access = struct {
    left: *const Expression,
    right: []const u8,
};

pub const RecordItem = struct {
    key: []const u8,
    value: *const Expression,
};

pub const Declaration = struct {
    left: []const u8,
    right: *const Expression,
};

const Grouping = []const *const Expression;

const Binary = struct {
    operator: scanner.TokenType,
    left: *const Expression,
    right: *const Expression,
};

const Unary = struct {
    operator: scanner.TokenType,
    right: *const Expression,
};

const Postfix = struct {
    operator: scanner.TokenType,
    left: *const Expression,
};

pub const Function = struct {
    params: []const FunctionParam,
    body: *const Expression,
    name: ?[]const u8 = null,

    pub fn getParamTypes(self: Function, arena: std.mem.Allocator) ![]FunctionParamType {
        const out = try arena.alloc(FunctionParamType, self.params.len);
        for (self.params, 0..) |param, i| {
            out[i] = std.meta.activeTag(param);
        }
        return out;
    }
};

pub const FunctionParamType = enum {
    Required,
    Default,
};

pub const FunctionParam = union(FunctionParamType) {
    Required: []const u8,
    Default: FunctionParamDefault,
};

const FunctionParamDefault = struct {
    name: []const u8,
    value: *const Expression,
};

pub const Call = struct {
    function: *const Expression,
    args: []const *const Expression,
};

pub const Match = struct {
    target: *const Expression,
    arms: []const MatchArm,
};

pub const MatchArm = struct {
    pattern: *const Expression,
    expression: *const Expression,
};

pub const If = struct {
    arms: []const IfArm,
    alt: ?*const Expression,
};

pub const IfArm = struct {
    condition: *const Expression,
    then: *const Expression,
};

const JsonValue = union(enum) {
    const ObjEntry = struct {
        key: []const u8,
        value: *const JsonValue,
    };

    Obj: []const ObjEntry,
    Array: []const *const JsonValue,
    String: []const u8,
    Int: i64,
    Float: f64,
    Bool: bool,
    Null,

    fn create(arena: std.mem.Allocator, data: JsonValue) std.mem.Allocator.Error!*const JsonValue {
        const val = try arena.create(JsonValue);
        val.* = data;
        return val;
    }

    fn obj(arena: std.mem.Allocator, entries: []const ObjEntry) std.mem.Allocator.Error!*const JsonValue {
        const val = try arena.create(JsonValue);
        val.* = .{ .Obj = try arena.dupe(ObjEntry, entries) };
        return val;
    }

    fn write(self: JsonValue, writer: *std.Io.Writer, ident: usize, starts_new_line: bool) !void {
        const offset = if (starts_new_line) ident else 0;
        switch (self) {
            .Obj => |val| {
                try printWithIdent(writer, offset, "{{\n", .{});
                for (val, 0..) |entry, i| {
                    try printWithIdent(writer, ident + 1, "\"{s}\": ", .{entry.key});
                    try entry.value.write(writer, ident + 1, false);
                    if (i == val.len - 1) try writer.writeAll("\n") else try writer.writeAll(",\n");
                }
                try printWithIdent(writer, ident, "}}", .{});
            },
            .Array => |val| {
                if (val.len == 0) {
                    try printWithIdent(writer, offset, "[]", .{});
                    return;
                }
                try printWithIdent(writer, offset, "[\n", .{});
                for (val, 0..) |item, i| {
                    try item.write(writer, ident + 1, true);
                    if (i == val.len - 1) try writer.writeAll("\n") else try writer.writeAll(",\n");
                }
                try printWithIdent(writer, ident, "]", .{});
            },
            .String => |val| try printWithIdent(writer, offset, "\"{s}\"", .{val}),
            .Int => |val| try printWithIdent(writer, offset, "{d}", .{val}),
            .Float => |val| try printWithIdent(writer, offset, "{d}", .{val}),
            .Bool => |val| try printWithIdent(writer, offset, "{}", .{val}),
            .Null => try printWithIdent(writer, offset, "null", .{}),
        }
    }

    fn printWithIdent(writer: *std.Io.Writer, ident: usize, comptime fmt: []const u8, args: anytype) !void {
        for (0..ident * 2) |_| try writer.writeByte(' ');
        try writer.print(fmt, args);
    }
};
