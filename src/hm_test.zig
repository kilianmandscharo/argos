const std = @import("std");
const test_utils = @import("test_utils.zig");
const parser = @import("parser.zig");
const hm = @import("hm.zig");
const vm = @import("vm.zig");

fn expectType(expected_t: *const hm.Type, actual_t: *const hm.Type) !void {
    const expected = expected_t.prune();
    const actual = actual_t.prune();

    try std.testing.expectEqual(std.meta.activeTag(expected.*), std.meta.activeTag(actual.*));

    switch (expected.*) {
        .Var => |v| {
            try std.testing.expectEqual(v.classes, actual.Var.classes);
            if (v.link) |link| {
                try expectType(link, actual.Var.link.?);
            } else {
                try std.testing.expectEqual(actual.Var.link, null);
            }
        },
        .Const => |con| try std.testing.expectEqual(con, actual.Const),
        .Func => |f| {
            try std.testing.expectEqual(f.from.len, actual.Func.from.len);
            for (0..f.from.len) |i| {
                try expectType(f.from[i], actual.Func.from[i]);
            }
            try expectType(f.to, actual.Func.to);
        },
        .Record => |r| {
            try std.testing.expectEqual(r.len, actual.Record.len);
            for (0..r.len) |i| {
                try std.testing.expectEqualStrings(r[i].key, actual.Record[i].key);
                try expectType(r[i].value, actual.Record[i].value);
            }
        },
        .List => |l| try expectType(l, actual.List),
        .Array => |a| {
            try expectType(a, actual.Array);
        },
        .Table => |t| {
            try expectType(t.key, actual.Table.key);
            try expectType(t.value, actual.Table.value);
        },
        .Option => |o| try expectType(o, actual.Option),
        .Result => |r| try expectType(r, actual.Result),
    }
}

fn createVar(arena: std.mem.Allocator, classes: std.EnumSet(hm.Class)) !*hm.Var {
    const v = try arena.create(hm.Var);
    v.* = .{ .id = 0, .link = null, .classes = classes };
    return v;
}

fn varType(arena: std.mem.Allocator, classes: std.EnumSet(hm.Class)) !*hm.Type {
    const v = try arena.create(hm.Var);
    v.* = .{ .id = 0, .link = null, .classes = classes };
    const t = try arena.create(hm.Type);
    t.* = .{ .Var = v };
    return t;
}

fn funcType(arena: std.mem.Allocator, params: []const *const hm.Type, ret: *const hm.Type) !*const hm.Type {
    const f = try arena.create(hm.Func);
    f.* = .{ .from = try arena.dupe(*const hm.Type, params), .to = ret };
    const t = try arena.create(hm.Type);
    t.* = .{ .Func = f };
    return t;
}

fn listType(arena: std.mem.Allocator, l_type: *const hm.Type) !*const hm.Type {
    const t = try arena.create(hm.Type);
    t.* = .{ .List = l_type };
    return t;
}

fn optionType(arena: std.mem.Allocator, o_type: *const hm.Type) !*const hm.Type {
    const t = try arena.create(hm.Type);
    t.* = .{ .Option = o_type };
    return t;
}

fn resultType(arena: std.mem.Allocator, r_type: *const hm.Type) !*const hm.Type {
    const t = try arena.create(hm.Type);
    t.* = .{ .Result = r_type };
    return t;
}

fn recordType(arena: std.mem.Allocator, entries: []const hm.RecordEntry) !*const hm.Type {
    const t = try arena.create(hm.Type);
    t.* = .{ .Record = entries };
    return t;
}

fn unarySame(arena: std.mem.Allocator, classes: std.EnumSet(hm.Class)) !*const hm.Type {
    const v = try varType(arena, classes);
    return funcType(arena, &.{v}, v);
}

fn binarySame(arena: std.mem.Allocator, classes: std.EnumSet(hm.Class)) !*const hm.Type {
    const v = try varType(arena, classes);
    return funcType(arena, &.{ v, v }, v);
}

fn binaryTo(arena: std.mem.Allocator, classes: std.EnumSet(hm.Class), ret: *const hm.Type) !*const hm.Type {
    const v = try varType(arena, classes);
    return funcType(arena, &.{ v, v }, ret);
}

const TypeCheckerTestCase = struct {
    description: []const u8,
    source: []const u8,
    expected: ?*const hm.Type = null,
    expected_error: ?anyerror = null,
};

const runTypeCheckerTest = struct {
    fn runTest(test_case: TypeCheckerTestCase) anyerror!void {
        var arena = std.heap.ArenaAllocator.init(std.heap.page_allocator);
        defer arena.deinit();

        var script_context = vm.ScriptContext{
            .file_name = "hm_test",
            .source = test_case.source,
            .lines = .empty,
            .static_arena = arena.allocator(),
        };

        const ast = try parser.createAst(arena.allocator(), &script_context);
        var checker = hm.TypeChecker.init(arena.allocator(), &script_context);
        defer checker.deinit();
        const result = checker.checkTypes(ast);
        if (test_case.expected_error) |err| {
            try std.testing.expectError(err, result);
        } else {
            const unwrapped = try result;
            try expectType(test_case.expected.?, unwrapped.root.Func.to);
        }
    }
}.runTest;

test "type checker" {
    var arena = std.heap.ArenaAllocator.init(std.heap.page_allocator);
    defer arena.deinit();

    const alloc = arena.allocator();
    const c = hm.TypeChecker.c;

    const unary_test_cases = [_]TypeCheckerTestCase{
        .{ .description = "minus integer", .source = "-5", .expected = c(.Integer) },
        .{ .description = "minus float", .source = "-5.6", .expected = c(.Float) },
        .{ .description = "minus invalid type", .source = "-true", .expected_error = error.MissingInstance },
        .{ .description = "minus constrain", .source = "(x) -> -x", .expected = try unarySame(alloc, .initMany(&.{.Num})) },

        .{ .description = "bang", .source = "!true", .expected = c(.Boolean) },
        .{ .description = "bang invalid", .source = "!5", .expected_error = error.CantUnify },

        .{ .description = "tilde", .source = "~5", .expected = c(.Integer) },
        .{ .description = "tilde invalid", .source = "~1.2", .expected_error = error.CantUnify },
    };

    const binary_test_cases = [_]TypeCheckerTestCase{
        .{ .description = "plus integer", .source = "1 + 1", .expected = c(.Integer) },
        .{ .description = "plus float", .source = "1.0 + 1.0", .expected = c(.Float) },
        .{ .description = "plus string", .source = "\"foo\" + \"bar\"", .expected = c(.String) },
        .{ .description = "plus invalid", .source = "1 + 1.2", .expected_error = error.CantUnify },
        .{ .description = "plus constrain", .source = "(a, b) -> a + b", .expected = try binarySame(alloc, .initMany(&.{.Plus})) },

        .{ .description = "minus integer", .source = "1 - 1", .expected = c(.Integer) },
        .{ .description = "minus float", .source = "1.0 - 1.0", .expected = c(.Float) },
        .{ .description = "minus mismatch", .source = "1 - 1.2", .expected_error = error.CantUnify },
        .{ .description = "minus invalid type", .source = "\"a\" - \"b\"", .expected_error = error.MissingInstance },
        .{ .description = "minus constrain", .source = "(a, b) -> a - b", .expected = try binarySame(alloc, .initMany(&.{.Num})) },

        .{ .description = "multiply integer", .source = "2 * 3", .expected = c(.Integer) },
        .{ .description = "multiply float", .source = "2.0 * 3.0", .expected = c(.Float) },
        .{ .description = "multiply mismatch", .source = "2 * 3.0", .expected_error = error.CantUnify },
        .{ .description = "multiply invalid type", .source = "true * false", .expected_error = error.MissingInstance },
        .{ .description = "multiply constrain", .source = "(a, b) -> a * b", .expected = try binarySame(alloc, .initMany(&.{.Num})) },

        .{ .description = "divide integer", .source = "6 / 3", .expected = c(.Integer) },
        .{ .description = "divide float", .source = "6.0 / 3.0", .expected = c(.Float) },
        .{ .description = "divide mismatch", .source = "6 / 3.0", .expected_error = error.CantUnify },
        .{ .description = "divide invalid type", .source = "\"a\" / \"b\"", .expected_error = error.MissingInstance },
        .{ .description = "divide constrain", .source = "(a, b) -> a / b", .expected = try binarySame(alloc, .initMany(&.{.Num})) },

        .{ .description = "modulo integer", .source = "7 % 3", .expected = c(.Integer) },
        .{ .description = "modulo float", .source = "7.0 % 3.0", .expected = c(.Float) }, // drop if % is integer-only
        .{ .description = "modulo mismatch", .source = "7 % 3.0", .expected_error = error.CantUnify },
        .{ .description = "modulo invalid type", .source = "\"a\" % \"b\"", .expected_error = error.MissingInstance },
        .{ .description = "modulo constrain", .source = "(a, b) -> a % b", .expected = try binarySame(alloc, .initMany(&.{.Num})) },

        .{ .description = "eq integer", .source = "1 == 1", .expected = c(.Boolean) },
        .{ .description = "eq float", .source = "1.0 == 1.0", .expected = c(.Boolean) },
        .{ .description = "eq string", .source = "\"a\" == \"a\"", .expected = c(.Boolean) },
        .{ .description = "eq boolean", .source = "true == false", .expected = c(.Boolean) },
        .{ .description = "eq mismatch", .source = "1 == \"a\"", .expected_error = error.CantUnify },
        .{ .description = "eq constrain", .source = "(a, b) -> a == b", .expected = try binaryTo(alloc, .initMany(&.{}), c(.Boolean)) },

        .{ .description = "not eq integer", .source = "1 != 2", .expected = c(.Boolean) },
        .{ .description = "not eq string", .source = "\"a\" != \"b\"", .expected = c(.Boolean) },
        .{ .description = "not eq boolean", .source = "true != false", .expected = c(.Boolean) },
        .{ .description = "not eq mismatch", .source = "1 != true", .expected_error = error.CantUnify },
        .{ .description = "not eq constrain", .source = "(a, b) -> a != b", .expected = try binaryTo(alloc, .initMany(&.{}), c(.Boolean)) },

        .{ .description = "gt integer", .source = "2 > 1", .expected = c(.Boolean) },
        .{ .description = "gt float", .source = "2.0 > 1.0", .expected = c(.Boolean) },
        .{ .description = "gt mismatch", .source = "2 > 1.0", .expected_error = error.CantUnify },
        .{ .description = "gt constrain", .source = "(a, b) -> a > b", .expected = try binaryTo(alloc, .initMany(&.{.Ord}), c(.Boolean)) },

        .{ .description = "gt or eq integer", .source = "2 >= 1", .expected = c(.Boolean) },
        .{ .description = "gt or eq float", .source = "2.0 >= 1.0", .expected = c(.Boolean) },
        .{ .description = "gt or eq mismatch", .source = "2 >= 1.0", .expected_error = error.CantUnify },
        .{ .description = "gt or eq constrain", .source = "(a, b) -> a >= b", .expected = try binaryTo(alloc, .initMany(&.{.Ord}), c(.Boolean)) },

        .{ .description = "lt integer", .source = "1 < 2", .expected = c(.Boolean) },
        .{ .description = "lt float", .source = "1.0 < 2.0", .expected = c(.Boolean) },
        .{ .description = "lt mismatch", .source = "1 < 2.0", .expected_error = error.CantUnify },
        .{ .description = "lt constrain", .source = "(a, b) -> a < b", .expected = try binaryTo(alloc, .initMany(&.{.Ord}), c(.Boolean)) },

        .{ .description = "lt or eq integer", .source = "1 <= 2", .expected = c(.Boolean) },
        .{ .description = "lt or eq float", .source = "1.0 <= 2.0", .expected = c(.Boolean) },
        .{ .description = "lt or eq mismatch", .source = "1 <= 2.0", .expected_error = error.CantUnify },
        .{ .description = "lt or eq constrain", .source = "(a, b) -> a <= b", .expected = try binaryTo(alloc, .initMany(&.{.Ord}), c(.Boolean)) },

        .{ .description = "and booleans", .source = "true and false", .expected = c(.Boolean) },
        .{ .description = "and left invalid", .source = "1 and true", .expected_error = error.CantUnify },
        .{ .description = "and right invalid", .source = "true and 1", .expected_error = error.CantUnify },
        .{ .description = "and pins parameters", .source = "(a, b) -> a and b", .expected = try funcType(alloc, &.{ c(.Boolean), c(.Boolean) }, c(.Boolean)) },

        .{ .description = "or booleans", .source = "true or false", .expected = c(.Boolean) },
        .{ .description = "or left invalid", .source = "1 or true", .expected_error = error.CantUnify },
        .{ .description = "or right invalid", .source = "true or 1", .expected_error = error.CantUnify },
        .{ .description = "or pins parameters", .source = "(a, b) -> a or b", .expected = try funcType(alloc, &.{ c(.Boolean), c(.Boolean) }, c(.Boolean)) },

        .{ .description = "bit and", .source = "6 & 3", .expected = c(.Integer) },
        .{ .description = "bit and float", .source = "6.0 & 3.0", .expected_error = error.CantUnify },
        .{ .description = "bit and mismatch", .source = "6 & true", .expected_error = error.CantUnify },
        .{ .description = "bit and pins parameters", .source = "(a, b) -> a & b", .expected = try funcType(alloc, &.{ c(.Integer), c(.Integer) }, c(.Integer)) },

        .{ .description = "bit or", .source = "6 | 3", .expected = c(.Integer) },
        .{ .description = "bit or float", .source = "6.0 | 3.0", .expected_error = error.CantUnify },
        .{ .description = "bit or pins parameters", .source = "(a, b) -> a | b", .expected = try funcType(alloc, &.{ c(.Integer), c(.Integer) }, c(.Integer)) },

        .{ .description = "bit xor", .source = "6 ^ 3", .expected = c(.Integer) },
        .{ .description = "bit xor float", .source = "6.0 ^ 3.0", .expected_error = error.CantUnify },
        .{ .description = "bit xor pins parameters", .source = "(a, b) -> a ^ b", .expected = try funcType(alloc, &.{ c(.Integer), c(.Integer) }, c(.Integer)) },

        .{ .description = "left shift", .source = "1 << 3", .expected = c(.Integer) },
        .{ .description = "left shift float", .source = "1.0 << 3", .expected_error = error.CantUnify },
        .{ .description = "left shift pins parameters", .source = "(a, b) -> a << b", .expected = try funcType(alloc, &.{ c(.Integer), c(.Integer) }, c(.Integer)) },

        .{ .description = "right shift", .source = "8 >> 1", .expected = c(.Integer) },
        .{ .description = "right shift float", .source = "8.0 >> 1", .expected_error = error.CantUnify },
        .{ .description = "right shift pins parameters", .source = "(a, b) -> a >> b", .expected = try funcType(alloc, &.{ c(.Integer), c(.Integer) }, c(.Integer)) },
    };

    const list_test_cases = [_]TypeCheckerTestCase{
        .{ .description = "list empty", .source = "[]", .expected = try listType(alloc, try varType(alloc, .empty)) },
        .{ .description = "list integer", .source = "[1, 2]", .expected = try listType(alloc, c(.Integer)) },
        .{ .description = "list cons integer", .source = "1 :: []", .expected = try listType(alloc, c(.Integer)) },
        .{ .description = "list cons invalid", .source = "1 :: [1.2]", .expected_error = error.CantUnify },
        .{
            .description = "list cons invalid with decl",
            .source =
            \\a = []
            \\b = 1 :: a
            \\c = "foo" :: b
            ,
            .expected_error = error.CantUnify,
        },
    };

    const if_test_cases = [_]TypeCheckerTestCase{
        .{ .description = "if else integer", .source = "if true then 1 else 2", .expected = c(.Integer) },
        .{ .description = "if else mismatch", .source = "if true then 1 else \"a\"", .expected_error = error.CantUnify },
        .{ .description = "if non-boolean condition", .source = "if 1 then 1 else 2", .expected_error = error.CantUnify },
        .{ .description = "if without else", .source = "if true then 1", .expected_error = error.CantUnify },
        .{ .description = "if without else unit", .source = "if true then ()", .expected = c(.Unit) },
        .{ .description = "elif chain", .source = "if false then 1 elif true then 2 else 3", .expected = c(.Integer) },
        .{ .description = "elif mismatch", .source = "if false then 1 elif true then \"a\" else 3", .expected_error = error.CantUnify },
        .{ .description = "elif non-boolean condition", .source = "if false then 1 elif 2 then 3 else 4", .expected_error = error.CantUnify },
        .{ .description = "elif without else", .source = "if false then 1 elif true then 2", .expected_error = error.CantUnify },
        .{ .description = "if pins parameter", .source = "(a) -> if a then 1 else 2", .expected = try funcType(alloc, &.{c(.Boolean)}, c(.Integer)) },
    };

    const match_test_cases = [_]TypeCheckerTestCase{
        .{
            .description = "match integer",
            .source =
            \\match 1 with
            \\| 1 -> "foo"
            \\| 2 -> "bar"
            \\| _ -> "baz"
            ,
            .expected = c(.String),
        },
        .{
            .description = "match error target mismatch",
            .source =
            \\match 1 with
            \\| 1 -> "foo"
            \\| 2 -> "bar"
            \\| _ -> "baz"
            ,
            .expected = c(.String),
        },
        .{
            .description = "match error target mismatch",
            .source =
            \\match 1 with
            \\| 1 -> "foo"
            \\| 1.1 -> "bar"
            \\| _ -> "baz"
            ,
            .expected_error = error.CantUnify,
        },
        .{
            .description = "match error result mismatch",
            .source =
            \\match 1 with
            \\| 1 -> "foo"
            \\| 1 -> 2
            \\| _ -> "baz"
            ,
            .expected_error = error.CantUnify,
        },
        .{
            .description = "match list",
            .source =
            \\match [] with
            \\| [] -> "foo"
            \\| h :: t -> "bar"
            ,
            .expected = c(.String),
        },
        .{
            .description = "match list element type",
            .source =
            \\match [1, 2, 3] with
            \\| [] -> 1
            \\| h :: _ -> h
            ,
            .expected = c(.Integer),
        },
        .{
            .description = "match list type",
            .source =
            \\match [1, 2, 3] with
            \\| [] -> [1]
            \\| _ :: t -> t
            ,
            .expected = try listType(alloc, c(.Integer)),
        },
        .{
            .description = "match var",
            .source =
            \\match 1 with
            \\| 1 -> "foo"
            \\| 2 -> "bar"
            \\| x -> "baz"
            ,
            .expected = c(.String),
        },
    };

    const function_test_cases = [_]TypeCheckerTestCase{
        .{
            .description = "lambda without params",
            .source =
            \\() -> "foo"
            ,
            .expected = try funcType(alloc, &.{}, c(.String)),
        },
        .{
            .description = "identity lambda",
            .source =
            \\(x) -> x
            ,
            .expected = try funcType(alloc, &.{try varType(alloc, .empty)}, try varType(alloc, .empty)),
        },
        .{
            .description = "identity resolved",
            .source =
            \\foo = (x) -> x
            \\foo(1)
            ,
            .expected = c(.Integer),
        },
        .{
            .description = "lambda with binary return",
            .source =
            \\() -> 1 + 2
            ,
            .expected = try funcType(alloc, &.{}, c(.Integer)),
        },
        .{
            .description = "lambda with binary return (from vars)",
            .source =
            \\() -> (
            \\    a = 1
            \\    b = 1
            \\    a + b
            \\)
            ,
            .expected = try funcType(alloc, &.{}, c(.Integer)),
        },
        .{
            .description = "function call",
            .source =
            \\add = (a, b) -> a + b
            \\add(1, 2)
            ,
            .expected = c(.Integer),
        },
        .{
            .description = "recursion",
            .source =
            \\fact = (n) -> if n <= 1 then 1 else n * fact(n-1)
            \\fact(5)
            ,
            .expected = c(.Integer),
        },
        .{
            .description = "lambda as param",
            .source =
            \\foo = (func) -> func(1, 2)
            \\foo((a, b) -> a + b)
            ,
            .expected = c(.Integer),
        },
        .{
            .description = "lambda not generalizable",
            .source =
            \\foo = (func) -> (
            \\   func(1, 2)
            \\   func(1.0, 2.0)
            \\)
            \\foo((a, b) -> a + b)
            ,
            .expected_error = error.CantUnify,
        },
        .{
            .description = "too many args",
            .source =
            \\foo = () -> 1 + 2
            \\foo(5)
            ,
            .expected_error = error.ArityMismatch,
        },
        .{
            .description = "too few args",
            .source =
            \\foo = (a) -> a + 2
            \\foo()
            ,
            .expected_error = error.ArityMismatch,
        },
        .{
            .description = "default param before positional param",
            .source =
            \\foo = (a=1, b) -> a + 2
            ,
            .expected_error = error.DefaultBeforeRequiredParam,
        },
        .{
            .description = "invalid type in default param",
            .source =
            \\default = 1
            \\foo = (a=default) -> a + 2
            ,
            .expected_error = error.NotSupportedInDefaultParam,
        },
        .{
            .description = "with default param",
            .source =
            \\foo = (a=1) -> a + 2
            \\foo()
            ,
            .expected = c(.Integer),
        },
        .{
            .description = "with default param override",
            .source =
            \\foo = (a=1) -> a + 2
            \\foo(5)
            ,
            .expected = c(.Integer),
        },
        .{
            .description = "with invalid default param override",
            .source =
            \\foo = (a=1) -> a + 2
            \\foo(5.5)
            ,
            .expected_error = error.CantUnify,
        },
        .{
            .description = "with multiple default params",
            .source =
            \\foo = (a=1, b=1) -> a + b
            \\foo()
            ,
            .expected = c(.Integer),
        },
        .{
            .description = "lambda with default param",
            .source =
            \\((a=1) -> a + 2)()
            ,
            .expected = c(.Integer),
        },
        .{
            .description = "mixed params",
            .source =
            \\foo = (a, b = 1) -> a + b
            \\foo(2)
            ,
            .expected = c(.Integer),
        },
        .{
            .description = "default param multiple calls",
            .source =
            \\foo = (a, b = 1) -> a + b
            \\foo(1, 2)
            \\foo(1)
            ,
            .expected = c(.Integer),
        },
        .{
            .description = "default param in recursive func",
            .source =
            \\fib = (n, a=0, b=1) -> if n <= 0 then a else fib(b, a+b, n-1)
            \\fib(5)
            ,
            .expected = c(.Integer),
        },
        .{
            .description = "default param in recursive func call",
            .source =
            \\foo = (n=1) -> if n == 1 then 1 else foo()
            \\foo(5)
            ,
            .expected = c(.Integer),
        },
    };

    const declaration_test_cases = [_]TypeCheckerTestCase{
        .{
            .description = "unbound var",
            .source =
            \\print(foo)
            ,
            .expected_error = error.UnboundVar,
        },
        .{
            .description = "declaration in function does not leak",
            .source =
            \\foo = () -> bar = 1
            \\print(bar)
            ,
            .expected_error = error.UnboundVar,
        },
        .{
            .description = "declaration in function grouping does not leak",
            .source =
            \\foo = () -> (
            \\    a = 1
            \\    bar = 1
            \\)
            \\print(bar)
            ,
            .expected_error = error.UnboundVar,
        },
        .{
            .description = "declaration in grouping does not leak",
            .source =
            \\(
            \\    foo = 1
            \\    bar = 1
            \\)
            \\print(bar)
            ,
            .expected_error = error.UnboundVar,
        },
    };

    const record_test_cases = [_]TypeCheckerTestCase{
        .{
            .description = "record",
            .source =
            \\{ foo = 1, bar = 2 }
            ,
            .expected = try recordType(alloc, &.{ .{ .key = "bar", .value = c(.Integer) }, .{ .key = "foo", .value = c(.Integer) } }),
        },
        .{
            .description = "record with var as value",
            .source =
            \\foo = (a) -> { first = a }
            \\foo(1)
            ,
            .expected = try recordType(alloc, &.{.{ .key = "first", .value = c(.Integer) }}),
        },
        .{
            .description = "access on record",
            .source =
            \\{ a = 1 }.a
            ,
            .expected = c(.Integer),
        },
        .{
            .description = "access on record through var",
            .source =
            \\foo = { a = 1 }
            \\foo.a
            ,
            .expected = c(.Integer),
        },
        .{
            .description = "access in generic function",
            .source =
            \\foo = (r) -> r.a
            \\foo({ a = 1 })
            ,
            .expected = c(.Integer),
        },
        .{
            .description = "access in expression in generic function",
            .source =
            \\foo = (r) -> r.a + r.b
            \\foo({ a = 1, b = 2 })
            ,
            .expected = c(.Integer),
        },
        .{
            .description = "field type mismatch in binary expression",
            .source =
            \\foo = (r) -> r.a + r.b
            \\foo({ a = 1, b = 2.0 })
            ,
            .expected_error = error.CantUnify,
        },
        .{
            .description = "missing field",
            .source =
            \\foo = (r) -> r.a + r.b
            \\foo({ a = 1 })
            ,
            .expected_error = error.FieldNotFound,
        },
        .{
            .description = "multiple calls with different records",
            .source =
            \\foo = (r) -> r.a
            \\foo({ a = 1 })
            \\foo({ a = 1, b = 2 })
            \\foo({ a = 1, b = 2, c = 3 })
            ,
            .expected = c(.Integer),
        },
    };

    const table_test_cases = [_]TypeCheckerTestCase{
        .{
            .description = "table",
            .source =
            \\t1 = table()
            \\table_set(t1, "foo", 1)
            \\
            \\t2 = table()
            \\table_set(t2, 123, 1)
            \\
            \\unwrap(table_get(t1, "foo")) + unwrap(table_get(t2, 123))
            ,
            .expected = c(.Integer),
        },
        .{
            .description = "invalid key",
            .source =
            \\t = table()
            \\table_set(t, 1.5, "foo")
            ,
            .expected_error = error.MissingInstance,
        },
        .{
            .description = "invalid key type in set",
            .source =
            \\t = table()
            \\table_set(t, "foo", "bar")
            \\table_set(t, 5, "baz")
            ,
            .expected_error = error.CantUnify,
        },
        .{
            .description = "invalid value type in set",
            .source =
            \\t = table()
            \\table_set(t, "foo", "bar")
            \\table_set(t, "baz", 5)
            ,
            .expected_error = error.CantUnify,
        },
    };

    const array_test_cases = [_]TypeCheckerTestCase{
        .{
            .description = "array get",
            .source =
            \\a = array()
            \\array_append(a, 1)
            \\array_get(a, 0)
            ,
            .expected = c(.Integer),
        },
        .{
            .description = "polymorphic use",
            .source =
            \\a = array()
            \\array_append(a, 1)
            \\array_get(a, 0)
            \\array_set(a, 0, 2)
            \\
            \\b = array()
            \\array_append(b, "foo")
            \\array_get(b, 0)
            \\array_set(b, 0, "bar")
            ,
            .expected = c(.Unit),
        },
        .{
            .description = "array set",
            .source =
            \\a = array()
            \\array_append(a, 1)
            \\array_set(a, 0, 2)
            ,
            .expected = c(.Unit),
        },
        .{
            .description = "invalid type",
            .source =
            \\a = array()
            \\array_append(a, 1)
            \\array_append(a, "foo")
            ,
            .expected_error = error.CantUnify,
        },
    };

    const option_test_cases = [_]TypeCheckerTestCase{
        .{
            .description = "some",
            .source =
            \\Some(5)
            ,
            .expected = try optionType(alloc, c(.Integer)),
        },
        .{
            .description = "as return type",
            .source =
            \\foo = (x) -> if x == 0 then None else Some("foo")
            \\foo(10)
            ,
            .expected = try optionType(alloc, c(.String)),
        },
        .{
            .description = "in match",
            .source =
            \\match Some(5) with
            \\| Some(x) -> x + 2
            \\| None -> 0
            ,
            .expected = c(.Integer),
        },
        .{
            .description = "in match as return type some",
            .source =
            \\foo = (x) ->
            \\    match x with
            \\    | Some(foo) -> foo * 2
            \\    | None -> 0
            \\foo(Some(5))
            ,
            .expected = c(.Integer),
        },
        .{
            .description = "in match as return type none",
            .source =
            \\foo = (x) ->
            \\    match x with
            \\    | Some(foo) -> foo * 2
            \\    | None -> 0
            \\foo(None)
            ,
            .expected = c(.Integer),
        },
        .{
            .description = "in match as return type invalid",
            .source =
            \\foo = (x) ->
            \\    match x with
            \\    | Some(foo) -> foo * 2
            \\    | None -> 0
            \\foo(Some("bar"))
            ,
            .expected_error = error.CantUnify,
        },
        .{
            .description = "do not bind _",
            .source =
            \\foo = (x) ->
            \\    match x with
            \\    | Some(_) -> _ * 2
            \\    | None -> 0
            \\foo(Some(1))
            ,
            .expected_error = error.UnboundVar,
        },
        .{
            .description = "try in function",
            .source =
            \\foo = () -> Some(1)
            \\bar = () -> Some(2)
            \\() -> Some(foo()? + bar()?)
            ,
            .expected = try funcType(alloc, &.{}, try optionType(alloc, c(.Integer))),
        },
        .{
            .description = "single try, payload passes through",
            .source =
            \\foo = () -> Some(1)
            \\() -> Some(foo()?)
            ,
            .expected = try funcType(alloc, &.{}, try optionType(alloc, c(.Integer))),
        },
        .{
            .description = "same call tried twice",
            .source =
            \\foo = () -> Some(1)
            \\() -> Some(foo()? + foo()?)
            ,
            .expected = try funcType(alloc, &.{}, try optionType(alloc, c(.Integer))),
        },
        .{
            .description = "try inside arithmetic with literal",
            .source =
            \\foo = () -> Some(1)
            \\() -> Some(foo()? + 1)
            ,
            .expected = try funcType(alloc, &.{}, try optionType(alloc, c(.Integer))),
        },
        .{
            .description = "try result is T, so it can feed a comparison",
            .source =
            \\foo = () -> Some(1)
            \\() -> Some(foo()? == 1)
            ,
            .expected = try funcType(alloc, &.{}, try optionType(alloc, c(.Boolean))),
        },
        .{
            .description = "try on string payload",
            .source =
            \\foo = () -> Some("hi")
            \\() -> Some(foo()?)
            ,
            .expected = try funcType(alloc, &.{}, try optionType(alloc, c(.String))),
        },
        .{
            .description = "try across a function that itself uses try",
            .source =
            \\foo = () -> Some(1)
            \\baz = () -> Some(foo()? + 1)
            \\() -> Some(baz()? + foo()?)
            ,
            .expected = try funcType(alloc, &.{}, try optionType(alloc, c(.Integer))),
        },
        .{
            .description = "double try unwraps nested options",
            .source =
            \\foo = () -> Some(Some(1))
            \\() -> Some(foo()??)
            ,
            .expected = try funcType(alloc, &.{}, try optionType(alloc, c(.Integer))),
        },
        .{
            .description = "try inside a nested lambda uses the inner function",
            .source =
            \\foo = () -> Some(1)
            \\() -> Some(() -> Some(foo()?))
            ,
            .expected = try funcType(alloc, &.{}, try optionType(alloc, try funcType(alloc, &.{}, try optionType(alloc, c(.Integer))))),
        },
        .{
            .description = "try in one branch of an if",
            .source =
            \\foo = () -> Some(1)
            \\() -> if true then Some(foo()?) else None
            ,
            .expected = try funcType(alloc, &.{}, try optionType(alloc, c(.Integer))),
        },
        .{
            .description = "try on a function that always returns None",
            .source =
            \\foo = () -> None
            \\() -> Some(foo()?)
            ,
            .expected = try funcType(alloc, &.{}, try optionType(alloc, try varType(alloc, .empty))),
        },
        // TODO: this is currently not working
        // .{
        //     .description = "try on a function parameter",
        //     .source =
        //     \\foo = (x) -> Some(x? + 1)
        //     \\foo(Some(1))
        //     ,
        //     .expected = try optionType(alloc, c(.Integer)),
        // },
        .{
            .description = "try in function that returns a non-Option",
            .source =
            \\foo = () -> Some(1)
            \\() -> foo()? + 1
            ,
            .expected_error = error.CantUnify,
        },
        .{
            .description = "forgot to wrap the result",
            .source =
            \\foo = () -> Some(1)
            \\bar = () -> Some(2)
            \\() -> foo()? + bar()?
            ,
            .expected_error = error.CantUnify,
        },
        .{
            .description = "option try inside a function that returns Result",
            .source =
            \\foo = () -> Some(1)
            \\() -> Ok(foo()?)
            ,
            .expected_error = error.CantUnify,
        },
        .{
            .description = "result try inside a function that returns Option",
            .source =
            \\foo = () -> Ok(1)
            \\() -> Some(foo()?)
            ,
            .expected_error = error.CantUnify,
        },
        .{
            .description = "try on a non-Option operand",
            .source =
            \\foo = () -> 1
            \\() -> Some(foo()?)
            ,
            .expected_error = error.MissingInstance,
        },
        .{
            .description = "try on literal",
            .source = "() -> Some(1?)",
            .expected_error = error.MissingInstance,
        },
        .{
            .description = "try yields T, not Option<T>",
            .source =
            \\foo = () -> Some(1)
            \\() -> Some("s" + foo()?)
            ,
            .expected_error = error.CantUnify,
        },
        .{
            .description = "try result used with mismatched operand",
            .source =
            \\foo = () -> Some(1)
            \\() -> Some(foo()? + "s")
            ,
            .expected_error = error.CantUnify,
        },
        .{
            .description = "double try on a flat Option",
            .source =
            \\foo = () -> Some(1)
            \\() -> Some(foo()??)
            ,
            .expected_error = error.MissingInstance,
        },
        .{
            .description = "try binds to the inner lambda, which returns a non-Option",
            .source =
            \\foo = () -> Some(1)
            \\() -> Some(() -> foo()?)
            ,
            .expected_error = error.CantUnify,
        },
        .{
            .description = "unbound function under try",
            .source = "() -> Some(nope()?)",
            .expected_error = error.UnboundVar,
        },
        .{
            .description = "try outside any function",
            .source =
            \\foo = () -> Some(1)
            \\foo()?
            ,
            .expected_error = error.CantUnify,
        },
    };

    const result_test_cases = [_]TypeCheckerTestCase{
        .{
            .description = "ok",
            .source =
            \\Ok(5)
            ,
            .expected = try resultType(alloc, c(.Integer)),
        },
        .{
            .description = "invalid err",
            .source =
            \\Err(5)
            ,
            .expected_error = error.CantUnify,
        },
        .{
            .description = "invalid err in match",
            .source =
            \\match Err("foo") with
            \\| Ok(x) -> 1
            \\| Err(1) -> 0
            ,
            .expected_error = error.CantUnify,
        },
        .{
            .description = "as return type",
            .source =
            \\foo = (x) -> if x == 0 then Err("foo") else Ok("bar")
            \\foo(10)
            ,
            .expected = try resultType(alloc, c(.String)),
        },
        .{
            .description = "in match",
            .source =
            \\match Ok(5) with
            \\| Ok(x) -> x + 2
            \\| Err("foo") -> 0
            ,
            .expected = c(.Integer),
        },
        .{
            .description = "in match as return type ok",
            .source =
            \\foo = (x) ->
            \\    match x with
            \\    | Ok(foo) -> foo * 2
            \\    | Err(_) -> 0
            \\foo(Ok(5))
            ,
            .expected = c(.Integer),
        },
        .{
            .description = "in match as return type err",
            .source =
            \\foo = (x) ->
            \\    match x with
            \\    | Ok(foo) -> foo * 2
            \\    | Err(_) -> 0
            \\foo(Err("foo"))
            ,
            .expected = c(.Integer),
        },
        .{
            .description = "in match as return type invalid",
            .source =
            \\foo = (x) ->
            \\    match x with
            \\    | Ok(foo) -> foo * 2
            \\    | Err(_) -> 0
            \\foo(Ok("bar"))
            ,
            .expected_error = error.CantUnify,
        },
        .{
            .description = "do not bind _ in ok",
            .source =
            \\foo = (x) ->
            \\    match x with
            \\    | Ok(_) -> _ * 2
            \\    | Err(_) -> 0
            \\foo(Ok(1))
            ,
            .expected_error = error.UnboundVar,
        },
        .{
            .description = "do not bind _ in err",
            .source =
            \\foo = (x) ->
            \\    match x with
            \\    | Ok(val) -> val * 2
            \\    | Err(_) -> _ + 0
            \\foo(Err("foo"))
            ,
            .expected_error = error.UnboundVar,
        },
        .{
            .description = "try",
            .source =
            \\Ok(Ok(1)?)
            ,
            .expected = try resultType(alloc, c(.Integer)),
        },
        .{
            .description = "try in function",
            .source =
            \\foo = () -> Ok(1)
            \\bar = () -> Ok(2)
            \\() -> Ok(foo()? + bar()?)
            ,
            .expected = try funcType(alloc, &.{}, try resultType(alloc, c(.Integer))),
        },
        .{
            .description = "single try, payload passes through",
            .source =
            \\foo = () -> Ok(1)
            \\() -> Ok(foo()?)
            ,
            .expected = try funcType(alloc, &.{}, try resultType(alloc, c(.Integer))),
        },
        .{
            .description = "same call tried twice",
            .source =
            \\foo = () -> Ok(1)
            \\() -> Ok(foo()? + foo()?)
            ,
            .expected = try funcType(alloc, &.{}, try resultType(alloc, c(.Integer))),
        },
        .{
            .description = "try inside arithmetic with literal",
            .source =
            \\foo = () -> Ok(1)
            \\() -> Ok(foo()? + 1)
            ,
            .expected = try funcType(alloc, &.{}, try resultType(alloc, c(.Integer))),
        },
        .{
            .description = "try result is T, so it can feed a comparison",
            .source =
            \\foo = () -> Ok(1)
            \\() -> Ok(foo()? == 1)
            ,
            .expected = try funcType(alloc, &.{}, try resultType(alloc, c(.Boolean))),
        },
        .{
            .description = "try on string payload",
            .source =
            \\foo = () -> Ok("hi")
            \\() -> Ok(foo()?)
            ,
            .expected = try funcType(alloc, &.{}, try resultType(alloc, c(.String))),
        },
        .{
            .description = "try across a function that itself uses try",
            .source =
            \\foo = () -> Ok(1)
            \\baz = () -> Ok(foo()? + 1)
            \\() -> Ok(baz()? + foo()?)
            ,
            .expected = try funcType(alloc, &.{}, try resultType(alloc, c(.Integer))),
        },
        .{
            .description = "double try unwraps nested results",
            .source =
            \\foo = () -> Ok(Ok(1))
            \\() -> Ok(foo()??)
            ,
            .expected = try funcType(alloc, &.{}, try resultType(alloc, c(.Integer))),
        },
        .{
            .description = "try inside a nested lambda uses the inner function",
            .source =
            \\foo = () -> Ok(1)
            \\() -> Ok(() -> Ok(foo()?))
            ,
            .expected = try funcType(alloc, &.{}, try resultType(alloc, try funcType(alloc, &.{}, try resultType(alloc, c(.Integer))))),
        },
        .{
            .description = "try in function that returns a non-Result",
            .source =
            \\foo = () -> Ok(1)
            \\() -> foo()? + 1
            ,
            .expected_error = error.CantUnify,
        },
        .{
            .description = "forgot to wrap the result",
            .source =
            \\foo = () -> Ok(1)
            \\bar = () -> Ok(2)
            \\() -> foo()? + bar()?
            ,
            .expected_error = error.CantUnify,
        },
        .{
            .description = "try on a non-Result operand",
            .source =
            \\foo = () -> 1
            \\() -> Ok(foo()?)
            ,
            .expected_error = error.MissingInstance,
        },
        .{
            .description = "try on literal",
            .source = "() -> Ok(1?)",
            .expected_error = error.MissingInstance,
        },
        .{
            .description = "try result used with mismatched operand",
            .source =
            \\foo = () -> Ok(1)
            \\() -> Ok(foo()? + "s")
            ,
            .expected_error = error.CantUnify,
        },
        .{
            .description = "double try on a flat Result",
            .source =
            \\foo = () -> Ok(1)
            \\() -> Ok(foo()??)
            ,
            .expected_error = error.MissingInstance,
        },
        .{
            .description = "try binds to the inner lambda, which returns a non-Result",
            .source =
            \\foo = () -> Ok(1)
            \\() -> Ok(() -> foo()?)
            ,
            .expected_error = error.CantUnify,
        },
        .{
            .description = "unbound function under try",
            .source = "() -> Ok(nope()?)",
            .expected_error = error.UnboundVar,
        },
        .{
            .description = "try outside any function",
            .source =
            \\foo = () -> Ok(1)
            \\foo()?
            ,
            .expected_error = error.CantUnify,
        },
    };

    try test_utils.runTests(TypeCheckerTestCase, "evaluate unary checks", &unary_test_cases, runTypeCheckerTest);
    try test_utils.runTests(TypeCheckerTestCase, "evaluate binary checks", &binary_test_cases, runTypeCheckerTest);
    try test_utils.runTests(TypeCheckerTestCase, "evaluate list checks", &list_test_cases, runTypeCheckerTest);
    try test_utils.runTests(TypeCheckerTestCase, "evaluate if checks", &if_test_cases, runTypeCheckerTest);
    try test_utils.runTests(TypeCheckerTestCase, "evaluate function checks", &function_test_cases, runTypeCheckerTest);
    try test_utils.runTests(TypeCheckerTestCase, "evaluate declaration checks", &declaration_test_cases, runTypeCheckerTest);
    try test_utils.runTests(TypeCheckerTestCase, "evaluate record checks", &record_test_cases, runTypeCheckerTest);
    try test_utils.runTests(TypeCheckerTestCase, "evaluate match checks", &match_test_cases, runTypeCheckerTest);
    try test_utils.runTests(TypeCheckerTestCase, "evaluate table checks", &table_test_cases, runTypeCheckerTest);
    try test_utils.runTests(TypeCheckerTestCase, "evaluate array checks", &array_test_cases, runTypeCheckerTest);
    try test_utils.runTests(TypeCheckerTestCase, "evaluate option checks", &option_test_cases, runTypeCheckerTest);
    try test_utils.runTests(TypeCheckerTestCase, "evaluate result checks", &result_test_cases, runTypeCheckerTest);
}
