const std = @import("std");
const value = @import("value.zig");
const object = @import("object.zig");
const virtual_machine = @import("vm.zig");
const hm = @import("hm.zig");
const ast = @import("ast.zig");

const Native = struct {
    name: []const u8,
    function: object.NativeFn,
    getDecl: *const fn (type_checker: *hm.TypeChecker) anyerror!hm.Declaration,
};

const NativeRaw = struct {
    name: []const u8,
    function: []const u8,
    getDecl: *const fn (type_checker: *hm.TypeChecker) anyerror!hm.Declaration,
};

const c = hm.TypeChecker.c;

pub const raw_natives: []const NativeRaw = &.{
    .{
        .name = "loop",
        .function =
        \\loop = (n, fn, index = 0) ->
        \\    (if n <= 0 then () else (
        \\        fn(index)
        \\        loop(n - 1, fn, index + 1)
        \\    ))
        ,
        .getDecl = struct {
            fn getDecl(type_checker: *hm.TypeChecker) anyerror!hm.Declaration {
                return .initMono(
                    try type_checker.nativeFunction(
                        &.{ c(.Integer), try type_checker.function(&.{c(.Integer)}, c(.Unit)) },
                        c(.Unit),
                    ),
                    &.{ .Required, .Required },
                );
            }
        }.getDecl,
    },
    .{
        .name = "list_map",
        .function =
        \\list_map = (list, fn, acc = []) -> 
        \\    (match list with
        \\    | [] -> list_reverse(acc)
        \\    | h :: t -> list_map(t, fn, fn(h) :: acc))
        ,
        .getDecl = struct {
            fn getDecl(type_checker: *hm.TypeChecker) anyerror!hm.Declaration {
                const generic_in = try type_checker.variable();
                const generic_out = try type_checker.variable();
                const vars = try type_checker.compiler_arena.dupe(*hm.Var, &.{ generic_in.Var, generic_out.Var });
                return .initPoly(
                    vars,
                    try type_checker.nativeFunction(
                        &.{ try type_checker.list(generic_in), try type_checker.function(&.{generic_in}, generic_out) },
                        try type_checker.list(generic_out),
                    ),
                    &.{ .Required, .Required, .Default },
                );
            }
        }.getDecl,
    },
    .{
        .name = "list_filter",
        .function =
        \\list_filter = (list, fn, acc = []) -> 
        \\    (match list with
        \\    | [] -> list_reverse(acc)
        \\    | h :: t -> list_filter(t, fn, if fn(h) then h :: acc else acc))
        ,
        .getDecl = struct {
            fn getDecl(type_checker: *hm.TypeChecker) anyerror!hm.Declaration {
                const generic_in = try type_checker.variable();
                const vars = try type_checker.compiler_arena.dupe(*hm.Var, &.{generic_in.Var});
                return .initPoly(
                    vars,
                    try type_checker.nativeFunction(
                        &.{ try type_checker.list(generic_in), try type_checker.function(&.{generic_in}, c(.Boolean)) },
                        try type_checker.list(generic_in),
                    ),
                    &.{ .Required, .Required, .Default },
                );
            }
        }.getDecl,
    },
    .{
        .name = "list_each",
        .function =
        \\list_each = (list, fn) -> 
        \\    (match list with
        \\    | [] -> ()
        \\    | h :: t -> (
        \\        fn(h)
        \\        list_each(t, fn)
        \\    ))
        ,
        .getDecl = struct {
            fn getDecl(type_checker: *hm.TypeChecker) anyerror!hm.Declaration {
                const generic_in = try type_checker.variable();
                const vars = try type_checker.compiler_arena.dupe(*hm.Var, &.{generic_in.Var});
                return .initPoly(
                    vars,
                    try type_checker.nativeFunction(
                        &.{ try type_checker.list(generic_in), try type_checker.function(&.{generic_in}, c(.Unit)) },
                        c(.Unit),
                    ),
                    &.{ .Required, .Required },
                );
            }
        }.getDecl,
    },
    .{
        // TODO: very inefficient version of qsort
        .name = "array_sort",
        .function =
        \\array_sort = (array, less_than) -> (
        \\    swap = (a, x, y) -> (
        \\        tmp = array_get(a, x)
        \\        array_set(a, x, array_get(a, y))
        \\        array_set(a, y, tmp)
        \\    )
        \\    qsort = (a, start, end) -> (
        \\        if start < end then (
        \\            swap(a, start, (start + end) / 2)
        \\            left = array_get(a, start)
        \\
        \\            pivot = (index, stop, last) -> (
        \\                if index > stop then last
        \\                elif less_than(array_get(a, index), left) then (
        \\                    swap(a, last + 1, index)
        \\                    pivot(index + 1, stop, last + 1)
        \\                )
        \\                else pivot(index + 1, stop, last)
        \\            )
        \\
        \\            pivot_index = pivot(start + 1, end, start)
        \\            swap(a, start, pivot_index)
        \\
        \\            qsort(a, start, pivot_index - 1)
        \\            qsort(a, pivot_index + 1, end)
        \\        )
        \\    )
        \\    qsort(array, 0, array_len(array) - 1)
        \\)
        ,
        .getDecl = struct {
            fn getDecl(type_checker: *hm.TypeChecker) anyerror!hm.Declaration {
                const val = try type_checker.variable();
                const vars = try type_checker.compiler_arena.dupe(*hm.Var, &.{val.Var});
                return .initPoly(
                    vars,
                    try type_checker.nativeFunction(
                        &.{
                            try type_checker.array(val),
                            try type_checker.function(&.{ val, val }, c(.Boolean)),
                        },
                        c(.Unit),
                    ),
                    &.{ .Required, .Required },
                );
            }
        }.getDecl,
    },
};

pub const natives: []const Native = &.{
    .{
        .name = "clock",
        .function = struct {
            fn native(vm: *virtual_machine.VirtualMachine, args: []value.Value) !value.Value {
                _ = args;
                const now = std.Io.Timestamp.now(vm.io, .real);
                return value.wrapInt(now.toMilliseconds());
            }
        }.native,
        .getDecl = struct {
            fn getDecl(type_checker: *hm.TypeChecker) anyerror!hm.Declaration {
                return .initMono(
                    try type_checker.nativeFunction(&.{}, c(.Integer)),
                    &.{},
                );
            }
        }.getDecl,
    },
    .{
        .name = "print",
        .function = struct {
            fn native(vm: *virtual_machine.VirtualMachine, args: []value.Value) !value.Value {
                _ = vm;
                const val = args[0];
                std.debug.print("{f}\n", .{val});
                return value.valueUnit();
            }
        }.native,
        .getDecl = struct {
            fn getDecl(type_checker: *hm.TypeChecker) anyerror!hm.Declaration {
                const generic_var = try type_checker.variable();
                const vars = try type_checker.compiler_arena.dupe(*hm.Var, &.{generic_var.Var});
                return .initPoly(
                    vars,
                    try type_checker.nativeFunction(&.{generic_var}, c(.Unit)),
                    &.{.Required},
                );
            }
        }.getDecl,
    },
    .{
        .name = "assert",
        .function = struct {
            fn native(vm: *virtual_machine.VirtualMachine, args: []value.Value) !value.Value {
                const val = args[0];
                if (!val.Bool) return vm.runtimeError("Assertion failed", .{});
                return value.valueUnit();
            }
        }.native,
        .getDecl = struct {
            fn getDecl(type_checker: *hm.TypeChecker) anyerror!hm.Declaration {
                return .initMono(
                    try type_checker.nativeFunction(&.{c(.Boolean)}, c(.Unit)),
                    &.{.Required},
                );
            }
        }.getDecl,
    },
    .{
        .name = "random_int",
        .function = struct {
            fn native(vm: *virtual_machine.VirtualMachine, args: []value.Value) !value.Value {
                const lower = args[0].Int;
                const upper = args[1].Int;
                const val = vm.rand.random().intRangeAtMost(i64, lower, upper);
                return value.wrapInt(val);
            }
        }.native,
        .getDecl = struct {
            fn getDecl(type_checker: *hm.TypeChecker) anyerror!hm.Declaration {
                return .initMono(
                    try type_checker.nativeFunction(&.{ c(.Integer), c(.Integer) }, c(.Integer)),
                    &.{ .Required, .Required },
                );
            }
        }.getDecl,
    },
    .{
        .name = "int_from_float",
        .function = struct {
            fn native(vm: *virtual_machine.VirtualMachine, args: []value.Value) !value.Value {
                _ = vm;
                const val = args[0].Float;
                return value.wrapInt(@intFromFloat(val));
            }
        }.native,
        .getDecl = struct {
            fn getDecl(type_checker: *hm.TypeChecker) anyerror!hm.Declaration {
                return .initMono(
                    try type_checker.nativeFunction(&.{c(.Float)}, c(.Integer)),
                    &.{.Required},
                );
            }
        }.getDecl,
    },
    .{
        .name = "int_from_string",
        .function = struct {
            fn native(vm: *virtual_machine.VirtualMachine, args: []value.Value) !value.Value {
                _ = vm;
                const chars = args[0].asObj().asString().chars;
                const val = try std.fmt.parseInt(i64, chars, 10);
                return value.wrapInt(val);
            }
        }.native,
        .getDecl = struct {
            fn getDecl(type_checker: *hm.TypeChecker) anyerror!hm.Declaration {
                return .initMono(
                    try type_checker.nativeFunction(&.{c(.String)}, c(.Integer)),
                    &.{.Required},
                );
            }
        }.getDecl,
    },
    .{
        .name = "float_from_int",
        .function = struct {
            fn native(vm: *virtual_machine.VirtualMachine, args: []value.Value) !value.Value {
                _ = vm;
                const val = args[0].Int;
                return value.wrapFloat(@floatFromInt(val));
            }
        }.native,
        .getDecl = struct {
            fn getDecl(type_checker: *hm.TypeChecker) anyerror!hm.Declaration {
                return .initMono(
                    try type_checker.nativeFunction(&.{c(.Integer)}, c(.Float)),
                    &.{.Required},
                );
            }
        }.getDecl,
    },
    .{
        .name = "list_len",
        .function = struct {
            fn native(vm: *virtual_machine.VirtualMachine, args: []value.Value) !value.Value {
                _ = vm;
                const val = args[0];
                return value.wrapInt(@intCast(val.asObj().asList().len()));
            }
        }.native,
        .getDecl = struct {
            fn getDecl(type_checker: *hm.TypeChecker) anyerror!hm.Declaration {
                const generic_var = try type_checker.variable();
                const vars = try type_checker.compiler_arena.dupe(*hm.Var, &.{generic_var.Var});
                return .initPoly(
                    vars,
                    try type_checker.nativeFunction(&.{try type_checker.list(generic_var)}, c(.Integer)),
                    &.{.Required},
                );
            }
        }.getDecl,
    },
    .{
        .name = "list_get",
        .function = struct {
            fn native(vm: *virtual_machine.VirtualMachine, args: []value.Value) !value.Value {
                const val = args[0];
                const index = args[1];
                var i = index.Int;
                if (i < 0) {
                    return vm.runtimeError("expected list index >= 0, got {d}", .{i});
                }
                var it = val.asObj().asList().iterator();
                while (it.next()) |item| {
                    if (i == 0) return item.value;
                    i -= 1;
                }
                return vm.runtimeError("list index {d} exceeds list length", .{index.Int});
            }
        }.native,
        .getDecl = struct {
            fn getDecl(type_checker: *hm.TypeChecker) anyerror!hm.Declaration {
                const generic_var = try type_checker.variable();
                const vars = try type_checker.compiler_arena.dupe(*hm.Var, &.{generic_var.Var});
                return .initPoly(
                    vars,
                    try type_checker.nativeFunction(&.{ try type_checker.list(generic_var), c(.Integer) }, generic_var),
                    &.{ .Required, .Required },
                );
            }
        }.getDecl,
    },
    .{
        .name = "list_reverse",
        .function = struct {
            fn native(vm: *virtual_machine.VirtualMachine, args: []value.Value) !value.Value {
                const list = args[0].asObj().asList();

                const new_list = try vm.runtime_allocator.allocateList();
                vm.push(value.wrapObj(&new_list.obj));

                var it = list.iterator();
                while (it.next()) |item| try new_list.prepend(vm.runtime_allocator, item.value);

                return vm.pop();
            }
        }.native,
        .getDecl = struct {
            fn getDecl(type_checker: *hm.TypeChecker) anyerror!hm.Declaration {
                const generic_var = try type_checker.variable();
                const vars = try type_checker.compiler_arena.dupe(*hm.Var, &.{generic_var.Var});
                return .initPoly(
                    vars,
                    try type_checker.nativeFunction(&.{try type_checker.list(generic_var)}, try type_checker.list(generic_var)),
                    &.{.Required},
                );
            }
        }.getDecl,
    },
    .{
        .name = "str",
        .function = struct {
            fn native(vm: *virtual_machine.VirtualMachine, args: []value.Value) !value.Value {
                const val = args[0];
                const chars = try vm.gc_alloc.print("{f}", .{val});
                const obj = try vm.runtime_allocator.copyOwnedString(chars);
                return value.wrapObj(obj);
            }
        }.native,
        .getDecl = struct {
            fn getDecl(type_checker: *hm.TypeChecker) anyerror!hm.Declaration {
                const generic_var = try type_checker.variable();
                const vars = try type_checker.compiler_arena.dupe(*hm.Var, &.{generic_var.Var});
                return .initPoly(
                    vars,
                    try type_checker.nativeFunction(&.{generic_var}, c(.String)),
                    &.{.Required},
                );
            }
        }.getDecl,
    },
    .{
        .name = "str_trim",
        .function = struct {
            fn native(vm: *virtual_machine.VirtualMachine, args: []value.Value) !value.Value {
                const s = args[0].asObj().asString();
                const chars = std.mem.trim(u8, s.chars, &std.ascii.whitespace);
                const obj = try vm.runtime_allocator.copyString(chars);
                return value.wrapObj(obj);
            }
        }.native,
        .getDecl = struct {
            fn getDecl(type_checker: *hm.TypeChecker) anyerror!hm.Declaration {
                return .initMono(
                    try type_checker.nativeFunction(&.{c(.String)}, c(.String)),
                    &.{.Required},
                );
            }
        }.getDecl,
    },
    .{
        .name = "str_split",
        .function = struct {
            fn native(vm: *virtual_machine.VirtualMachine, args: []value.Value) !value.Value {
                const s = args[0].asObj().asString();
                const delimiter = args[1].asObj().asString();

                const list = try vm.runtime_allocator.allocateList();
                vm.push(value.wrapObj(&list.obj));

                var it = std.mem.splitSequence(u8, s.chars, delimiter.chars);
                while (it.next()) |item| {
                    const obj = try vm.runtime_allocator.copyString(item);
                    const val = value.wrapObj(obj);
                    vm.push(val);
                    try list.prepend(vm.runtime_allocator, val);
                    _ = vm.pop();
                }

                list.reverse_in_place();

                return vm.pop();
            }
        }.native,
        .getDecl = struct {
            fn getDecl(type_checker: *hm.TypeChecker) anyerror!hm.Declaration {
                return .initMono(
                    try type_checker.nativeFunction(&.{ c(.String), c(.String) }, try type_checker.list(c(.String))),
                    &.{ .Required, .Required },
                );
            }
        }.getDecl,
    },
    .{
        .name = "str_slice",
        .function = struct {
            fn native(vm: *virtual_machine.VirtualMachine, args: []value.Value) !value.Value {
                const s = args[0].asObj().asString();
                const start = args[1].Int;
                const end = args[2].Int;
                const new_s = try vm.runtime_allocator.copyString(s.chars[@intCast(start)..@intCast(end)]);
                return value.wrapObj(new_s);
            }
        }.native,
        .getDecl = struct {
            fn getDecl(type_checker: *hm.TypeChecker) anyerror!hm.Declaration {
                return .initMono(
                    try type_checker.nativeFunction(&.{ c(.String), c(.Integer), c(.Integer) }, c(.String)),
                    &.{ .Required, .Required, .Required },
                );
            }
        }.getDecl,
    },
    .{
        .name = "str_len",
        .function = struct {
            fn native(vm: *virtual_machine.VirtualMachine, args: []value.Value) !value.Value {
                _ = vm;
                const s = args[0].asObj().asString();
                return value.wrapInt(@intCast(s.chars.len));
            }
        }.native,
        .getDecl = struct {
            fn getDecl(type_checker: *hm.TypeChecker) anyerror!hm.Declaration {
                return .initMono(
                    try type_checker.nativeFunction(&.{c(.String)}, c(.Integer)),
                    &.{.Required},
                );
            }
        }.getDecl,
    },
    .{
        .name = "str_starts_with",
        .function = struct {
            fn native(vm: *virtual_machine.VirtualMachine, args: []value.Value) !value.Value {
                _ = vm;
                const s = args[0].asObj().asString();
                const target = args[1].asObj().asString();
                return value.wrapBool(std.mem.startsWith(u8, s.chars, target.chars));
            }
        }.native,
        .getDecl = struct {
            fn getDecl(type_checker: *hm.TypeChecker) anyerror!hm.Declaration {
                return .initMono(
                    try type_checker.nativeFunction(&.{ c(.String), c(.String) }, c(.Boolean)),
                    &.{ .Required, .Required },
                );
            }
        }.getDecl,
    },
    .{
        .name = "str_ends_with",
        .function = struct {
            fn native(vm: *virtual_machine.VirtualMachine, args: []value.Value) !value.Value {
                _ = vm;
                const s = args[0].asObj().asString();
                const target = args[1].asObj().asString();
                return value.wrapBool(std.mem.endsWith(u8, s.chars, target.chars));
            }
        }.native,
        .getDecl = struct {
            fn getDecl(type_checker: *hm.TypeChecker) anyerror!hm.Declaration {
                return .initMono(
                    try type_checker.nativeFunction(&.{ c(.String), c(.String) }, c(.Boolean)),
                    &.{ .Required, .Required },
                );
            }
        }.getDecl,
    },
    .{
        .name = "str_contains",
        .function = struct {
            fn native(vm: *virtual_machine.VirtualMachine, args: []value.Value) !value.Value {
                _ = vm;
                const s = args[0].asObj().asString();
                const target = args[1].asObj().asString();
                return value.wrapBool(std.mem.containsAtLeast(u8, s.chars, 1, target.chars));
            }
        }.native,
        .getDecl = struct {
            fn getDecl(type_checker: *hm.TypeChecker) anyerror!hm.Declaration {
                return .initMono(
                    try type_checker.nativeFunction(&.{ c(.String), c(.String) }, c(.Boolean)),
                    &.{ .Required, .Required },
                );
            }
        }.getDecl,
    },
    .{
        .name = "read_file",
        .function = struct {
            fn native(vm: *virtual_machine.VirtualMachine, args: []value.Value) !value.Value {
                const path = args[0].asObj().asString();
                const bytes = try std.Io.Dir.cwd().readFileAlloc(vm.io, path.chars, vm.gc_alloc, .unlimited);
                const obj = try vm.runtime_allocator.copyOwnedString(bytes);
                return value.wrapObj(obj);
            }
        }.native,
        .getDecl = struct {
            fn getDecl(type_checker: *hm.TypeChecker) anyerror!hm.Declaration {
                return .initMono(
                    try type_checker.nativeFunction(&.{c(.String)}, c(.String)),
                    &.{.Required},
                );
            }
        }.getDecl,
    },
    .{
        .name = "table_init",
        .function = struct {
            fn native(vm: *virtual_machine.VirtualMachine, args: []value.Value) !value.Value {
                _ = args;
                const obj = try vm.runtime_allocator.allocateTable();
                return value.wrapObj(obj);
            }
        }.native,
        .getDecl = struct {
            fn getDecl(type_checker: *hm.TypeChecker) anyerror!hm.Declaration {
                const key = try type_checker.variableWithConstraints(&.{.Hash});
                const val = try type_checker.variable();
                const vars = try type_checker.compiler_arena.dupe(*hm.Var, &.{ key.Var, val.Var });
                return .initPoly(
                    vars,
                    try type_checker.nativeFunction(&.{}, try type_checker.table(key, val)),
                    &.{},
                );
            }
        }.getDecl,
    },
    .{
        .name = "table_get",
        .function = struct {
            fn native(vm: *virtual_machine.VirtualMachine, args: []value.Value) !value.Value {
                const table = args[0].asObj().asTable();
                const key = args[1];
                if (table.data.get(key)) |val| {
                    const obj = try vm.runtime_allocator.allocateSome(val);
                    return value.wrapObj(obj);
                }
                return value.valueNone();
            }
        }.native,
        .getDecl = struct {
            fn getDecl(type_checker: *hm.TypeChecker) anyerror!hm.Declaration {
                const key = try type_checker.variableWithConstraints(&.{.Hash});
                const val = try type_checker.variable();
                const vars = try type_checker.compiler_arena.dupe(*hm.Var, &.{ key.Var, val.Var });
                return .initPoly(
                    vars,
                    try type_checker.nativeFunction(
                        &.{ try type_checker.table(key, val), key },
                        try type_checker.option(val),
                    ),
                    &.{ .Required, .Required },
                );
            }
        }.getDecl,
    },
    .{
        .name = "table_has",
        .function = struct {
            fn native(vm: *virtual_machine.VirtualMachine, args: []value.Value) !value.Value {
                _ = vm;
                const table = args[0].asObj().asTable();
                const key = args[1];
                return value.wrapBool(table.data.contains(key));
            }
        }.native,
        .getDecl = struct {
            fn getDecl(type_checker: *hm.TypeChecker) anyerror!hm.Declaration {
                const key = try type_checker.variableWithConstraints(&.{.Hash});
                const val = try type_checker.variable();
                const vars = try type_checker.compiler_arena.dupe(*hm.Var, &.{ key.Var, val.Var });
                return .initPoly(
                    vars,
                    try type_checker.nativeFunction(
                        &.{ try type_checker.table(key, val), key },
                        c(.Boolean),
                    ),
                    &.{ .Required, .Required },
                );
            }
        }.getDecl,
    },
    .{
        .name = "table_set",
        .function = struct {
            fn native(vm: *virtual_machine.VirtualMachine, args: []value.Value) !value.Value {
                const table = args[0].asObj().asTable();
                const key = args[1];
                const val = args[2];
                try table.data.put(vm.gc_alloc, key, val);
                return value.valueUnit();
            }
        }.native,
        .getDecl = struct {
            fn getDecl(type_checker: *hm.TypeChecker) anyerror!hm.Declaration {
                const key = try type_checker.variableWithConstraints(&.{.Hash});
                const val = try type_checker.variable();
                const vars = try type_checker.compiler_arena.dupe(*hm.Var, &.{ key.Var, val.Var });
                return .initPoly(
                    vars,
                    try type_checker.nativeFunction(
                        &.{ try type_checker.table(key, val), key, val },
                        c(.Unit),
                    ),
                    &.{ .Required, .Required, .Required },
                );
            }
        }.getDecl,
    },
    .{
        .name = "table_to_array",
        .function = struct {
            fn native(vm: *virtual_machine.VirtualMachine, args: []value.Value) !value.Value {
                const table = args[0].asObj().asTable();

                const obj = try vm.runtime_allocator.allocateArray();
                const obj_array = obj.asArray();
                vm.push(value.wrapObj(obj));

                var it = table.data.iterator();
                while (it.next()) |entry| {
                    const fields = try vm.gc_alloc.alloc(value.Value, 2);
                    fields[0] = entry.key_ptr.*;
                    fields[1] = entry.value_ptr.*;
                    const record = try vm.runtime_allocator.allocateRecord(fields);
                    try obj_array.data.append(vm.gc_alloc, value.wrapObj(record));
                }

                return vm.pop();
            }
        }.native,
        .getDecl = struct {
            fn getDecl(type_checker: *hm.TypeChecker) anyerror!hm.Declaration {
                const generic_key = try type_checker.variableWithConstraints(&.{.Hash});
                const generic_value = try type_checker.variable();
                return .initMono(
                    try type_checker.nativeFunction(
                        &.{try type_checker.table(generic_key, generic_value)},
                        try type_checker.array(try type_checker.record(&.{
                            .{
                                .key = "key",
                                .value = generic_key,
                            },
                            .{
                                .key = "value",
                                .value = generic_value,
                            },
                        })),
                    ),
                    &.{.Required},
                );
            }
        }.getDecl,
    },
    .{
        .name = "array_init",
        .function = struct {
            fn native(vm: *virtual_machine.VirtualMachine, args: []value.Value) !value.Value {
                _ = args;
                const obj = try vm.runtime_allocator.allocateArray();
                return value.wrapObj(obj);
            }
        }.native,
        .getDecl = struct {
            fn getDecl(type_checker: *hm.TypeChecker) anyerror!hm.Declaration {
                const val = try type_checker.variable();
                const vars = try type_checker.compiler_arena.dupe(*hm.Var, &.{val.Var});
                return .initPoly(
                    vars,
                    try type_checker.nativeFunction(
                        &.{},
                        try type_checker.array(val),
                    ),
                    &.{},
                );
            }
        }.getDecl,
    },
    .{
        .name = "array_len",
        .function = struct {
            fn native(vm: *virtual_machine.VirtualMachine, args: []value.Value) !value.Value {
                _ = vm;
                const array = args[0].asObj().asArray();
                return value.wrapInt(@intCast(array.data.items.len));
            }
        }.native,
        .getDecl = struct {
            fn getDecl(type_checker: *hm.TypeChecker) anyerror!hm.Declaration {
                const val = try type_checker.variable();
                const vars = try type_checker.compiler_arena.dupe(*hm.Var, &.{val.Var});
                return .initPoly(
                    vars,
                    try type_checker.nativeFunction(
                        &.{try type_checker.array(val)},
                        c(.Integer),
                    ),
                    &.{.Required},
                );
            }
        }.getDecl,
    },
    .{
        .name = "array_get",
        .function = struct {
            fn native(vm: *virtual_machine.VirtualMachine, args: []value.Value) !value.Value {
                _ = vm;
                const array = args[0].asObj().asArray();
                const index = args[1].Int;
                return array.data.items[@intCast(index)];
            }
        }.native,
        .getDecl = struct {
            fn getDecl(type_checker: *hm.TypeChecker) anyerror!hm.Declaration {
                const val = try type_checker.variable();
                const vars = try type_checker.compiler_arena.dupe(*hm.Var, &.{val.Var});
                return .initPoly(
                    vars,
                    try type_checker.nativeFunction(
                        &.{ try type_checker.array(val), c(.Integer) },
                        val,
                    ),
                    &.{ .Required, .Required },
                );
            }
        }.getDecl,
    },
    .{
        .name = "array_set",
        .function = struct {
            fn native(vm: *virtual_machine.VirtualMachine, args: []value.Value) !value.Value {
                _ = vm;
                const array = args[0].asObj().asArray();
                const index = args[1].Int;
                const val = args[2];
                array.data.items[@intCast(index)] = val;
                return value.valueUnit();
            }
        }.native,
        .getDecl = struct {
            fn getDecl(type_checker: *hm.TypeChecker) anyerror!hm.Declaration {
                const val = try type_checker.variable();
                const vars = try type_checker.compiler_arena.dupe(*hm.Var, &.{val.Var});
                return .initPoly(
                    vars,
                    try type_checker.nativeFunction(
                        &.{ try type_checker.array(val), c(.Integer), val },
                        c(.Unit),
                    ),
                    &.{ .Required, .Required, .Required },
                );
            }
        }.getDecl,
    },
    .{
        .name = "array_append",
        .function = struct {
            fn native(vm: *virtual_machine.VirtualMachine, args: []value.Value) !value.Value {
                const array = args[0].asObj().asArray();
                const val = args[1];
                try array.data.append(vm.gc_alloc, val);
                return value.valueUnit();
            }
        }.native,
        .getDecl = struct {
            fn getDecl(type_checker: *hm.TypeChecker) anyerror!hm.Declaration {
                const val = try type_checker.variable();
                const vars = try type_checker.compiler_arena.dupe(*hm.Var, &.{val.Var});
                return .initPoly(
                    vars,
                    try type_checker.nativeFunction(
                        &.{ try type_checker.array(val), val },
                        c(.Unit),
                    ),
                    &.{ .Required, .Required },
                );
            }
        }.getDecl,
    },
    .{
        .name = "unwrap",
        .function = struct {
            fn native(vm: *virtual_machine.VirtualMachine, args: []value.Value) !value.Value {
                const val = args[0];
                if (val == .None) return vm.runtimeError("called unwrap on a None value", .{});
                return val.asObj().asSome().value;
            }
        }.native,
        .getDecl = struct {
            fn getDecl(type_checker: *hm.TypeChecker) anyerror!hm.Declaration {
                const val = try type_checker.variable();
                const vars = try type_checker.compiler_arena.dupe(*hm.Var, &.{val.Var});
                return .initPoly(
                    vars,
                    try type_checker.nativeFunction(
                        &.{try type_checker.option(val)},
                        val,
                    ),
                    &.{.Required},
                );
            }
        }.getDecl,
    },
};
