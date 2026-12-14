const std = @import("std");
const vm = @import("vm.zig");
const ast = @import("ast.zig");
const constants = @import("constants.zig");
const logging = @import("logging.zig");
const native = @import("native.zig");

fn logDebug(comptime fmt: []const u8, args: anytype) void {
    logging.log(fmt, args, .{
        .module = "TypeChecker",
    });
}

pub const RecordEntry = struct {
    key: []const u8,
    value: *const Type,
};

pub const Type = union(enum) {
    Var: *Var,
    Const: Const,
    Func: *Func,
    List: *const Type,
    Record: []const RecordEntry,
    Array: *const Type,
    Table: *Table,
    Option: *const Type,
    Result: *const Type,

    pub fn prune(self: *const Type) *const Type {
        switch (self.*) {
            .Var => |v| {
                const link = v.link orelse return self;
                const t = link.prune();
                v.link = t;
                return t;
            },
            else => return self,
        }
    }

    pub fn hasInstance(self: *const Type, class: Class) bool {
        return switch (class) {
            .Plus => switch (self.*) {
                .Const => |c| c == .Integer or c == .Float or c == .String,
                .List => true,
                else => false,
            },
            .Num => switch (self.*) {
                .Const => |c| c == .Integer or c == .Float,
                else => false,
            },
            .Ord => switch (self.*) {
                .Const => |c| c == .Integer or c == .Float or c == .String,
                else => false,
            },
            .Hash => switch (self.*) {
                .Const => |c| c == .Integer or c == .String,
                .Record => true,
                else => false,
            },
            .Try => switch (self.*) {
                .Option, .Result => true,
                else => false,
            },
        };
    }

    pub fn format(self: @This(), writer: *std.Io.Writer) std.Io.Writer.Error!void {
        const resolved = self.prune();
        switch (resolved.*) {
            .Const => |c| try writer.print("{s}", .{@tagName(c)}),
            .Var => |v| {
                try writer.print("t{d}", .{v.id});
                if (v.classes.count() > 0) {
                    try writer.print(" {{", .{});
                    var first = true;
                    var it = v.classes.iterator();
                    while (it.next()) |class| {
                        if (!first) try writer.print(", ", .{});
                        first = false;
                        try writer.print("{s}", .{@tagName(class)});
                    }
                    try writer.print("}}", .{});
                }
                if (v.fields.items.len > 0) {
                    try writer.print(" {{ ", .{});
                    for (v.fields.items) |field| {
                        try writer.print("{s}: {f} ", .{ field.key, field.value });
                    }
                    try writer.print("}}", .{});
                }
            },
            .List => |l| try writer.print("[ {f} ]", .{l}),
            .Record => |r| {
                try writer.print("{{ ", .{});
                for (r) |e| try writer.print("{s}: {f} ", .{ e.key, e.value });
                try writer.print("}}", .{});
            },
            .Array => |a| try writer.print("[[ {f} ]]", .{a}),
            .Table => |t| try writer.print("{{{{ {f}: {f} }}}}", .{ t.key, t.value }),
            .Func => |f| {
                try writer.print("(", .{});
                for (f.from, 0..) |param, i| {
                    try param.format(writer);
                    if (i != f.from.len - 1) {
                        try writer.print(", ", .{});
                    }
                }
                try writer.print(") -> ", .{});
                try f.to.format(writer);
                if (f.is_native) try writer.print(" (native)", .{});
                if (f.is_generic) try writer.print(" (generic)", .{});
            },
            .Option => |o| try writer.print("Option ({f})", .{o}),
            .Result => |o| try writer.print("Result ({f})", .{o}),
        }
    }
};

pub const Func = struct {
    from: []const *const Type,
    to: *const Type,
    is_generic: bool = false,
    is_native: bool = false,
    resolved: std.ArrayList(*const Type) = .empty,
};

pub const Table = struct {
    key: *const Type,
    value: *const Type,
};

const Const = enum {
    Unit,
    String,
    Integer,
    Float,
    Boolean,
};

pub const Class = enum { Plus, Num, Ord, Hash, Try };

pub const Var = struct {
    id: u32,
    link: ?*const Type = null,
    classes: std.EnumSet(Class) = .empty,
    fields: std.ArrayList(RecordEntry) = .empty,
};

fn countRequired(params: []const Param) usize {
    var count: usize = 0;
    for (params) |param| {
        if (param == .Required) count += 1;
    }
    return count;
}

const Param = ast.FunctionParamType;
const Params = []const Param;

pub const Declaration = struct {
    scheme: Scheme,
    param_types: ?Params = null,

    pub fn fromScheme(scheme: Scheme) Declaration {
        return .{ .scheme = scheme };
    }

    pub fn initMono(t: *const Type, param_types: Params) Declaration {
        return .{ .scheme = .{ .Mono = t }, .param_types = param_types };
    }

    pub fn initPoly(vars: []const *Var, t: *const Type, param_types: Params) Declaration {
        return .{ .scheme = .{ .Poly = .{ .vars = vars, .t = t } }, .param_types = param_types };
    }

    pub fn initMonoEmpty(t: *const Type) Declaration {
        return .{ .scheme = .{ .Mono = t } };
    }

    pub fn getGenericFuncType(self: Declaration) ?*const Type {
        if (self.scheme == .Poly and self.scheme.Poly.t.* == .Func) {
            return self.scheme.Poly.t;
        }
        return null;
    }

    pub fn format(self: @This(), writer: *std.Io.Writer) std.Io.Writer.Error!void {
        switch (self.scheme) {
            .Mono => |t| try writer.print("{f}", .{t}),
            .Poly => |p| {
                try writer.print("forall ", .{});
                for (p.vars, 0..) |v, i| {
                    try writer.print("t{d}", .{v.id});
                    if (i < p.vars.len - 1) try writer.print(" ", .{});
                }
                try writer.print(" => {f}", .{p.t});
            },
        }
    }
};

const Scheme = union(enum) {
    Mono: *const Type,
    Poly: struct {
        vars: []const *Var,
        t: *const Type,
    },
};

const Env = struct {
    store: std.StringHashMapUnmanaged(Declaration),
    outer: ?*Env,

    pub fn init(arena: std.mem.Allocator, outer: ?*Env) !*Env {
        const env = try arena.create(Env);
        env.* = .{
            .outer = outer,
            .store = .{},
        };
        return env;
    }

    pub fn initAndSet(arena: std.mem.Allocator, outer: ?*Env, key: []const u8, val: Declaration) !*Env {
        const env = try arena.create(Env);
        env.* = .{
            .outer = outer,
            .store = .{},
        };
        try env.set(arena, key, val);
        return env;
    }

    pub fn get(self: *Env, key: []const u8) ?Declaration {
        if (self.store.get(key)) |val| return val;
        if (self.outer) |outer| return outer.get(key);
        return null;
    }

    pub fn set(self: *Env, arena: std.mem.Allocator, key: []const u8, val: Declaration) !void {
        try self.store.put(arena, key, val);
    }

    pub fn format(self: @This(), writer: *std.Io.Writer) std.Io.Writer.Error!void {
        if (self.outer) |outer| try outer.format(writer);
        try writer.print("Env:\n", .{});
        var it = self.store.iterator();
        while (it.next()) |entry| try writer.print("{s} = {f}", .{ entry.key_ptr.*, entry.value_ptr.* });
    }
};

pub const TypeChecker = struct {
    compiler_arena: std.mem.Allocator,
    scratch_arena: std.heap.ArenaAllocator,
    current_var_id: u32 = 0,
    type_map: TypeMap,
    script_context: *vm.ScriptContext,
    current_return_t: ?*const Type,

    const VarSet = std.AutoArrayHashMapUnmanaged(*Var, void);
    pub const TypeMap = std.AutoArrayHashMapUnmanaged(*const ast.Expression, *const Type);

    pub fn init(compiler_arena: std.mem.Allocator, script_context: *vm.ScriptContext) @This() {
        return .{
            .compiler_arena = compiler_arena,
            .scratch_arena = std.heap.ArenaAllocator.init(std.heap.page_allocator),
            .type_map = .empty,
            .script_context = script_context,
            .current_return_t = null,
        };
    }

    pub fn deinit(self: *TypeChecker) void {
        self.scratch_arena.deinit();
    }

    pub inline fn scratch(self: *TypeChecker) std.mem.Allocator {
        return self.scratch_arena.allocator();
    }

    pub fn c(k: Const) *const Type {
        return switch (k) {
            .Unit => &.{ .Const = .Unit },
            .String => &.{ .Const = .String },
            .Integer => &.{ .Const = .Integer },
            .Float => &.{ .Const = .Float },
            .Boolean => &.{ .Const = .Boolean },
        };
    }

    fn newVar(self: *TypeChecker) !*Var {
        const new_var = try self.compiler_arena.create(Var);
        new_var.* = .{
            .id = self.current_var_id,
        };
        self.current_var_id += 1;
        return new_var;
    }

    pub fn checkTypes(self: *TypeChecker, expr: *const ast.Expression) !struct { root: *const Type, type_map: TypeMap } {
        const env = try Env.init(self.scratch(), null);

        for (native.raw_natives) |n| {
            const decl = try n.getDecl(self);
            if (comptime constants.debug_type_checker) std.debug.print("name = {s}, decl = {f}\n", .{ n.name, decl });
            try env.set(self.compiler_arena, n.name, decl);
        }

        for (native.natives) |n| {
            const decl = try n.getDecl(self);
            if (comptime constants.debug_type_checker) std.debug.print("name = {s}, decl = {f}\n", .{ n.name, decl });
            try env.set(self.compiler_arena, n.name, decl);
        }

        const root = try self.infer(env, expr);

        var it = self.type_map.iterator();
        while (it.next()) |entry| {
            entry.value_ptr.* = entry.value_ptr.*.prune();
        }

        return .{ .root = root, .type_map = self.type_map };
    }

    pub fn option(self: *TypeChecker, t: *const Type) !*const Type {
        return try self.createType(.{ .Option = t });
    }

    pub fn result(self: *TypeChecker, t: *const Type) !*const Type {
        return try self.createType(.{ .Result = t });
    }

    pub fn variable(self: *TypeChecker) !*const Type {
        const v = try self.newVar();
        return try self.createType(.{ .Var = v });
    }

    pub fn variableWithConstraints(self: *TypeChecker, constraints: []const Class) !*const Type {
        const v = try self.newVar();
        v.classes = .initMany(constraints);
        return try self.createType(.{ .Var = v });
    }

    pub fn record(self: *TypeChecker, entries: []const RecordEntry) !*const Type {
        const owned_entries = try self.compiler_arena.dupe(RecordEntry, entries);
        return try self.createType(.{ .Record = owned_entries });
    }

    pub fn list(self: *TypeChecker, t: *const Type) !*const Type {
        return try self.createType(.{ .List = t });
    }

    pub fn array(self: *TypeChecker, t: *const Type) !*const Type {
        return try self.createType(.{ .Array = t });
    }

    pub fn table(self: *TypeChecker, key: *const Type, value: *const Type) !*const Type {
        var tbl = try self.compiler_arena.create(Table);
        tbl.key = key;
        tbl.value = value;
        return try self.createType(.{ .Table = tbl });
    }

    pub fn genericList(self: *TypeChecker) !*const Type {
        return try self.createType(.{ .List = try self.variable() });
    }

    pub fn function(self: *TypeChecker, from: []const *const Type, to: *const Type) !*const Type {
        const owned_from = try self.compiler_arena.dupe(*const Type, from);
        const func = try self.compiler_arena.create(Func);
        func.* = .{ .from = owned_from, .to = to };
        return try self.createType(.{ .Func = func });
    }

    pub fn nativeFunction(self: *TypeChecker, from: []const *const Type, to: *const Type) !*const Type {
        const owned_from = try self.compiler_arena.dupe(*const Type, from);
        const func = try self.compiler_arena.create(Func);
        func.* = .{ .from = owned_from, .to = to, .is_native = true };
        return try self.createType(.{ .Func = func });
    }

    pub fn createType(self: *TypeChecker, t: Type) !*const Type {
        const allocated = try self.compiler_arena.create(Type);
        allocated.* = t;
        return allocated;
    }

    fn findField(r: []const RecordEntry, name: []const u8) ?RecordEntry {
        for (r) |e| {
            if (std.mem.eql(u8, name, e.key)) return e;
        }
        return null;
    }

    fn copy(self: *TypeChecker, freshVars: std.AutoHashMapUnmanaged(*Var, *const Type), t: *const Type) !*const Type {
        const resolved = t.prune();
        return switch (resolved.*) {
            .Var => |v| freshVars.get(v) orelse resolved,
            .List => |l| try self.list(try self.copy(freshVars, l)),
            .Option => |o| try self.option(try self.copy(freshVars, o)),
            .Result => |r| try self.result(try self.copy(freshVars, r)),
            .Array => |a| try self.array(try self.copy(freshVars, a)),
            .Table => |tbl| try self.table(try self.copy(freshVars, tbl.key), try self.copy(freshVars, tbl.value)),
            .Func => |f| {
                var from: std.ArrayList(*const Type) = .empty;
                for (f.from) |param| {
                    try from.append(self.compiler_arena, try self.copy(freshVars, param));
                }
                const to = try self.copy(freshVars, f.to);
                const new_f = try self.function(from.items, to);
                new_f.Func.is_native = f.is_native;
                return new_f;
            },
            .Record => |r| {
                const entries = try self.scratch().alloc(RecordEntry, r.len);
                for (r, 0..) |e, i| entries[i] = .{ .key = e.key, .value = try self.copy(freshVars, e.value) };
                return try self.record(entries);
            },
            .Const => resolved,
        };
    }

    fn instantiate(self: *TypeChecker, decl: Declaration) !*const Type {
        return switch (decl.scheme) {
            .Mono => |t| {
                return try self.copy(.empty, t);
            },
            .Poly => |s| {
                var fresh_vars: std.AutoHashMapUnmanaged(*Var, *const Type) = .empty;
                for (s.vars) |v| {
                    const fresh_var = try self.variable();
                    fresh_var.Var.classes = v.classes;
                    fresh_var.Var.fields = .empty;

                    for (v.fields.items) |f| {
                        var field_var = f.value.Var;
                        while (field_var.link) |link| field_var = link.Var;

                        const fresh_field_var = fresh_vars.get(field_var) orelse try self.variable();
                        try fresh_var.Var.fields.append(self.compiler_arena, .{ .key = f.key, .value = fresh_field_var });
                        try fresh_vars.put(self.scratch(), field_var, fresh_field_var);
                    }

                    if (!fresh_vars.contains(v)) try fresh_vars.put(self.scratch(), v, fresh_var);
                }

                return try self.copy(fresh_vars, s.t.prune());
            },
        };
    }

    fn freeVars(self: *TypeChecker, out: *VarSet, t: *const Type) !void {
        switch (t.prune().*) {
            .Var => |v| try out.put(self.scratch(), v, {}),
            .Func => |f| {
                for (f.from) |param| {
                    try self.freeVars(out, param);
                }
                try self.freeVars(out, f.to);
            },
            .List => |l| try self.freeVars(out, l),
            .Option => |o| try self.freeVars(out, o),
            .Result => |r| try self.freeVars(out, r),
            .Record => |r| for (r) |entry| try self.freeVars(out, entry.value),
            .Array => |a| try self.freeVars(out, a),
            .Table => |tbl| {
                try self.freeVars(out, tbl.key);
                try self.freeVars(out, tbl.value);
            },
            .Const => {},
        }
    }

    fn freeVarsFromEnv(self: *TypeChecker, env: *Env, out: *VarSet) !void {
        var current: ?*const Env = env;
        while (current) |e| : (current = e.outer) {
            var it = e.store.valueIterator();
            while (it.next()) |decl| {
                switch (decl.scheme) {
                    .Mono => |m| try self.freeVars(out, m),
                    .Poly => |poly| {
                        var tmp: VarSet = .empty;
                        try self.freeVars(&tmp, poly.t);
                        for (poly.vars) |v| _ = tmp.swapRemove(v);
                        for (tmp.keys()) |v| try out.put(self.scratch(), v, {});
                    },
                }
            }
        }
    }

    fn generalize(self: *TypeChecker, env: *Env, t: *const Type) !Scheme {
        var varsFromEnv: VarSet = .empty;
        try self.freeVarsFromEnv(env, &varsFromEnv);

        var freeVarsFromType: VarSet = .empty;
        try self.freeVars(&freeVarsFromType, t);

        var vars: std.ArrayList(*Var) = .empty;

        for (freeVarsFromType.keys()) |v| {
            if (!varsFromEnv.contains(v)) try vars.append(self.scratch(), v);
        }

        return if (vars.items.len > 0) .{ .Poly = .{ .vars = vars.items, .t = t } } else .{ .Mono = t };
    }

    fn occurs(v: *Var, t: *const Type) bool {
        switch (t.prune().*) {
            .Var => |other| return other == v,
            .Func => |f| {
                for (f.from) |param| {
                    if (occurs(v, param)) return true;
                }
                return occurs(v, f.to);
            },
            .List => |l| return occurs(v, l),
            else => return false,
        }
    }

    fn constrain(t: *const Type, class: Class) !void {
        const resolved = t.prune();
        switch (resolved.*) {
            .Var => |v| v.classes.insert(class),
            else => if (!resolved.hasInstance(class)) {
                std.debug.print("missing instance {s} on type {f}\n", .{ @tagName(class), resolved });
                return error.MissingInstance;
            },
        }
    }

    fn unify(self: *TypeChecker, type_a: *const Type, type_b: *const Type) !void {
        const a = type_a.prune();
        const b = type_b.prune();

        if (comptime constants.debug_type_checker) logDebug("Unify {f} with {f}", .{ a, b });

        if (a.* == .Var and b.* == .Var and a.Var == b.Var) return;

        if (a.* == .Var) {
            if (occurs(a.Var, b)) return error.InfiniteType;
            switch (b.*) {
                .Var => |other| other.classes.setUnion(a.Var.classes),
                .Record => |r| {
                    for (a.Var.fields.items) |f| {
                        if (findField(r, f.key)) |b_field| {
                            try self.unify(f.value, b_field.value);
                        } else return error.FieldNotFound;
                    }
                },
                else => {
                    var it = a.Var.classes.iterator();
                    while (it.next()) |class| if (!b.hasInstance(class)) return error.MissingInstance;
                },
            }
            a.Var.link = b;
        } else if (b.* == .Var) {
            try self.unify(b, a);
        } else if (a.* == .Const and b.* == .Const and @backingInt(a.Const) == @backingInt(b.Const)) {
            return;
        } else if (a.* == .Func and b.* == .Func) {
            for (0..a.Func.from.len) |i| {
                try self.unify(a.Func.from[i], b.Func.from[i]);
            }
            try self.unify(a.Func.to, b.Func.to);
        } else if (a.* == .List and b.* == .List) {
            try self.unify(a.List, b.List);
        } else if (a.* == .Array and b.* == .Array) {
            try self.unify(a.Array, b.Array);
        } else if (a.* == .Option and b.* == .Option) {
            try self.unify(a.Option, b.Option);
        } else if (a.* == .Result and b.* == .Result) {
            try self.unify(a.Result, b.Result);
        } else if (a.* == .Table and b.* == .Table) {
            try self.unify(a.Table.key, b.Table.key);
            try self.unify(a.Table.value, b.Table.value);
        } else if (a.* == .Record and b.* == .Record) {
            if (a.Record.len != b.Record.len) return error.LengthMismatch;
            for (a.Record, 0..) |entry, i| {
                if (!std.mem.eql(u8, entry.key, b.Record[i].key)) return error.KeyMismatch;
                try self.unify(entry.value, b.Record[i].value);
            }
        } else {
            std.debug.print("type mismatch: {f} <> {f}\n", .{ a, b });
            return error.CantUnify;
        }
    }

    fn infer(self: *TypeChecker, env: *Env, expr: *const ast.Expression) anyerror!*const Type {
        if (comptime constants.debug_type_checker) logDebug("infer {f}", .{expr});
        const t = try self.inferType(env, expr);
        try self.type_map.put(self.compiler_arena, expr, t);
        return t;
    }

    fn mustResolveIdentifier(self: *TypeChecker, env: *Env, expr: *const ast.Expression, name: []const u8) !Declaration {
        if (env.get(name)) |decl| {
            return decl;
        }
        self.script_context.markSpan(expr.span, "unbound var", .{});
        return error.UnboundVar;
    }

    fn inferFunction(self: *TypeChecker, env: *Env, expr: *const ast.Expression, f: *const ast.Function) !struct { t: *const Type, params: Params } {
        var params: std.ArrayList(*const Type) = .empty;
        var param_types: std.ArrayList(Param) = .empty;
        var found_default = false;

        for (f.params) |param| {
            switch (param) {
                .Required => |name| {
                    if (found_default) return error.DefaultBeforeRequiredParam;
                    const fresh_var = try self.variable();
                    const scheme: Scheme = .{
                        .Mono = fresh_var,
                    };
                    try env.set(self.scratch(), name, .fromScheme(scheme));
                    try params.append(self.compiler_arena, fresh_var);
                    try param_types.append(self.scratch(), .Required);
                },
                .Default => |default| {
                    const t = switch (default.value.data) {
                        .String, .Integer, .Float, .Boolean, .Unit, .List => try self.infer(env, default.value),
                        else => return error.NotSupportedInDefaultParam,
                    };
                    const fresh_var = try self.variable();
                    try self.unify(fresh_var, t);
                    const scheme: Scheme = .{
                        .Mono = fresh_var,
                    };
                    try env.set(self.scratch(), default.name, .fromScheme(scheme));
                    try params.append(self.compiler_arena, fresh_var);
                    found_default = true;
                    try param_types.append(self.scratch(), .Default);
                },
            }
        }

        const func_name = if (f.name) |name| name else "<lambda>";

        const prev_return_t = self.current_return_t;
        self.current_return_t = null;
        defer self.current_return_t = prev_return_t;

        const to = try self.infer(env, f.body);

        if (self.current_return_t) |t| {
            self.unify(to, t) catch |err| {
                self.script_context.markSpan(expr.span, "invalid return type for function {s}", .{func_name});
                return err;
            };
        }

        return .{ .t = try self.function(params.items, to), .params = param_types.items };
    }

    fn inferCallWithParams(self: *TypeChecker, env: *Env, func_t: *Func, args: []const *const ast.Expression, param_types: Params) !*const Type {
        if (args.len < countRequired(param_types) or args.len > param_types.len) return error.ArityMismatch;

        for (args, 0..) |arg, i| {
            switch (arg.data) {
                .Identifier => |name| {
                    var decl = try self.mustResolveIdentifier(env, arg, name);
                    const generic_func_type = decl.getGenericFuncType();

                    const arg_type = try self.infer(env, arg);
                    self.unify(arg_type, func_t.from[i]) catch |err| {
                        self.script_context.markSpan(arg.span, "invalid arg type in function call", .{});
                        return err;
                    };

                    if (arg_type.* == .Func) {
                        if (generic_func_type) |original_f| {
                            try original_f.Func.resolved.append(self.compiler_arena, arg_type);
                            arg_type.Func.is_generic = true;
                        }
                    }
                },
                else => {
                    const arg_type = try self.infer(env, arg);
                    self.unify(arg_type, func_t.from[i]) catch |err| {
                        self.script_context.markSpan(arg.span, "invalid arg type in function call", .{});
                        return err;
                    };
                },
            }
        }

        const r = try self.variable();
        try self.unify(func_t.to, r);
        return r;
    }

    fn inferCall(self: *TypeChecker, env: *Env, expr: *const ast.Expression, call: *const ast.Call) !*const Type {
        const args = call.args;

        switch (call.function.data) {
            .Identifier => |name| {
                const decl = try self.mustResolveIdentifier(env, expr, name);
                if (comptime constants.debug_type_checker) logDebug("called decl = {f}", .{decl});

                const generic_func_type = decl.getGenericFuncType();

                // either a function or in a recursive call an unknown variable
                const func_t = (try self.infer(env, call.function)).prune();
                if (comptime constants.debug_type_checker) logDebug("called func = {f}", .{func_t});
                var return_t: *const Type = undefined;

                if (decl.param_types) |params| {
                    return_t = try self.inferCallWithParams(env, func_t.Func, args, params);
                } else {
                    var params: std.ArrayList(*const Type) = .empty;
                    for (args) |arg| try params.append(self.compiler_arena, try self.infer(env, arg));
                    return_t = try self.variable();
                    try self.unify(func_t, try self.function(params.items, return_t));
                }

                if (generic_func_type) |original_f| {
                    try original_f.Func.resolved.append(self.compiler_arena, func_t);
                    func_t.Func.is_generic = true;
                }

                return return_t.prune();
            },
            .Function => |f| {
                const func_t = (try self.infer(env, call.function)).Func;
                const param_types = try f.getParamTypes(self.scratch());
                return try self.inferCallWithParams(env, func_t, args, param_types);
            },
            else => {
                const t = try self.infer(env, call.function);
                if (t.* != .Func) return error.ExpressionNotCallable;
                var params: std.ArrayList(*const Type) = .empty;
                for (args) |arg| try params.append(self.compiler_arena, try self.infer(env, arg));
                const return_t = try self.variable();
                try self.unify(t, try self.function(params.items, return_t));
                return return_t;
            },
        }
    }

    fn isDiscard(ident: []const u8) bool {
        return std.mem.eql(u8, ident, "_");
    }

    fn inferMatch(self: *TypeChecker, env: *Env, match: *const ast.Match) !*const Type {
        const target_t = try self.infer(env, match.target);
        const return_t = try self.variable();

        var found_catch_all = false;
        var found_true = false;
        var found_false = false;
        var found_unit = false;
        var found_some = false;
        var found_none = false;
        var found_ok = false;
        var found_err = false;
        var found_cons = false;
        var found_empty_list = false;

        for (match.arms) |*arm| {
            switch (arm.pattern.data) {
                .Identifier => |name| {
                    found_catch_all = true;
                    const inner_env = if (isDiscard(name)) env else try Env.initAndSet(self.scratch(), env, name, .initMonoEmpty(target_t));
                    try self.unify(try self.infer(inner_env, arm.expression), return_t);
                },
                .Binary => |*binary| {
                    switch (binary.operator) {
                        .Cons => {
                            found_cons = true;
                            try self.unify(target_t, try self.genericList());
                            const inner_env = try Env.init(self.scratch(), env);
                            if (!isDiscard(binary.left.data.Identifier)) {
                                const fresh_var = try self.variable();
                                try self.unify(fresh_var, target_t.prune().List);
                                try inner_env.set(self.scratch(), binary.left.data.Identifier, .initMonoEmpty(fresh_var));
                            }
                            if (!isDiscard(binary.right.data.Identifier)) {
                                const fresh_var = try self.variable();
                                try self.unify(fresh_var, target_t.prune());
                                try inner_env.set(self.scratch(), binary.right.data.Identifier, .initMonoEmpty(fresh_var));
                            }
                            const t = try self.infer(inner_env, arm.expression);
                            try self.unify(t, return_t);
                        },
                        else => {
                            try self.unify(target_t, try self.infer(env, arm.pattern));
                            try self.unify(try self.infer(env, arm.expression), return_t);
                        },
                    }
                },
                .Option => |opt| {
                    switch (opt) {
                        .Some => |e| {
                            found_some = true;
                            if (e.data == .Identifier) {
                                const opt_t = try self.option(try self.variable());
                                try self.unify(target_t, opt_t);
                                const inner_env = if (isDiscard(e.data.Identifier)) env else try Env.initAndSet(self.scratch(), env, e.data.Identifier, .initMonoEmpty(opt_t.Option));
                                try self.unify(try self.infer(inner_env, arm.expression), return_t);
                            } else {
                                try self.unify(target_t, try self.option(try self.infer(env, e)));
                                try self.unify(try self.infer(env, arm.expression), return_t);
                            }
                        },
                        .None => {
                            found_none = true;
                            try self.unify(target_t, try self.option(try self.variable()));
                            try self.unify(try self.infer(env, arm.expression), return_t);
                        },
                    }
                },
                .Result => |res| {
                    switch (res) {
                        .Ok => |e| {
                            found_ok = true;
                            if (e.data == .Identifier) {
                                const result_t = try self.result(try self.variable());
                                try self.unify(target_t, result_t);
                                const inner_env = if (isDiscard(e.data.Identifier)) env else try Env.initAndSet(self.scratch(), env, e.data.Identifier, .initMonoEmpty(result_t.Result));
                                try self.unify(try self.infer(inner_env, arm.expression), return_t);
                            } else {
                                try self.unify(target_t, try self.result(try self.infer(env, e)));
                                try self.unify(try self.infer(env, arm.expression), return_t);
                            }
                        },
                        .Err => |e| {
                            found_err = true;
                            if (e.data == .Identifier) {
                                const result_t = try self.result(try self.variable());
                                try self.unify(target_t, result_t);
                                const inner_env = if (isDiscard(e.data.Identifier)) env else try Env.initAndSet(self.scratch(), env, e.data.Identifier, .initMonoEmpty(result_t.Result));
                                try self.unify(try self.infer(inner_env, arm.expression), return_t);
                            } else {
                                self.unify(try self.infer(env, e), c(.String)) catch |err| {
                                    self.script_context.markSpan(e.span, "expected string as arg for Err", .{});
                                    return err;
                                };
                                try self.unify(target_t, try self.result(try self.variable()));
                                try self.unify(try self.infer(env, arm.expression), return_t);
                            }
                        },
                    }
                },
                else => {
                    switch (arm.pattern.data) {
                        .Boolean => |b| {
                            if (b) {
                                found_true = true;
                            } else {
                                found_false = true;
                            }
                        },
                        .Unit => found_unit = true,
                        .List => |l| if (l.len == 0) {
                            found_empty_list = true;
                        },
                        else => {},
                    }
                    try self.unify(target_t, try self.infer(env, arm.pattern));
                    try self.unify(try self.infer(env, arm.expression), return_t);
                },
            }
        }

        switch (target_t.prune().*) {
            .Const => |con| {
                switch (con) {
                    .Boolean => if (!found_catch_all and (!found_true or !found_false)) return error.NonExhaustiveMatch,
                    .Unit => if (!found_catch_all and !found_unit) return error.NonExhaustiveMatch,
                    else => if (!found_catch_all) return error.NonExhaustiveMatch,
                }
            },
            .Option => {
                if (!found_catch_all and (!found_some or !found_none)) return error.NonExhaustiveMatch;
            },
            .Result => {
                if (!found_catch_all and (!found_ok or !found_err)) return error.NonExhaustiveMatch;
            },
            .List => {
                if (!found_catch_all and (!found_cons or !found_empty_list)) return error.NonExhaustiveMatch;
            },
            else => if (!found_catch_all) return error.NonExhaustiveMatch,
        }

        return return_t;
    }

    fn shouldGeneralize(expr: *const ast.Expression) bool {
        return switch (expr.data) {
            .List, .Record, .Function => true,
            else => false,
        };
    }

    fn inferType(self: *TypeChecker, env: *Env, expr: *const ast.Expression) !*const Type {
        return switch (expr.data) {
            .Call => |call| try self.inferCall(env, expr, &call),
            .Declaration => |declaration| {
                const should_generalize = shouldGeneralize(declaration.right);

                if (declaration.right.data == .Function) {
                    const inner_env = try Env.init(self.scratch(), env);
                    try inner_env.set(self.scratch(), declaration.left, .initMonoEmpty(try self.variable())); // for recursive calls

                    const infer_result = try self.inferFunction(inner_env, declaration.right, &declaration.right.data.Function);
                    try self.type_map.put(self.compiler_arena, declaration.right, infer_result.t);

                    const scheme: Scheme = if (should_generalize) try self.generalize(env, infer_result.t) else .{ .Mono = infer_result.t };
                    if (scheme == .Poly) infer_result.t.Func.is_generic = true;

                    try env.set(self.scratch(), declaration.left, .{ .scheme = scheme, .param_types = infer_result.params });
                } else {
                    const t = try self.infer(env, declaration.right);
                    const scheme: Scheme = if (should_generalize) try self.generalize(env, t) else .{ .Mono = t };
                    try env.set(self.scratch(), declaration.left, .fromScheme(scheme));
                }
                return c(.Unit);
            },
            .Unary => |unary| {
                const t = try self.infer(env, unary.right);
                const op = unary.operator;
                switch (op) {
                    .Minus => {
                        constrain(t, .Num) catch |err| {
                            self.script_context.markSpan(expr.span, "expected Num on right side of {f}", .{op});
                            return err;
                        };
                        return t;
                    },
                    .Bang => {
                        self.unify(t, c(.Boolean)) catch |err| {
                            self.script_context.markSpan(expr.span, "expected bool on right side of {f}", .{op});
                            return err;
                        };
                        return c(.Boolean);
                    },
                    .Tilde => {
                        self.unify(t, c(.Integer)) catch |err| {
                            self.script_context.markSpan(expr.span, "expected int on right side of {f}", .{op});
                            return err;
                        };
                        return c(.Integer);
                    },
                    else => return error.InvalidUnaryOperator,
                }
            },
            .Postfix => |postfix| {
                switch (postfix.operator) {
                    .Question => {
                        const t = try self.infer(env, postfix.left);

                        self.unify(t, try self.variableWithConstraints(&.{.Try})) catch |err| {
                            self.script_context.markSpan(expr.span, "expected Try on left side of {f}", .{postfix.operator});
                            return err;
                        };

                        const return_t = switch (t.prune().*) {
                            .Option => try self.option(try self.variable()),
                            .Result => try self.result(try self.variable()),
                            else => try self.variableWithConstraints(&.{.Try}),
                        };

                        self.current_return_t = return_t;

                        return switch (t.prune().*) {
                            .Option => |o| o,
                            .Result => |r| r,
                            else => t,
                        };
                    },
                    else => return error.InvalidPostfixOperator,
                }
            },
            .Binary => |binary| {
                const lt = try self.infer(env, binary.left);
                const rt = try self.infer(env, binary.right);
                const op = binary.operator;
                switch (op) {
                    .And, .Or => {
                        self.unify(lt, c(.Boolean)) catch |err| {
                            self.script_context.markSpan(expr.span, "expected bool on left side of {f}", .{op});
                            return err;
                        };
                        self.unify(rt, c(.Boolean)) catch |err| {
                            self.script_context.markSpan(expr.span, "expected bool on right side of {f}", .{op});
                            return err;
                        };
                        return c(.Boolean);
                    },
                    .Plus => {
                        self.unify(lt, rt) catch |err| {
                            self.script_context.markSpan(expr.span, "left and right side of {f} need to be of the same type", .{op});
                            return err;
                        };
                        constrain(lt, .Plus) catch |err| {
                            self.script_context.markSpan(expr.span, "expected type Plus for {f}", .{op});
                            return err;
                        };
                        return lt;
                    },
                    .Minus, .Asterisk, .Slash, .Percent => {
                        self.unify(lt, rt) catch |err| {
                            self.script_context.markSpan(expr.span, "left and right side of {f} need to be of the same type", .{op});
                            return err;
                        };
                        constrain(lt, .Num) catch |err| {
                            self.script_context.markSpan(expr.span, "expected type Num for {f}", .{op});
                            return err;
                        };
                        return lt;
                    },
                    .Eq, .NotEq => {
                        self.unify(lt, rt) catch |err| {
                            self.script_context.markSpan(expr.span, "left and right side of {f} need to be of the same type", .{op});
                            return err;
                        };
                        return c(.Boolean);
                    },
                    .Gt, .GtOrEq, .Lt, .LtOrEq => {
                        self.unify(lt, rt) catch |err| {
                            self.script_context.markSpan(expr.span, "left and right side of {f} need to be of the same type", .{op});
                            return err;
                        };
                        constrain(lt, .Ord) catch |err| {
                            self.script_context.markSpan(expr.span, "expected type Ord for {f}", .{op});
                            return err;
                        };
                        return c(.Boolean);
                    },
                    .Ampersand, .Pipe, .Caret, .LeftShift, .RightShift => {
                        self.unify(lt, c(.Integer)) catch |err| {
                            self.script_context.markSpan(expr.span, "expected int on left side of {f}", .{op});
                            return err;
                        };
                        self.unify(rt, c(.Integer)) catch |err| {
                            self.script_context.markSpan(expr.span, "expected int on right side of {f}", .{op});
                            return err;
                        };
                        return c(.Integer);
                    },
                    .Cons => {
                        const list_t = try self.list(lt);
                        self.unify(rt, list_t) catch |err| {
                            self.script_context.markSpan(expr.span, "expected list on right side of {f}", .{op});
                            return err;
                        };
                        return list_t;
                    },
                    else => return error.InvalidBinaryOperator,
                }
            },
            .Grouping => |grouping| {
                const inner_env = try Env.init(self.scratch(), env);
                for (grouping[0 .. grouping.len - 1]) |e| {
                    _ = try self.infer(inner_env, e);
                }
                return try self.infer(inner_env, grouping[grouping.len - 1]);
            },
            .List => |l| {
                if (l.len == 0) return try self.genericList();
                const t = try self.infer(env, l[0]);
                for (l[1..l.len]) |e| {
                    try self.unify(t, try self.infer(env, e));
                }
                return try self.list(t);
            },
            .Record => |r| {
                const entries = try self.scratch().alloc(RecordEntry, r.len);
                for (r, 0..) |e, i| entries[i] = .{ .key = e.key, .value = try self.infer(env, e.value) };
                return try self.record(entries);
            },
            .Access => |a| {
                const key = a.right;
                const lt = try self.infer(env, a.left);
                switch (lt.*) {
                    .Record => |r| {
                        if (findField(r, key)) |entry| return entry.value;
                        return error.FieldNotFound;
                    },
                    .Var => |v| {
                        if (findField(v.fields.items, key)) |f| return f.value;
                        const new_var = try self.variable();
                        try v.fields.append(self.compiler_arena, .{ .key = key, .value = new_var });
                        return new_var;
                    },
                    else => return error.InvalidLeftSideInAccess,
                }
            },
            .Match => |*match| try self.inferMatch(env, match),
            .If => |ifExpr| {
                const return_t = try self.variable();
                for (ifExpr.arms) |arm| {
                    try self.unify(try self.infer(env, arm.condition), c(.Boolean));
                    try self.unify(try self.infer(env, arm.then), return_t);
                }
                if (ifExpr.alt) |alt| {
                    try self.unify(try self.infer(env, alt), return_t);
                } else {
                    try self.unify(return_t, c(.Unit));
                }
                return return_t;
            },
            .Identifier => |name| try self.instantiate(try self.mustResolveIdentifier(env, expr, name)),
            .Function => |f| {
                const inner_env = try Env.init(self.scratch(), env);
                const infer_result = try self.inferFunction(inner_env, expr, &f);
                try self.type_map.put(self.compiler_arena, expr, infer_result.t);
                return infer_result.t;
            },
            .Option => |opt| {
                return switch (opt) {
                    .Some => |e| try self.option(try self.infer(env, e)),
                    .None => try self.option(try self.variable()),
                };
            },
            .Result => |res| {
                return switch (res) {
                    .Ok => |e| try self.result(try self.infer(env, e)),
                    .Err => |e| {
                        self.unify(try self.infer(env, e), c(.String)) catch |err| {
                            self.script_context.markSpan(e.span, "expected string as arg for Err", .{});
                            return err;
                        };
                        return try self.result(try self.variable());
                    },
                };
            },
            .String => c(.String),
            .Integer => c(.Integer),
            .Float => c(.Float),
            .Boolean => c(.Boolean),
            .Unit => c(.Unit),
        };
    }
};
