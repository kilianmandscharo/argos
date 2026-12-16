const std = @import("std");
const scanner = @import("scanner.zig");
const chunk = @import("chunk.zig");
const value = @import("value.zig");
const object = @import("object.zig");
const virtual_machine = @import("vm.zig");
const logging = @import("logging.zig");
const memory = @import("memory.zig");
const constants = @import("constants.zig");
const parser = @import("parser.zig");
const ast = @import("ast.zig");
const native = @import("native.zig");
const hm = @import("hm.zig");

pub const Function = struct {
    locals: std.ArrayList(Local),
    upvalues: std.ArrayList(Upvalue),
    scope_depth: u32,
    function: *object.ObjFunction,
    index: u8,
    compiler: *Compiler,
    tail_recursive: bool,

    const UINT8_COUNT = std.math.maxInt(u8) + 1;

    const Upvalue = struct {
        index: u8,
        is_local: bool,
    };

    const Local = struct {
        is_captured: bool,
        name: []const u8,
        depth: u32,
        params: ?[]const ast.FunctionParam = null,
    };

    pub fn init(compiler: *Compiler, index: u8, tail_recursive: bool) !*@This() {
        const function = try compiler.runtime_allocator.allocateFunction();
        const owned = try compiler.scratch().create(Function);
        owned.* = .{
            .locals = .empty,
            .upvalues = .empty,
            .scope_depth = 0,
            .function = function,
            .index = index,
            .compiler = compiler,
            .tail_recursive = tail_recursive,
        };
        return owned;
    }

    fn getDisplayName(self: *const Function) []const u8 {
        return self.getName() orelse "<lambda>";
    }

    fn getName(self: *const Function) ?[]const u8 {
        return if (self.function.name) |name| name.chars else null;
    }

    fn getLocal(self: *Function, index: u8) *Local {
        return &self.locals.items[index];
    }

    pub fn addLocal(self: *Function, name: []const u8, params: ?[]const ast.FunctionParam) !void {
        if (self.locals.items.len == UINT8_COUNT) {
            return error.TooManyVariables;
        }
        try self.locals.append(self.compiler.scratch(), .{
            .is_captured = false,
            .name = name,
            .depth = self.scope_depth,
            .params = params,
        });
    }

    pub fn findLocal(self: *Function, name: []const u8) ?Local {
        const index = self.resolveLocal(name);
        if (index) |i| return self.locals.items[i];
        if (self.getParent()) |parent| return parent.findLocal(name);
        return null;
    }

    pub fn resolveLocal(self: *Function, name: []const u8) ?u8 {
        var i = self.locals.items.len;
        while (i > 0) {
            i -= 1;
            const local = &self.locals.items[i];
            if (std.mem.eql(u8, name, local.name)) {
                return @intCast(i);
            }
        }
        return null;
    }

    fn getUpvalue(self: *Function, index: u8) *Local {
        return &self.locals.items[self.upvalues.items[index].index];
    }

    pub fn addUpvalue(self: *Function, index: u8, is_local: bool) !u8 {
        for (self.upvalues.items, 0..) |upvalue, i| {
            if (upvalue.index == index and upvalue.is_local == is_local) {
                return @intCast(i);
            }
        }
        if (self.upvalues.items.len == UINT8_COUNT) {
            return error.TooManyUpvalues;
        }
        try self.upvalues.append(self.compiler.scratch(), .{
            .is_local = is_local,
            .index = index,
        });
        self.function.upvalue_count += 1;
        return @intCast(self.upvalues.items.len - 1);
    }

    fn resolveUpvalue(self: *Function, name: []const u8) !?u8 {
        if (self.getParent()) |parent| {
            if (parent.resolveLocal(name)) |index| {
                parent.getLocal(index).is_captured = true;
                return try self.addUpvalue(index, true);
            }
            if (try parent.resolveUpvalue(name)) |index| {
                return try self.addUpvalue(index, false);
            }
        }
        return null;
    }

    fn getParent(self: Function) ?*Function {
        if (self.index == 0) return null;
        return self.compiler.functions.items[self.index - 1];
    }

    fn beginScope(self: *Function) void {
        self.scope_depth += 1;
        if (comptime constants.debug_compiler) {
            const name = self.getDisplayName();
            self.compiler.log("new scope depth for function {s} = {d}", .{ name, self.scope_depth });
        }
    }

    fn endScope(self: *Function) void {
        self.scope_depth -= 1;
        if (comptime constants.debug_compiler) {
            const name = self.getDisplayName();
            self.compiler.log("new scope depth for function {s} = {d}", .{ name, self.scope_depth });
        }
    }

    fn cleanupLocals(self: *Function) !void {
        var i = self.locals.items.len;
        const locals = self.locals.items;
        while (i > 0 and locals[i - 1].depth > self.scope_depth) {
            i -= 1;
            if (locals[i].is_captured) {
                try self.compiler.emitOp(.SwapCloseUpvalue);
            } else {
                try self.compiler.emitOp(.SwapPop);
            }
            _ = self.locals.pop();
        }
    }
};

pub const Compiler = struct {
    script_context: *virtual_machine.ScriptContext,
    functions: std.ArrayList(*Function),
    globals: std.StringHashMapUnmanaged(*object.Obj),
    debug_indent: usize = 0,
    type_map: hm.TypeChecker.TypeMap,
    var_map: std.AutoHashMapUnmanaged(*const hm.Type, *const hm.Type),
    scratch_arena: std.heap.ArenaAllocator,
    runtime_allocator: *memory.RuntimeAllocator,
    gc_alloc: std.mem.Allocator,
    compilation_done: bool,

    pub fn init(
        script_context: *virtual_machine.ScriptContext,
        runtime_allocator: *memory.RuntimeAllocator,
        gc_alloc: std.mem.Allocator,
    ) !Compiler {
        return .{
            .script_context = script_context,
            .functions = .empty,
            .globals = .empty,
            .type_map = .empty,
            .var_map = .empty,
            .scratch_arena = std.heap.ArenaAllocator.init(std.heap.page_allocator),
            .runtime_allocator = runtime_allocator,
            .gc_alloc = gc_alloc,
            .compilation_done = false,
        };
    }

    pub fn deinit(self: *Compiler) void {
        self.scratch_arena.deinit();
        self.compilation_done = true;
    }

    pub inline fn scratch(self: *Compiler) std.mem.Allocator {
        return self.scratch_arena.allocator();
    }

    fn log(self: *const Compiler, comptime fmt: []const u8, args: anytype) void {
        logging.log(fmt, args, .{
            .messageLevel = .Debug,
            .currentLevel = .Debug,
            .indent = self.debug_indent,
            .module = "Compiler",
        });
    }

    fn logColor(self: *const Compiler, comptime fmt: []const u8, args: anytype, color: logging.LogColor) void {
        logging.log(fmt, args, .{
            .messageLevel = .Debug,
            .currentLevel = .Debug,
            .indent = self.debug_indent,
            .module = "Compiler",
            .color = color,
        });
    }

    fn isDiscard(ident: []const u8) bool {
        return std.mem.eql(u8, ident, "_");
    }

    pub fn initNativeFunctions(self: *Compiler) !void {
        for (native.natives) |item| {
            try self.globals.put(self.gc_alloc, item.name, try self.runtime_allocator.allocateNative(item.function));
        }
    }

    pub fn addFunction(
        self: *Compiler,
        name: ?[]const u8,
        tail_recursive: bool,
        params: []const ast.FunctionParam,
    ) !*Function {
        const index = self.functions.items.len;
        var function = try Function.init(self, @intCast(index), tail_recursive);
        try function.locals.append(self.scratch(), .{
            .is_captured = false,
            .name = name orelse "",
            .depth = 0,
            .params = params,
        });
        try self.functions.append(self.scratch(), function);

        // allocate the string after appending the function so the gc does not collect the function
        if (name) |func_name| {
            const obj = try self.runtime_allocator.copyString(func_name);
            function.function.name = obj.asString();
        }

        return self.functions.items[index];
    }

    fn getFunction(self: *Compiler) *Function {
        return self.functions.items[self.functions.items.len - 1];
    }

    pub fn compile(self: *Compiler, program: *const ast.Expression) !*object.ObjFunction {
        try self.initNativeFunctions();

        var type_checker = hm.TypeChecker.init(self.scratch(), self.script_context);
        defer type_checker.deinit();

        const result = try type_checker.checkTypes(program);
        self.type_map = result.type_map;

        if (comptime constants.debug_compiler) {
            var it = result.type_map.iterator();
            self.log("Type Map:", .{});
            while (it.next()) |entry| {
                self.log("    {f} (0x{d}) = {f}", .{ entry.key_ptr.*, @intFromPtr(entry.key_ptr.*), entry.value_ptr.* });
            }
        }

        try self.compileExpression(program);
        const function = self.functions.pop().?;
        return function.function;
    }

    fn getType(self: *Compiler, expr: *const ast.Expression) *const hm.Type {
        if (comptime constants.debug_compiler) self.log("get type for {f} (0x{d})", .{ expr, @intFromPtr(expr) });
        if (self.type_map.get(expr)) |t| {
            return switch (t.*) {
                .Var => self.var_map.get(t).?.prune(),
                else => t,
            };
        }
        @panic("type not found");
    }

    fn identifierConstant(self: *Compiler, name: []const u8) !u16 {
        const obj = try self.runtime_allocator.copyString(name);
        return try self.makeConstant(value.wrapObj(obj));
    }

    fn emitJump(self: *Compiler, instruction: chunk.OpCode) !usize {
        try self.emitOp(instruction);
        try self.emitByte(0xff);
        try self.emitByte(0xff);
        return self.currentChunk().code.items.len - 2;
    }

    fn patchJump(self: *Compiler, offset: usize) !void {
        const cur_chunk = self.currentChunk();
        const jump = cur_chunk.code.items.len - offset - 2;
        if (jump > std.math.maxInt(u16)) {
            return error.JumpTooLarge;
        }
        const bytes = chunk.indexToU16(jump);
        cur_chunk.code.items[offset] = bytes[0];
        cur_chunk.code.items[offset + 1] = bytes[1];
    }

    fn emitConstant(self: *Compiler, val: value.Value) !void {
        try self.currentChunk().writeConstant(self.gc_alloc, val, 0);
    }

    fn makeConstant(self: *Compiler, val: value.Value) !u16 {
        return try self.currentChunk().addConstant(self.gc_alloc, val);
    }

    fn currentChunk(self: *Compiler) *chunk.Chunk {
        return &self.getFunction().function.chunk;
    }

    fn emitOpU8(self: *Compiler, first: chunk.OpCode, second: u8) !void {
        try self.emitOp(first);
        try self.emitByte(second);
    }

    fn emitOpU16(self: *Compiler, first: chunk.OpCode, second: u16) !void {
        try self.emitOp(first);
        try self.emitU16(second);
    }

    fn emitByte(self: *Compiler, byte: u8) !void {
        try self.currentChunk().write(self.gc_alloc, chunk.OpByte{ .Byte = byte }, 0);
    }

    fn emitU16(self: *Compiler, index: usize) !void {
        const bytes = chunk.indexToU16(index);
        try self.emitByte(bytes[0]);
        try self.emitByte(bytes[1]);
    }

    fn emitOp(self: *Compiler, op: chunk.OpCode) !void {
        try self.currentChunk().write(self.gc_alloc, chunk.OpByte{ .Op = op }, 0);
    }

    fn emitOpCodes(self: *Compiler, a: chunk.OpCode, b: chunk.OpCode) !void {
        try self.currentChunk().write(self.gc_alloc, chunk.OpByte{ .Op = a }, 0);
        try self.currentChunk().write(self.gc_alloc, chunk.OpByte{ .Op = b }, 0);
    }

    fn errorAt(self: *Compiler, span: ast.Span, comptime message: []const u8) anyerror {
        self.script_context.markSpan(span, message, .{});
        return error.CompileError;
    }

    fn compileIdentifier(self: *Compiler, name: []const u8) !void {
        if (self.getFunction().resolveLocal(name)) |index| {
            try self.emitOpU8(.GetLocal, index);
        } else if (try self.getFunction().resolveUpvalue(name)) |index| {
            try self.emitOpU8(.GetUpvalue, index);
        } else if (self.globals.get(name)) |func_obj| {
            try self.emitConstant(value.wrapObj(func_obj));
        } else {
            @panic("type checker messed up");
        }
    }

    fn compileFunction(self: *Compiler, function: *const ast.Function, tail_recursive: bool) !void {
        const name = if (function.name) |name| name else null;
        var new_function = try self.addFunction(name, tail_recursive, function.params);

        if (comptime constants.debug_compiler) {
            self.log("added new function, current function stack:", .{});
            for (self.functions.items) |func| {
                self.log("{s}", .{func.getDisplayName()});
            }
        }

        new_function.beginScope();

        for (function.params) |*param| {
            switch (param.*) {
                .Required => |param_name| {
                    new_function.function.arity += 1;
                    if (new_function.function.arity > 255) {
                        return error.TooManyParams;
                    }
                    try new_function.addLocal(param_name, null);
                },
                .Default => |*default_param| {
                    new_function.function.arity += 1;
                    if (new_function.function.arity > 255) {
                        return error.TooManyParams;
                    }
                    try new_function.addLocal(default_param.name, null);
                },
            }
        }

        try self.compileExpression(function.body);
        try self.emitOp(.Return);

        new_function.endScope();

        if (comptime constants.debug_disassemble) {
            const func_name = new_function.getDisplayName();
            self.log("Finished compiling {s}", .{func_name});
            new_function.function.chunk.disassemble(func_name);
        }

        if (new_function.index > 0) {
            const compiled_function = self.functions.pop().?;

            if (compiled_function.upvalues.items.len > 0) {
                const constant = try self.makeConstant(value.wrapObj(&compiled_function.function.obj));
                try self.emitOpU16(.Closure, constant);
            } else {
                try self.emitConstant(value.wrapObj(&compiled_function.function.obj));
            }

            for (compiled_function.upvalues.items) |upvalue| {
                try self.emitByte(@intFromBool(upvalue.is_local));
                try self.emitByte(upvalue.index);
            }
        } else {
            try self.emitConstant(value.wrapObj(&new_function.function.obj));
        }
    }

    fn compileArgs(self: *Compiler, params: ?[]const ast.FunctionParam, args: []const *const ast.Expression) !void {
        for (args) |arg| {
            try self.compileExpression(arg);
        }
        if (params) |p| {
            for (p[args.len..]) |param| {
                try self.compileExpression(param.Default.value);
            }
        }
    }

    fn compileCall(self: *Compiler, call: *const ast.Call) !void {
        var count = call.args.len;

        var params: ?[]const ast.FunctionParam = null;
        switch (call.function.data) {
            .Function => |f| {
                params = f.params;
            },
            .Identifier => |name| {
                const search_name = try self.getGenericIdentifierName(call.function, name) orelse name;
                const local = self.getFunction().findLocal(search_name);
                if (local) |l| {
                    params = l.params;
                }
            },
            else => {},
        }

        if (params) |p| {
            count = p.len;
        }

        if (count == 255) {
            return self.errorAt(call.function.span, "can't have more than 255 arguments");
        }

        const func_t = self.getType(call.function);

        const current_function = self.getFunction();
        if (constants.debug_compiler) self.logColor("function {s} is tail_recursive: {}", .{ current_function.getDisplayName(), current_function.tail_recursive }, .Green);

        if (isRecursiveCall(current_function, call) and current_function.tail_recursive) {
            try self.compileArgs(params, call.args);
            try self.emitOpU8(.TailCall, @intCast(count));
        } else {
            if (func_t.Func.is_generic and !func_t.Func.is_native) {
                try self.compileIdentifier(try self.getGenericFunctionName(call.function.data.Identifier, func_t));
            } else {
                try self.compileExpression(call.function);
            }
            try self.compileArgs(params, call.args);
            try self.emitOpU8(.Call, @intCast(count));
        }
    }

    fn getGenericFunctionName(self: *Compiler, name: []const u8, t: *const hm.Type) ![]const u8 {
        var buf: std.Io.Writer.Allocating = .init(self.scratch());
        try buf.writer.print("{s}", .{name});
        for (t.Func.from) |param| {
            try buf.writer.print("_{f}", .{param});
        }
        return buf.written();
    }

    fn getGenericIdentifierName(self: *Compiler, expr: *const ast.Expression, name: []const u8) !?[]const u8 {
        if (self.type_map.get(expr)) |t| {
            if (t.* == .Func and t.Func.is_generic and !t.Func.is_native) {
                const generic_name = try self.getGenericFunctionName(name, t);
                return generic_name;
            }
        }
        return null;
    }

    fn compileDeclaration(self: *Compiler, declaration: *const ast.Declaration) !void {
        if (declaration.right.data != .Function) {
            try self.compileExpression(declaration.right);
            try self.getFunction().addLocal(declaration.left, null);
            try self.emitOp(.Unit);
            return;
        }

        const function = declaration.right.data.Function;
        const t = self.type_map.get(declaration.right).?;
        const func_t = t.Func;
        const tail_recursive = isTailRecursive(&function);

        if (constants.debug_compiler) self.log("function is_generic: {}", .{func_t.is_generic});

        if (!func_t.is_generic) {
            try self.compileFunction(&function, tail_recursive);
            try self.getFunction().addLocal(declaration.left, function.params);
            try self.emitOp(.Unit);
            return;
        }

        for (func_t.resolved.items) |resolved_t| {
            for (0..func_t.from.len) |i| {
                const generic_param = func_t.from[i].prune();
                const resolved_param = resolved_t.Func.from[i].prune();

                if (generic_param.* == .Var) {
                    try self.var_map.put(self.scratch(), generic_param, resolved_param);
                    for (generic_param.Var.fields.items, 0..) |field, y| {
                        switch (resolved_param.*) {
                            .Record => |r| try self.var_map.put(self.scratch(), field.value, r[y].value),
                            else => return error.ExpectedRecordType,
                        }
                    }
                }
            }

            if (comptime constants.debug_compiler) {
                self.log("Var map for function '{s}':", .{declaration.left});
                var it = self.var_map.iterator();
                while (it.next()) |entry| self.log("    {f} = {f}", .{ entry.key_ptr.*, entry.value_ptr.* });
            }

            try self.compileFunction(&function, tail_recursive);
            self.var_map.clearRetainingCapacity();

            try self.getFunction().addLocal(try self.getGenericFunctionName(function.name.?, resolved_t), function.params);
        }

        try self.emitOp(.Unit);
    }

    fn compileMatchArmWithVar(self: *Compiler, arm: *const ast.MatchArm, name: []const u8) !void {
        if (!isDiscard(name)) {
            const currentFunction = self.getFunction();
            currentFunction.beginScope();
            try currentFunction.addLocal(name, null);
            try self.compileExpression(arm.expression);
            currentFunction.endScope();
            try currentFunction.cleanupLocals();
        } else {
            try self.compileExpression(arm.expression);
        }
    }

    fn compileMatch(self: *Compiler, match: *const ast.Match) !void {
        try self.compileExpression(match.target);

        var end_jumps: std.ArrayList(usize) = .empty;
        var found_else = false;

        for (match.arms) |arm| {
            if (arm.pattern.data == .Identifier and std.mem.eql(u8, arm.pattern.data.Identifier, "_")) {
                try self.emitOp(.Pop);
                try self.compileExpression(arm.expression);
                found_else = true;
                break;
            }

            if (arm.pattern.data == .Option and arm.pattern.data.Option == .Some) {
                switch (arm.pattern.data.Option.Some.data) {
                    .Identifier => |name| {
                        try self.emitOp(.IsSome);
                        const then_jump = try self.emitJump(.JumpIfFalse);

                        try self.emitOp(.Pop);
                        try self.emitOp(.UnwrapOption);
                        try self.compileMatchArmWithVar(&arm, name);
                        try end_jumps.append(self.scratch(), try self.emitJump(.Jump));

                        try self.patchJump(then_jump);
                        try self.emitOp(.Pop);

                        continue;
                    },
                    else => {},
                }
            }

            if (arm.pattern.data == .Result) {
                const isOk = arm.pattern.data.Result == .Ok;
                const expr = switch (arm.pattern.data.Result) {
                    .Ok => |e| e,
                    .Err => |e| e,
                };
                switch (expr.data) {
                    .Identifier => |name| {
                        if (isOk) {
                            try self.emitOp(.IsOk);
                        } else {
                            try self.emitOpCodes(.IsOk, .Not);
                        }

                        const then_jump = try self.emitJump(.JumpIfFalse);

                        try self.emitOp(.Pop);
                        try self.emitOp(.UnwrapResult);
                        try self.compileMatchArmWithVar(&arm, name);
                        try end_jumps.append(self.scratch(), try self.emitJump(.Jump));

                        try self.patchJump(then_jump);
                        try self.emitOp(.Pop);

                        continue;
                    },
                    else => {},
                }
            }

            if (arm.pattern.data == .List and arm.pattern.data.List.len == 0) {
                try self.emitOp(.IsEmpty);
                const jump = try self.emitJump(.JumpIfFalse);

                try self.emitOp(.Pop);
                try self.emitOp(.Pop);

                try self.compileExpression(arm.expression);

                try end_jumps.append(self.scratch(), try self.emitJump(.Jump));

                try self.patchJump(jump);
                try self.emitOp(.Pop);

                continue;
            }

            if (arm.pattern.data == .Binary and arm.pattern.data.Binary.operator == .Cons) {
                const cons = arm.pattern.data.Binary;
                if (cons.left.data != .Identifier) {
                    return self.errorAt(arm.pattern.span, "expect identifier on left side of cons pattern");
                }
                if (cons.right.data != .Identifier) {
                    return self.errorAt(arm.pattern.span, "expect identifier on right side of cons pattern");
                }

                try self.emitOp(.IsEmpty);
                try self.emitOp(.Not);
                const jump = try self.emitJump(.JumpIfFalse);

                try self.emitOp(.Pop);
                try self.emitOp(.CloneAndPopFirst);

                const currentFunction = self.getFunction();
                currentFunction.beginScope();
                try currentFunction.addLocal(cons.left.data.Identifier, null);
                try currentFunction.addLocal(cons.right.data.Identifier, null);
                try self.compileExpression(arm.expression);
                currentFunction.endScope();
                try currentFunction.cleanupLocals();

                try end_jumps.append(self.scratch(), try self.emitJump(.Jump));

                try self.patchJump(jump);
                try self.emitOp(.Pop);

                continue;
            }

            try self.compileExpression(arm.pattern);

            const then_jump = try self.emitJump(.JumpIfNotEq);

            try self.emitOp(.Pop);
            try self.emitOp(.Pop);

            try self.compileExpression(arm.expression);

            try end_jumps.append(self.scratch(), try self.emitJump(.Jump));

            try self.patchJump(then_jump);
            try self.emitOp(.Pop);
        }

        if (!found_else) {
            try self.emitOp(.Pop);
            try self.emitOp(.Unit);
        }

        for (end_jumps.items) |jump| {
            try self.patchJump(jump);
        }
    }

    fn compileExpression(self: *Compiler, expr: *const ast.Expression) anyerror!void {
        if (comptime constants.debug_compiler) {
            self.log("compiling {f}", .{expr});
            self.debug_indent += 1;
        }

        switch (expr.data) {
            .Declaration => |*declaration| {
                try self.compileDeclaration(declaration);
            },
            .Identifier => |name| {
                if (try self.getGenericIdentifierName(expr, name)) |generic_name| {
                    try self.compileIdentifier(generic_name);
                    return;
                }
                try self.compileIdentifier(name);
            },
            .String => |string| {
                var buf: std.Io.Writer.Allocating = .init(self.scratch());
                var i: usize = 0;
                while (i < string.len) : (i += 1) {
                    if (i < string.len - 1 and string[i] == '\\' and string[i + 1] == 'n') {
                        try buf.writer.writeByte('\n');
                        i += 1;
                    } else {
                        try buf.writer.writeByte(string[i]);
                    }
                }
                try self.emitConstant(value.wrapObj(try self.runtime_allocator.copyString(buf.written())));
            },
            .Integer => |integer| {
                try self.emitConstant(value.wrapInt(integer));
            },
            .Float => |float| {
                try self.emitConstant(value.wrapFloat(float));
            },
            .Boolean => |boolean| {
                if (boolean) try self.emitOp(.True) else try self.emitOp(.False);
            },
            .Unit => {
                try self.emitOp(.Unit);
            },
            .Unary => |unary| {
                try self.compileExpression(unary.right);
                switch (unary.operator) {
                    .Minus => {
                        switch (self.getType(unary.right).Const) {
                            .Integer => try self.emitOp(.NegateInt),
                            .Float => try self.emitOp(.NegateFloat),
                            else => return error.InvalidTypeForNegate,
                        }
                    },
                    .Bang => try self.emitOp(.Not),
                    .Tilde => try self.emitOp(.BitwiseNot),
                    else => unreachable,
                }
            },
            .Postfix => |postfix| {
                switch (postfix.operator) {
                    .Question => {
                        try self.compileExpression(postfix.left);

                        switch (self.getType(postfix.left).*) {
                            .Option => {
                                try self.emitOp(.IsSome);
                                const false_jump = try self.emitJump(.JumpIfFalse);

                                try self.emitOp(.Pop);
                                try self.emitOp(.UnwrapOption);

                                const true_jump = try self.emitJump(.Jump);

                                try self.patchJump(false_jump);
                                try self.emitOp(.Pop);
                                try self.emitOp(.Return);

                                try self.patchJump(true_jump);
                            },
                            .Result => {
                                try self.emitOp(.IsOk);
                                const false_jump = try self.emitJump(.JumpIfFalse);

                                try self.emitOp(.Pop);
                                try self.emitOp(.UnwrapResult);

                                const true_jump = try self.emitJump(.Jump);

                                try self.patchJump(false_jump);
                                try self.emitOp(.Pop);
                                try self.emitOp(.Return);

                                try self.patchJump(true_jump);
                            },
                            else => return error.InvalidTypeInTry,
                        }
                    },
                    else => return error.InvalidPostfixOperator,
                }
            },
            .Binary => |binary| {
                try self.compileExpression(binary.left);

                if (binary.operator == .And) {
                    const end_jump = try self.emitJump(.JumpIfFalse);
                    try self.emitOp(.Pop);
                    try self.compileExpression(binary.right);
                    try self.patchJump(end_jump);
                } else if (binary.operator == .Or) {
                    const else_jump = try self.emitJump(.JumpIfFalse);
                    const end_jump = try self.emitJump(.Jump);
                    try self.patchJump(else_jump);
                    try self.emitOp(.Pop);
                    try self.compileExpression(binary.right);
                    try self.patchJump(end_jump);
                } else {
                    try self.compileExpression(binary.right);
                    switch (binary.operator) {
                        .Plus => switch (self.getType(binary.left).*) {
                            .Const => |c| {
                                switch (c) {
                                    .Integer => try self.emitOp(.AddInt),
                                    .Float => try self.emitOp(.AddFloat),
                                    .String => try self.emitOp(.ConcatString),
                                    else => return error.InvalidTypeForAdd,
                                }
                            },
                            .List => try self.emitOp(.ConcatList),
                            else => return error.InvalidTypeForAdd,
                        },
                        .Minus => switch (self.getType(binary.left).Const) {
                            .Integer => try self.emitOp(.SubtractInt),
                            .Float => try self.emitOp(.SubtractFloat),
                            else => return error.InvalidTypeForSubtract,
                        },
                        .Asterisk => switch (self.getType(binary.left).Const) {
                            .Integer => try self.emitOp(.MultiplyInt),
                            .Float => try self.emitOp(.MultiplyFloat),
                            else => return error.InvalidTypeForMultiply,
                        },
                        .Slash => switch (self.getType(binary.left).Const) {
                            .Integer => try self.emitOp(.DivideInt),
                            .Float => try self.emitOp(.DivideFloat),
                            else => return error.InvalidTypeForDivide,
                        },
                        .Eq => try self.emitOp(.Equal),
                        .NotEq => try self.emitOpCodes(.Equal, .Not),
                        .Gt => switch (self.getType(binary.left).Const) {
                            .Integer => try self.emitOp(.GreaterInt),
                            .Float => try self.emitOp(.GreaterFloat),
                            .String => try self.emitOp(.GreaterString),
                            else => return error.InvalidTypeForGreater,
                        },
                        .GtOrEq => switch (self.getType(binary.left).Const) {
                            .Integer => try self.emitOpCodes(.LessInt, .Not),
                            .Float => try self.emitOpCodes(.LessFloat, .Not),
                            .String => try self.emitOpCodes(.LessString, .Not),
                            else => return error.InvalidTypeForGreaterOrEqual,
                        },
                        .Lt => switch (self.getType(binary.left).Const) {
                            .Integer => try self.emitOp(.LessInt),
                            .Float => try self.emitOp(.LessFloat),
                            .String => try self.emitOp(.LessString),
                            else => return error.InvalidTypeForLess,
                        },
                        .LtOrEq => switch (self.getType(binary.left).Const) {
                            .Integer => try self.emitOpCodes(.GreaterInt, .Not),
                            .Float => try self.emitOpCodes(.GreaterFloat, .Not),
                            .String => try self.emitOpCodes(.GreaterString, .Not),
                            else => return error.InvalidTypeForLessOrEqual,
                        },
                        .Ampersand => try self.emitOp(.BitwiseAnd),
                        .Pipe => try self.emitOp(.BitwiseOr),
                        .Caret => try self.emitOp(.BitwiseXor),
                        .LeftShift => try self.emitOp(.LeftShift),
                        .RightShift => try self.emitOp(.RightShift),
                        .Percent => switch (self.getType(binary.left).Const) {
                            .Integer => try self.emitOp(.ModInt),
                            .Float => try self.emitOp(.ModFloat),
                            else => return error.InvalidTypeForMod,
                        },
                        .Cons => try self.emitOp(.Cons),
                        else => @panic("unknown operator"),
                    }
                }
            },
            .Grouping => |grouping| {
                var function = self.getFunction();
                if (comptime constants.debug_compiler) {
                    self.log("entering grouping in fn {s}", .{function.getDisplayName()});
                }

                function.beginScope();

                for (grouping, 0..) |item, i| {
                    try self.compileExpression(item);
                    const is_last = i == grouping.len - 1;
                    if (!is_last) {
                        try self.emitOp(.Pop);
                    }
                }

                if (comptime constants.debug_compiler) {
                    self.log("leaving grouping for fn {s}", .{function.getDisplayName()});
                }

                function.endScope();
                try function.cleanupLocals();
            },
            .Function => |*function| {
                try self.compileFunction(function, false);
            },
            .Call => |*call| {
                try self.compileCall(call);
            },
            .List => |list| {
                for (list) |item| {
                    try self.compileExpression(item);
                }
                const new_list = try self.runtime_allocator.allocateList();
                try self.emitConstant(value.wrapObj(&new_list.obj));
                try self.emitOpU16(.ListInit, @intCast(list.len));
            },
            .Match => |*match| try self.compileMatch(match),
            .If => |ifExpr| {
                var end_jumps: std.ArrayList(usize) = .empty;

                for (ifExpr.arms) |arm| {
                    try self.compileExpression(arm.condition);

                    const then_jump = try self.emitJump(.JumpIfFalse);

                    try self.emitOp(.Pop);
                    try self.compileExpression(arm.then);

                    try end_jumps.append(self.scratch(), try self.emitJump(.Jump));

                    try self.patchJump(then_jump);
                    try self.emitOp(.Pop);
                }

                if (ifExpr.alt) |alt| {
                    try self.compileExpression(alt);
                } else {
                    try self.emitOp(.Unit);
                }

                for (end_jumps.items) |jump| {
                    try self.patchJump(jump);
                }
            },
            .Record => |record| {
                for (record) |field| try self.compileExpression(field.value);
                try self.emitOpU16(.RecordInit, @intCast(record.len));
            },
            .Access => |access| {
                const t = self.getType(access.left);
                var index: usize = 0;
                for (t.Record, 0..) |field, i| {
                    if (std.mem.eql(u8, access.right, field.key)) {
                        index = i;
                        break;
                    }
                }
                try self.compileExpression(access.left);
                try self.emitOpU16(.Access, @intCast(index));
            },
            .Option => |option| {
                switch (option) {
                    .Some => |e| {
                        try self.compileExpression(e);
                        try self.emitOp(.SomeInit);
                    },
                    .None => try self.emitConstant(value.valueNone()),
                }
            },
            .Result => |res| {
                switch (res) {
                    .Ok => |e| {
                        try self.compileExpression(e);
                        try self.emitOp(.OkInit);
                    },
                    .Err => |e| {
                        try self.compileExpression(e);
                        try self.emitOp(.ErrInit);
                    },
                }
            },
        }

        if (comptime constants.debug_compiler) self.debug_indent -= 1;
    }

    pub fn isRecursiveCall(function: *const Function, call: *const ast.Call) bool {
        if (function.getName()) |name| {
            if (call.function.data != .Identifier) return false;
            return std.mem.eql(u8, name, call.function.data.Identifier);
        }
        return false;
    }

    pub fn isTailRecursive(function: *const ast.Function) bool {
        if (function.name) |function_name| {
            return checkTail(function_name, function.body, true);
        }
        return false;
    }

    fn checkTail(function_name: []const u8, expr: *const ast.Expression, in_tail: bool) bool {
        return switch (expr.data) {
            .Call => |call| {
                for (call.args) |arg| {
                    if (!checkTail(function_name, arg, false)) return false;
                }
                if (call.function.data == .Identifier and
                    std.mem.eql(u8, call.function.data.Identifier, function_name))
                {
                    return in_tail;
                }
                return true;
            },
            .Declaration => |declaration| {
                return checkTail(function_name, declaration.right, false);
            },
            .Unary => |unary| {
                return checkTail(function_name, unary.right, false);
            },
            .Postfix => |postfix| {
                return checkTail(function_name, postfix.left, false);
            },
            .Binary => |binary| {
                return checkTail(function_name, binary.left, false) and
                    checkTail(function_name, binary.right, false);
            },
            .Grouping => |grouping| {
                for (grouping, 0..) |item, i| {
                    const tail = if (i == grouping.len - 1) in_tail else false;
                    if (!checkTail(function_name, item, tail)) return false;
                }
                return true;
            },
            .List => |list| {
                for (list) |item| {
                    if (!checkTail(function_name, item, false)) return false;
                }
                return true;
            },
            .Match => |match| {
                if (!checkTail(function_name, match.target, false)) return false;
                for (match.arms) |arm| {
                    if (!checkTail(function_name, arm.pattern, false)) return false;
                    if (!checkTail(function_name, arm.expression, in_tail)) return false;
                }
                return true;
            },
            .If => |ifExpr| {
                for (ifExpr.arms) |arm| {
                    if (!checkTail(function_name, arm.condition, false)) return false;
                    if (!checkTail(function_name, arm.then, in_tail)) return false;
                }
                if (ifExpr.alt) |alt| {
                    if (!checkTail(function_name, alt, in_tail)) return false;
                }
                return true;
            },
            .Function => |function| {
                return checkTail(function_name, function.body, false);
            },
            .Option => |option| return switch (option) {
                .Some => |e| checkTail(function_name, e, false),
                .None => true,
            },
            .Result => |res| return switch (res) {
                .Ok => |e| checkTail(function_name, e, false),
                .Err => |e| checkTail(function_name, e, false),
            },
            .Record => |record| {
                for (record) |field| if (!checkTail(function_name, field.value, in_tail)) return false;
                return true;
            },
            .Access => false,
            .Identifier,
            .String,
            .Integer,
            .Float,
            .Boolean,
            .Unit,
            => return true,
        };
    }
};
