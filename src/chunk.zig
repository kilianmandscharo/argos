const std = @import("std");
const value = @import("value.zig");
const logging = @import("logging.zig");

fn logDebug(comptime fmt: []const u8, args: anytype) void {
    logging.log(fmt, args, .{
        .module = "Chunk",
    });
}

pub const OpCode = enum(u8) {
    Return,
    Constant,

    NegateInt,
    NegateFloat,

    Cons,

    AddInt,
    AddFloat,
    ConcatString,
    ConcatList,

    SubtractInt,
    SubtractFloat,

    MultiplyInt,
    MultiplyFloat,

    DivideInt,
    DivideFloat,

    Unit,
    True,
    False,
    Not,
    Equal,

    GreaterInt,
    GreaterFloat,
    GreaterString,

    LessInt,
    LessFloat,
    LessString,

    ModInt,
    ModFloat,

    Pop,
    SwapPop,
    GetLocal,
    JumpIfFalse,
    JumpIfTrue,
    JumpIfNotEq,
    JumpIfEq,
    Jump,
    IsEmpty,
    Call,
    TailCall,
    Closure,
    GetUpvalue,
    SwapCloseUpvalue,
    BitwiseAnd,
    BitwiseOr,
    BitwiseXor,
    BitwiseNot,

    LeftShift,
    RightShift,
    CloneAndPopFirst,
    ListInit,
    SomeInit,
    OkInit,
    ErrInit,
    RecordInit,
    Access,
    UnwrapOption,
    UnwrapResult,
    IsOk,
    IsSome,
};

pub const OpByte = union(enum) {
    Byte: u8,
    Op: OpCode,
};

pub const Chunk = struct {
    code: std.ArrayList(u8),
    constants: std.ArrayList(value.Value),
    lines: std.ArrayList(usize),

    pub fn init() Chunk {
        return Chunk{
            .code = .empty,
            .constants = .empty,
            .lines = .empty,
        };
    }

    pub fn deinit(self: *Chunk, gc_alloc: std.mem.Allocator) void {
        self.code.deinit(gc_alloc);
        self.constants.deinit(gc_alloc);
        self.lines.deinit(gc_alloc);
    }

    pub fn write(self: *Chunk, gc_alloc: std.mem.Allocator, op_byte: OpByte, line: usize) !void {
        switch (op_byte) {
            .Byte => |byte| {
                try self.code.append(gc_alloc, byte);
            },
            .Op => |op| {
                try self.code.append(gc_alloc, @backingInt(op));
            },
        }
        try self.lines.append(gc_alloc, line);
    }

    pub fn writeConstant(self: *Chunk, gc_alloc: std.mem.Allocator, val: value.Value, line: usize) !void {
        const constant = try self.addConstant(gc_alloc, val);
        const bytes = indexToU16(constant);
        try self.write(gc_alloc, OpByte{ .Op = .Constant }, line);
        try self.write(gc_alloc, OpByte{ .Byte = bytes[0] }, line);
        try self.write(gc_alloc, OpByte{ .Byte = bytes[1] }, line);
    }

    pub fn addConstant(self: *Chunk, gc_alloc: std.mem.Allocator, val: value.Value) !u16 {
        try self.constants.append(gc_alloc, val);
        return @intCast(self.constants.items.len - 1);
    }

    pub fn disassemble(self: *Chunk, name: []const u8) void {
        logDebug("== {s} ==", .{name});
        var offset: usize = 0;
        while (offset < self.code.items.len) {
            offset = self.disassembleInstruction(offset);
        }
    }

    pub fn disassembleInstruction(self: *Chunk, offset: usize) usize {
        std.debug.print("{d:0>4} ", .{offset});
        if (offset > 0 and self.lines.items[offset] == self.lines.items[offset - 1]) {
            std.debug.print("   | ", .{});
        } else {
            std.debug.print("{d:4} ", .{self.lines.items[offset]});
        }
        switch (@as(OpCode, @fromBackingInt(@intCast(self.code.items[offset])))) {
            .Return => return simpleInstruction("OP_RETURN", offset),
            .Cons => return simpleInstruction("OP_CONS", offset),
            .AddInt => return simpleInstruction("OP_ADD_INT", offset),
            .AddFloat => return simpleInstruction("OP_ADD_FLOAT", offset),
            .ConcatString => return simpleInstruction("OP_CONCAT_STRING", offset),
            .ConcatList => return simpleInstruction("OP_CONCAT_LIST", offset),
            .SubtractInt => return simpleInstruction("OP_SUBTRACT_INT", offset),
            .SubtractFloat => return simpleInstruction("OP_SUBTRACT_FLOAT", offset),
            .MultiplyInt => return simpleInstruction("OP_MULTIPLY_INT", offset),
            .MultiplyFloat => return simpleInstruction("OP_MULTIPLY_FLOAT", offset),
            .DivideInt => return simpleInstruction("OP_DIVIDE_INT", offset),
            .DivideFloat => return simpleInstruction("OP_DIVIDE_FLOAT", offset),
            .NegateInt => return simpleInstruction("OP_NEGATE_INT", offset),
            .NegateFloat => return simpleInstruction("OP_NEGATE_FLOAT", offset),
            .True => return simpleInstruction("OP_TRUE", offset),
            .False => return simpleInstruction("OP_FALSE", offset),
            .Unit => return simpleInstruction("OP_UNIT", offset),
            .Not => return simpleInstruction("OP_NOT", offset),
            .GreaterInt => return simpleInstruction("OP_GREATER_INT", offset),
            .GreaterFloat => return simpleInstruction("OP_GREATER_FLOAT", offset),
            .GreaterString => return simpleInstruction("OP_GREATER_STRING", offset),
            .LessInt => return simpleInstruction("OP_LESS_INT", offset),
            .LessFloat => return simpleInstruction("OP_LESS_FLOAT", offset),
            .LessString => return simpleInstruction("OP_LESS_STRING", offset),
            .Equal => return simpleInstruction("OP_EQUAL", offset),
            .Pop => return simpleInstruction("OP_POP", offset),
            .SwapPop => return simpleInstruction("OP_SWAP_POP", offset),
            .IsEmpty => return simpleInstruction("OP_IS_EMPTY", offset),
            .Constant => return constantInstruction(self, "OP_CONSTANT", offset),
            .GetLocal => return byteInstruction(self, "OP_GET_LOCAL", offset),
            .JumpIfFalse => return jumpByteInstruction(self, "OP_JUMP_IF_FALSE", offset, 1),
            .JumpIfTrue => return jumpByteInstruction(self, "OP_JUMP_IF_TRUE", offset, 1),
            .JumpIfNotEq => return jumpByteInstruction(self, "OP_JUMP_IF_NOT_EQ", offset, 1),
            .JumpIfEq => return jumpByteInstruction(self, "OP_JUMP_IF_EQ", offset, 1),
            .Jump => return jumpByteInstruction(self, "OP_JUMP", offset, 1),
            .Call => return byteInstruction(self, "OP_CALL", offset),
            .TailCall => return byteInstruction(self, "OP_TAIL_CALL", offset),
            .GetUpvalue => return byteInstruction(self, "OP_GET_UPVALUE", offset),
            .Access => return byteInstruction(self, "OP_ACCESS", offset),
            .UnwrapOption => return simpleInstruction("OP_UNWRAP_OPTION", offset),
            .UnwrapResult => return simpleInstruction("OP_UNWRAP_RESULT", offset),
            .IsOk => return simpleInstruction("OP_IS_OK", offset),
            .IsSome => return simpleInstruction("OP_IS_SOME", offset),
            .SwapCloseUpvalue => return simpleInstruction("OP_SWAP_CLOSE_UPVALUE", offset),
            .CloneAndPopFirst => return simpleInstruction("OP_CLONE_AND_POP_FIRST", offset),
            .ListInit => return twoByteInstruction(self, "OP_LIST_INIT", offset),
            .SomeInit => return simpleInstruction("OP_SOME_INIT", offset),
            .OkInit => return simpleInstruction("OP_OK_INIT", offset),
            .ErrInit => return simpleInstruction("OP_ERR_INIT", offset),
            .RecordInit => return twoByteInstruction(self, "OP_RECORD_INIT", offset),
            .BitwiseAnd => return simpleInstruction("OP_BITWISE_AND", offset),
            .BitwiseOr => return simpleInstruction("OP_BITWISE_OR", offset),
            .BitwiseXor => return simpleInstruction("OP_BITWISE_XOR", offset),
            .BitwiseNot => return simpleInstruction("OP_BITWISE_NOT", offset),
            .ModInt => return simpleInstruction("OP_MOD_INT", offset),
            .ModFloat => return simpleInstruction("OP_MOD_FLOAT", offset),
            .LeftShift => return simpleInstruction("OP_LEFT_SHIFT", offset),
            .RightShift => return simpleInstruction("OP_RIGHT_SHIFT", offset),
            .Closure => {
                var curr_offset = offset;
                const constant = u16ToIndex(
                    self.code.items[curr_offset + 1],
                    self.code.items[curr_offset + 2],
                );
                curr_offset += 4;
                const val = self.constants.items[constant];
                const function = val.asObj().asFunction();
                std.debug.print("{s:<18}{d:4} {f}\n", .{ "OP_CLOSURE", constant, val });
                for (0..function.upvalue_count) |_| {
                    const is_local = if (self.code.items[curr_offset] == 1) "local" else "upvalue";
                    curr_offset += 1;
                    const index = self.code.items[curr_offset];
                    curr_offset += 1;
                    std.debug.print("{d:0>4}    | {s:<23}{s}{d:4}\n", .{ curr_offset - 2, "", is_local, index });
                }
                return curr_offset;
            },
        }
    }
};

pub inline fn indexToU16(index: usize) [2]u8 {
    return .{
        @intCast((index >> 8) & 0xFF),
        @intCast((index & 0xFF)),
    };
}

pub inline fn u16ToIndex(first: u8, second: u8) usize {
    return (@as(usize, @intCast(first)) << 8) | (@as(usize, @intCast(second)));
}

fn simpleInstruction(name: []const u8, offset: usize) usize {
    std.debug.print("{s}\n", .{name});
    return offset + 1;
}

fn constantInstruction(chunk: *Chunk, name: []const u8, offset: usize) usize {
    const constant = u16ToIndex(
        chunk.code.items[offset + 1],
        chunk.code.items[offset + 2],
    );
    const val = chunk.constants.items[constant];
    std.debug.print("{s:<18}{d:4} {f}\n", .{ name, constant, val });
    return offset + 3;
}

fn twoByteInstruction(chunk: *Chunk, name: []const u8, offset: usize) usize {
    const index = u16ToIndex(
        chunk.code.items[offset + 1],
        chunk.code.items[offset + 2],
    );
    std.debug.print("{s:<18}{d:4}\n", .{ name, index });
    return offset + 3;
}

fn byteInstruction(chunk: *Chunk, name: []const u8, offset: usize) usize {
    std.debug.print("{s:<18}{d:4}\n", .{ name, chunk.code.items[offset + 1] });
    return offset + 2;
}

fn jumpByteInstruction(chunk: *Chunk, name: []const u8, offset: usize, sign: i8) usize {
    const jump = u16ToIndex(
        chunk.code.items[offset + 1],
        chunk.code.items[offset + 2],
    );
    const to = @as(i32, @intCast(offset)) + 3 + @as(i32, sign) * @as(i32, @intCast(jump));
    std.debug.print("{s:<18}{d:4} -> {d}\n", .{ name, offset, to });
    return offset + 3;
}
