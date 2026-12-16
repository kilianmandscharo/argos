const std = @import("std");
const logging = @import("logging.zig");
const scanner = @import("scanner.zig");
const test_utils = @import("test_utils.zig");
const ast = @import("ast.zig");
const constants = @import("constants.zig");
const vm = @import("vm.zig");

pub fn createAst(ast_arena: std.mem.Allocator, script_context: *vm.ScriptContext) !*const ast.Expression {
    const tokens = try scanner.scanSource(ast_arena, script_context);
    var parser = try Parser.init(ast_arena, script_context, tokens);
    return try parser.parseProgram();
}

pub const Parser = struct {
    current: usize,
    previous: usize,
    ast_arena: std.mem.Allocator,
    debug_indent: usize = 0,
    script_context: *vm.ScriptContext,
    current_decl_name: ?[]const u8,
    tokens: []const scanner.Token,

    pub fn init(ast_arena: std.mem.Allocator, script_context: *vm.ScriptContext, tokens: []const scanner.Token) !Parser {
        return Parser{
            .script_context = script_context,
            .tokens = tokens,
            .current = 0,
            .previous = 0,
            .ast_arena = ast_arena,
            .current_decl_name = null,
        };
    }

    fn getPrevious(self: *Parser) scanner.Token {
        return self.tokens[self.previous];
    }

    pub fn getCurrent(self: *Parser) scanner.Token {
        return self.tokens[self.current];
    }

    pub fn getCurrentType(self: *Parser) scanner.TokenType {
        return self.tokens[self.current].type;
    }

    fn log(self: *Parser, comptime fmt: []const u8, args: anytype) void {
        logging.log(fmt, args, .{
            .messageLevel = .Debug,
            .currentLevel = .Debug,
            .indent = self.debug_indent,
            .module = "Parser",
        });
    }

    fn createExpression(self: *Parser, expr: ast.Expression) !*const ast.Expression {
        const p = try self.ast_arena.create(ast.Expression);
        p.* = expr;
        return p;
    }

    pub fn parseProgram(self: *Parser) !*const ast.Expression {
        var expressions: std.ArrayList(*const ast.Expression) = .empty;

        while (!self.check(.Eof)) {
            self.chopNewlines();
            if (self.check(.Eof)) break;
            try expressions.append(self.ast_arena, try self.parseExpression());
        }

        const grouping = try self.createExpression(.{
            .data = .{ .Grouping = expressions.items },
            .span = .init(0, self.getCurrent().end),
        });

        const program = try self.createExpression(.{
            .data = .{
                .Function = .{
                    .params = &.{},
                    .body = grouping,
                },
            },
            .span = .init(0, self.getCurrent().end),
        });

        return program;
    }

    pub fn parseExpression(self: *Parser) !*const ast.Expression {
        return self.parsePrecedence(.Lowest);
    }

    fn shouldKeepParsing(self: *Parser, precedence: Precedence) bool {
        const precedence_value = @backingInt(precedence);
        const next_operator_value = getRulePrecedenceValue(self.getCurrentType());
        // Cons is right-associative
        return precedence_value < next_operator_value or (precedence_value == next_operator_value and precedence == .Cons);
    }

    fn parsePrecedence(self: *Parser, precedence: Precedence) !*const ast.Expression {
        const prev_token_type = self.getPrevious().type;
        self.advance();

        if (comptime constants.debug_parser) {
            self.log("expression on {s}", .{self.getPrevious().toString()});
            self.debug_indent += 1;
        }

        if (getRule(self.getPrevious().type).prefix) |prefixFn| {
            var left = try prefixFn(self, prev_token_type);
            const left_owned = try self.ast_arena.create(ast.Expression);

            defer {
                left_owned.* = left;
                if (comptime constants.debug_parser) {
                    self.debug_indent -= 1;
                    self.log("parsed {f}", .{left_owned});
                }
            }

            while (self.shouldKeepParsing(precedence)) {
                self.advance();

                const t = self.getPrevious().type;
                if (getRule(t).infix) |infixFn| {
                    if (comptime constants.debug_parser) {
                        self.log("binary on {s}", .{@tagName(t)});
                    }
                    left = try infixFn(self, left);
                }

                if (self.check(.Eof)) break;
            }

            return left_owned;
        } else {
            return self.errorAtPrevious("expect expression");
        }
    }

    fn parseSeparated(
        self: *Parser,
        T: type,
        parseFn: *const fn (p: *Parser) anyerror!T,
        delimiter: scanner.TokenType,
        end_of_line: ?scanner.TokenType,
    ) !struct { list: std.ArrayList(T), separator: ?scanner.TokenType } {
        var items: std.ArrayList(T) = .empty;
        var expect_line_end_separator = false;
        var line_end_separator: ?scanner.TokenType = end_of_line;

        while (!self.match(delimiter)) {
            self.chopNewlines();

            if (self.check(.Eof)) return self.errorAtCurrent("Reached EOF.");
            if (self.match(delimiter)) break;

            if (expect_line_end_separator) return self.errorAtPrevious("expected line end separator");

            try items.append(self.ast_arena, try parseFn(self));

            if (line_end_separator == null) {
                if (self.check(.Comma)) line_end_separator = .Comma;
                if (self.check(.NewLine)) line_end_separator = .NewLine;
                if (self.check(.Semicolon)) line_end_separator = .Semicolon;
            }

            if (line_end_separator) |sep| {
                if (!self.match(sep)) expect_line_end_separator = true;
            } else {
                expect_line_end_separator = true;
            }
        }

        return .{ .list = items, .separator = line_end_separator };
    }

    fn advance(self: *Parser) void {
        self.previous = self.current;
        self.current += 1;
    }

    fn peekPastNewlines(self: *Parser) scanner.TokenType {
        var i = self.current;
        while (self.tokens[i].type == .NewLine) : (i += 1) {}
        return self.tokens[i].type;
    }

    fn chopNewlines(self: *Parser) void {
        while (self.check(.NewLine)) self.advance();
    }

    fn consume(self: *Parser, expected: scanner.TokenType, comptime message: []const u8) !void {
        if (self.check(expected)) {
            self.advance();
            return;
        }
        return self.errorAtCurrent(message);
    }

    fn match(self: *Parser, token_type: scanner.TokenType) bool {
        if (!self.check(token_type)) return false;
        self.advance();
        return true;
    }

    fn check(self: *Parser, token_type: scanner.TokenType) bool {
        return self.getCurrentType() == token_type;
    }

    fn isLineEnd(self: *Parser) bool {
        const token_type = self.getCurrentType();
        return token_type == .NewLine or token_type == .Eof;
    }

    fn matchLineEnd(self: *Parser) void {
        if (self.isLineEnd()) {
            self.advance();
        }
    }

    fn errorAtCurrent(self: *Parser, comptime message: []const u8) anyerror {
        return self.errorAt(.init(self.getCurrent().start, self.getCurrent().end), message);
    }

    fn errorAtPrevious(self: *Parser, comptime message: []const u8) anyerror {
        const prev = self.getPrevious();
        return self.errorAt(.init(prev.start, prev.end), message);
    }

    fn errorAt(self: *Parser, span: ast.Span, comptime message: []const u8) anyerror {
        self.script_context.markSpan(span, message, .{});
        return error.ParserError;
    }
};

fn parseString(parser: *Parser, prev_token_type: ?scanner.TokenType) !ast.Expression {
    _ = prev_token_type;
    const token = parser.getPrevious();
    const s = token.toString();
    return .init(.{ .String = s[1 .. s.len - 1] }, .init(token.start, token.end));
}

fn parseInteger(parser: *Parser, prev_token_type: ?scanner.TokenType) !ast.Expression {
    _ = prev_token_type;
    const token = parser.getPrevious();
    return .init(.{ .Integer = try std.fmt.parseInt(i64, token.toString(), 10) }, .init(token.start, token.end));
}

fn parseFloat(parser: *Parser, prev_token_type: ?scanner.TokenType) !ast.Expression {
    _ = prev_token_type;
    const token = parser.getPrevious();
    return .init(.{ .Float = try std.fmt.parseFloat(f64, token.toString()) }, .init(token.start, token.end));
}

fn parseLiteral(parser: *Parser, prev_token_type: ?scanner.TokenType) !ast.Expression {
    _ = prev_token_type;
    const token = parser.getPrevious();
    const data: ast.ExpressionData = switch (token.type) {
        .True => .{ .Boolean = true },
        .False => .{ .Boolean = false },
        else => unreachable,
    };
    return .init(data, .init(token.start, token.end));
}

fn parseIdentifier(parser: *Parser, prev_token_type: ?scanner.TokenType) !ast.Expression {
    _ = prev_token_type;
    const token = parser.getPrevious();
    if (std.mem.eql(u8, token.data, "None")) return .init(.{ .Option = .{ .None = {} } }, .init(token.start, token.end));
    return .init(.{ .Identifier = token.toString() }, .init(token.start, token.end));
}

fn parseUnary(parser: *Parser, prev_token_type: ?scanner.TokenType) !ast.Expression {
    _ = prev_token_type;
    const token = parser.getPrevious();
    const operator = token.type;
    const right = try parser.parseExpression();
    return .init(.{ .Unary = .{ .operator = operator, .right = right } }, .init(token.start, right.span.end));
}

fn parseList(parser: *Parser, prev_token_type: ?scanner.TokenType) !ast.Expression {
    _ = prev_token_type;
    const token = parser.getPrevious();
    const result = try parser.parseSeparated(
        *const ast.Expression,
        struct {
            fn parse(p: *Parser) !*const ast.Expression {
                return try p.parseExpression();
            }
        }.parse,
        .RBracket,
        .Comma,
    );
    return .init(.{ .List = result.list.items }, .init(token.start, parser.getCurrent().end));
}

fn parseRecord(parser: *Parser, prev_token_type: ?scanner.TokenType) !ast.Expression {
    _ = prev_token_type;
    const token = parser.getPrevious();
    const result = try parser.parseSeparated(
        ast.RecordItem,
        struct {
            fn parse(p: *Parser) !ast.RecordItem {
                const expr = try p.parseExpression();
                if (expr.data != .Declaration) {
                    return p.errorAt(expr.span, "expected declaration in record");
                }
                return .{ .key = expr.data.Declaration.left, .value = expr.data.Declaration.right };
            }
        }.parse,
        .RBrace,
        .Comma,
    );
    std.mem.sort(ast.RecordItem, result.list.items, {}, struct {
        fn lessThan(ctx: void, a: ast.RecordItem, b: ast.RecordItem) bool {
            _ = ctx;
            return std.mem.lessThan(u8, a.key, b.key);
        }
    }.lessThan);
    return .init(.{ .Record = result.list.items }, .init(token.start, parser.getCurrent().end));
}

fn parseGrouping(parser: *Parser, prev_token_type: ?scanner.TokenType) !ast.Expression {
    const token = parser.getPrevious();
    const in_decl = if (prev_token_type) |t| t == .Assign else false;

    if (parser.match(.RParen)) {
        if (parser.match(.Arrow)) {
            parser.chopNewlines();
            const name = if (in_decl) parser.current_decl_name else null;
            const body = try parser.parseExpression();
            return .init(.{ .Function = .{ .params = &.{}, .body = body, .name = name } }, .init(token.start, parser.getCurrent().end));
        }
        return .init(.{ .Unit = {} }, .init(token.start, parser.getCurrent().end));
    }

    const result = try parser.parseSeparated(
        *const ast.Expression,
        struct {
            fn parse(p: *Parser) !*const ast.Expression {
                return try p.parseExpression();
            }
        }.parse,
        .RParen,
        null,
    );

    if (parser.match(.Arrow)) {
        if (result.separator) |separator| {
            if (separator != .Comma) return parser.errorAt(.init(token.start, parser.getCurrent().end), "expect comma in param list");
        }

        parser.chopNewlines();
        const function_name = if (in_decl) parser.current_decl_name else null;
        const body = try parser.parseExpression();

        var params: std.ArrayList(ast.FunctionParam) = .empty;
        for (result.list.items) |expr| {
            if (expr.data == .Declaration) {
                const paramName = expr.data.Declaration.left;
                const value = expr.data.Declaration.right;
                try params.append(parser.ast_arena, .{ .Default = .{ .name = paramName, .value = value } });
            } else if (expr.data == .Identifier) {
                try params.append(parser.ast_arena, .{ .Required = expr.data.Identifier });
            } else {
                return parser.errorAtPrevious("invalid function parameter");
            }
        }

        return .init(.{ .Function = .{ .params = params.items, .body = body, .name = function_name } }, .init(token.start, parser.getCurrent().start));
    }

    if (result.list.items.len == 1) return result.list.items[0].*;
    return .init(.{ .Grouping = result.list.items }, .init(token.start, parser.getCurrent().end));
}

fn parseMatch(parser: *Parser, prev_token_type: ?scanner.TokenType) !ast.Expression {
    _ = prev_token_type;
    const token = parser.getPrevious();
    const target = try parser.parseExpression();

    try parser.consume(.With, "expect 'with' after match target");

    var arms: std.ArrayList(ast.MatchArm) = .empty;

    while (true) {
        if (parser.peekPastNewlines() != .Pipe) break;

        parser.chopNewlines();
        parser.advance();

        const pattern = try parser.parseExpression();
        try parser.consume(.Arrow, "expect '->' after match pattern");
        const expression = try parser.parseExpression();

        try arms.append(parser.ast_arena, .{ .pattern = pattern, .expression = expression });
    }

    return .init(.{ .Match = .{ .target = target, .arms = arms.items } }, .init(token.start, parser.getCurrent().end));
}

fn parseIfArm(parser: *Parser, arms: *std.ArrayList(ast.IfArm)) !void {
    const condition = try parser.parseExpression();
    try parser.consume(.Then, "expect 'then' after if target expression");
    parser.chopNewlines();
    try arms.append(parser.ast_arena, .{ .condition = condition, .then = try parser.parseExpression() });
}

fn parseIf(parser: *Parser, prev_token_type: ?scanner.TokenType) !ast.Expression {
    _ = prev_token_type;
    const token = parser.getPrevious();

    var arms: std.ArrayList(ast.IfArm) = .empty;
    var data: ast.ExpressionData = .{ .If = .{ .arms = &.{}, .alt = null } };

    try parseIfArm(parser, &arms);

    while (true) {
        const t = parser.peekPastNewlines();
        if (t != .Elif and t != .Else) break;

        parser.chopNewlines();

        if (parser.match(.Elif)) {
            try parseIfArm(parser, &arms);
            continue;
        }

        if (parser.match(.Else)) {
            parser.chopNewlines();
            const alt = try parser.parseExpression();
            data.If.alt = alt;
        }

        break;
    }

    data.If.arms = arms.items;
    return .init(data, .init(token.start, parser.getCurrent().end));
}

fn parseBinary(parser: *Parser, left: ast.Expression) !ast.Expression {
    const operator = parser.getPrevious().type;
    const right = try parser.parsePrecedence(getRulePrecedence(operator));

    const left_owned = try parser.createExpression(left);

    return .init(.{ .Binary = .{ .operator = operator, .left = left_owned, .right = right } }, .init(left.span.start, right.span.end));
}

fn parseDot(parser: *Parser, left: ast.Expression) !ast.Expression {
    const right = try parser.parsePrecedence(.Access);
    switch (right.data) {
        .Identifier => {
            const left_owned = try parser.createExpression(left);
            return .init(.{ .Access = .{ .left = left_owned, .right = right.data.Identifier } }, .init(left.span.start, right.span.end));
        },
        else => return parser.errorAtPrevious("expect identifier on right side of access"),
    }
}

fn parseQuestion(parser: *Parser, left: ast.Expression) !ast.Expression {
    const operator = parser.getPrevious().type;
    return .init(.{ .Postfix = .{ .operator = operator, .left = try parser.createExpression(left) } }, .init(left.span.start, parser.getPrevious().end));
}

fn parseCall(parser: *Parser, left: ast.Expression) !ast.Expression {
    const result = try parser.parseSeparated(
        *const ast.Expression,
        struct {
            fn parse(p: *Parser) !*const ast.Expression {
                return try p.parseExpression();
            }
        }.parse,
        .RParen,
        .Comma,
    );

    const left_owned = try parser.createExpression(left);

    if (left.data == .Identifier and std.mem.eql(u8, left.data.Identifier, "Some")) {
        if (result.list.items.len != 1) return parser.errorAtPrevious("expect one arg for Some");
        return .init(.{ .Option = .{ .Some = result.list.items[0] } }, .init(left.span.start, parser.getPrevious().end));
    }

    if (left.data == .Identifier and std.mem.eql(u8, left.data.Identifier, "Ok")) {
        if (result.list.items.len != 1) return parser.errorAtPrevious("expect one arg for Ok");
        return .init(.{ .Result = .{ .Ok = result.list.items[0] } }, .init(left.span.start, parser.getPrevious().end));
    }

    if (left.data == .Identifier and std.mem.eql(u8, left.data.Identifier, "Err")) {
        if (result.list.items.len != 1) return parser.errorAtPrevious("expect one arg for Err");
        return .init(.{ .Result = .{ .Err = result.list.items[0] } }, .init(left.span.start, parser.getPrevious().end));
    }

    return .init(.{ .Call = .{ .function = left_owned, .args = result.list.items } }, .init(left.span.start, parser.getPrevious().end));
}

fn parseDeclaration(parser: *Parser, left: ast.Expression) !ast.Expression {
    if (left.data != .Identifier) {
        return parser.errorAtPrevious("expect identifier on left side of declaration");
    }

    const before = parser.current_decl_name;
    parser.current_decl_name = left.data.Identifier;
    defer parser.current_decl_name = before;

    const right = try parser.parseExpression();

    return .init(.{ .Declaration = .{ .left = left.data.Identifier, .right = right } }, .init(left.span.start, parser.getCurrent().end));
}

const Precedence = enum(u8) {
    Lowest = 1,
    Assign,
    LogicalOr,
    LogicalAnd,
    Equals,
    Cons,
    BitwiseOr,
    BitwiseXor,
    BitwiseAnd,
    LessGreater,
    Shift,
    Sum,
    Product,
    Prefix,
    Call,
    Access,
};

const ParseRule = struct {
    prefix: ?*const fn (parser: *Parser, prev_token_type: ?scanner.TokenType) anyerror!ast.Expression,
    infix: ?*const fn (parser: *Parser, left: ast.Expression) anyerror!ast.Expression,
    precedence: ?Precedence,
};

fn getRule(token_type: scanner.TokenType) ParseRule {
    return switch (token_type) {
        .LParen => .{ .prefix = parseGrouping, .infix = parseCall, .precedence = .Call },
        .RParen => .{ .prefix = null, .infix = null, .precedence = null },
        .LBracket => .{ .prefix = parseList, .infix = null, .precedence = null },
        .RBracket => .{ .prefix = null, .infix = null, .precedence = null },
        .LBrace => .{ .prefix = parseRecord, .infix = null, .precedence = null },
        .RBrace => .{ .prefix = null, .infix = null, .precedence = null },
        .Assign => .{ .prefix = null, .infix = parseDeclaration, .precedence = .Assign },
        .Comma => .{ .prefix = null, .infix = null, .precedence = null },
        .String => .{ .prefix = parseString, .infix = null, .precedence = null },
        .Float => .{ .prefix = parseFloat, .infix = null, .precedence = null },
        .Int => .{ .prefix = parseInteger, .infix = null, .precedence = null },
        .True => .{ .prefix = parseLiteral, .infix = null, .precedence = null },
        .False => .{ .prefix = parseLiteral, .infix = null, .precedence = null },
        .Identifier => .{ .prefix = parseIdentifier, .infix = null, .precedence = null },
        .Bang => .{ .prefix = parseUnary, .infix = null, .precedence = null },
        .Lt => .{ .prefix = null, .infix = parseBinary, .precedence = .LessGreater },
        .LtOrEq => .{ .prefix = null, .infix = parseBinary, .precedence = .LessGreater },
        .Gt => .{ .prefix = null, .infix = parseBinary, .precedence = .LessGreater },
        .GtOrEq => .{ .prefix = null, .infix = parseBinary, .precedence = .LessGreater },
        .Eq => .{ .prefix = null, .infix = parseBinary, .precedence = .Equals },
        .NotEq => .{ .prefix = null, .infix = parseBinary, .precedence = .Equals },
        .Plus => .{ .prefix = parseUnary, .infix = parseBinary, .precedence = .Sum },
        .Minus => .{ .prefix = parseUnary, .infix = parseBinary, .precedence = .Sum },
        .Slash => .{ .prefix = null, .infix = parseBinary, .precedence = .Product },
        .Asterisk => .{ .prefix = null, .infix = parseBinary, .precedence = .Product },
        .Percent => .{ .prefix = null, .infix = parseBinary, .precedence = .Product },
        .Arrow => .{ .prefix = null, .infix = null, .precedence = null },
        .And => .{ .prefix = null, .infix = parseBinary, .precedence = .LogicalAnd },
        .Or => .{ .prefix = null, .infix = parseBinary, .precedence = .LogicalOr },
        .Pipe => .{ .prefix = null, .infix = parseBinary, .precedence = .BitwiseOr },
        .Ampersand => .{ .prefix = null, .infix = parseBinary, .precedence = .BitwiseAnd },
        .Caret => .{ .prefix = null, .infix = parseBinary, .precedence = .BitwiseXor },
        .Tilde => .{ .prefix = parseUnary, .infix = null, .precedence = .Prefix },
        .LeftShift => .{ .prefix = null, .infix = parseBinary, .precedence = .Shift },
        .RightShift => .{ .prefix = null, .infix = parseBinary, .precedence = .Shift },
        .Match => .{ .prefix = parseMatch, .infix = null, .precedence = null },
        .With => .{ .prefix = null, .infix = null, .precedence = null },
        .If => .{ .prefix = parseIf, .infix = null, .precedence = null },
        .Then => .{ .prefix = null, .infix = null, .precedence = null },
        .Elif => .{ .prefix = null, .infix = null, .precedence = null },
        .Else => .{ .prefix = null, .infix = null, .precedence = null },
        .NewLine => .{ .prefix = null, .infix = null, .precedence = null },
        .Eof => .{ .prefix = null, .infix = null, .precedence = null },
        .Cons => .{ .prefix = null, .infix = parseBinary, .precedence = .Cons },
        .Dot => .{ .prefix = null, .infix = parseDot, .precedence = .Access },
        .Semicolon => .{ .prefix = null, .infix = null, .precedence = null },
        .Question => .{ .prefix = null, .infix = parseQuestion, .precedence = .Access },
    };
}

fn getRulePrecedenceValue(token_type: scanner.TokenType) usize {
    return @backingInt(getRulePrecedence(token_type));
}

fn getRulePrecedence(token_type: scanner.TokenType) Precedence {
    return getRule(token_type).precedence orelse .Lowest;
}
