const std = @import("std");
const test_utils = @import("test_utils.zig");
const ast = @import("ast.zig");
const vm = @import("vm.zig");

pub fn scanSource(ast_arena: std.mem.Allocator, script_context: *vm.ScriptContext) ![]const Token {
    var tokens: std.ArrayList(Token) = .empty;
    var scanner = try Scanner.init(script_context);

    while (true) {
        const token = try scanner.next();
        try tokens.append(ast_arena, token);
        if (token.type == .Eof) break;
    }

    return tokens.items;
}

pub const TokenType = enum {
    LParen,
    RParen,
    LBracket,
    RBracket,
    LBrace,
    RBrace,
    Assign,
    Comma,
    Dot,

    String,
    Float,
    Int,
    True,
    False,
    Identifier,

    Bang,
    Lt,
    LtOrEq,
    Gt,
    GtOrEq,
    Eq,
    NotEq,
    Plus,
    Minus,
    Slash,
    Asterisk,
    Percent,
    Arrow,
    Cons,

    And,
    Or,

    Pipe,
    Ampersand,
    Caret,
    Tilde,
    LeftShift,
    RightShift,
    Match,
    With,
    If,
    Then,
    Elif,
    Else,

    Question,
    Semicolon,
    NewLine,
    Eof,

    pub fn toString(self: @This()) []const u8 {
        return @tagName(self);
    }

    pub fn format(self: @This(), writer: *std.Io.Writer) std.Io.Writer.Error!void {
        try writer.print("{s}", .{self.toString()});
    }
};

pub const Token = struct {
    data: []const u8,
    type: TokenType,
    start: usize,
    end: usize,

    pub fn toString(self: Token) []const u8 {
        if (self.type == .NewLine) return "<newline>";
        if (self.type == .Eof) return "EOF";
        return self.data;
    }
};

pub const Line = struct {
    start: u32,
    end: u32,
    no: u32,

    pub fn init(start: u32, no: u32) @This() {
        return .{ .start = start, .end = 0, .no = no };
    }
};

pub const Lines = *std.ArrayList(Line);

pub const Scanner = struct {
    start: usize,
    current: usize,
    column: u32,
    script_context: *vm.ScriptContext,

    pub fn init(script_context: *vm.ScriptContext) !Scanner {
        try script_context.appendLine(.init(0, 0));
        return .{ .start = 0, .current = 0, .column = 0, .script_context = script_context };
    }

    pub fn makeToken(self: *Scanner, token_type: TokenType) Token {
        return .{
            .data = self.script_context.source[self.start..self.current],
            .type = token_type,
            .start = self.start,
            .end = self.current,
        };
    }

    fn currentLine(self: *Scanner) *Line {
        return &self.script_context.lines.items[self.script_context.lines.items.len - 1];
    }

    fn scannerError(self: *Scanner, message: []const u8) error{ScannerError} {
        std.debug.print("Scanner error at line {d}: {s}\n", .{ self.currentLine().no + 1, message });
        return error.ScannerError;
    }

    pub fn advance(self: *Scanner) u8 {
        self.column += 1;
        self.current += 1;
        var line = self.currentLine();
        line.end = @intCast(self.current);
        return self.script_context.source[self.current - 1];
    }

    pub fn isAtEnd(self: *Scanner) bool {
        return self.current >= self.script_context.source.len;
    }

    pub fn match(self: *Scanner, expected: u8) bool {
        if (self.isAtEnd()) return false;
        if (self.script_context.source[self.current] != expected) return false;
        _ = self.advance();
        return true;
    }

    fn isAlpha(char: u8) bool {
        return std.ascii.isAlphabetic(char) or char == '_' or char == '@';
    }

    fn peek(self: *Scanner) u8 {
        if (self.isAtEnd()) return '0';
        return self.script_context.source[self.current];
    }

    fn peekNext(self: *Scanner) u8 {
        if (self.isAtEnd()) return '0';
        return self.script_context.source[self.current + 1];
    }

    fn chopWhiteSpace(self: *Scanner) void {
        while (true) {
            switch (self.peek()) {
                ' ', '\r', '\t' => {
                    _ = self.advance();
                },
                else => return,
            }
        }
    }

    fn endLine(self: *Scanner) u32 {
        const line = self.currentLine();
        line.end = @intCast(self.current);
        return line.no + 1;
    }

    pub fn next(self: *Scanner) !Token {
        self.chopWhiteSpace();
        self.start = self.current;

        if (self.isAtEnd()) {
            _ = self.endLine();
            return self.makeToken(.Eof);
        }

        const char = self.advance();

        switch (char) {
            '(' => return self.makeToken(.LParen),
            ')' => return self.makeToken(.RParen),
            '[' => return self.makeToken(.LBracket),
            ']' => return self.makeToken(.RBracket),
            '{' => return self.makeToken(.LBrace),
            '}' => return self.makeToken(.RBrace),
            ',' => return self.makeToken(.Comma),
            ';' => return self.makeToken(.Semicolon),
            '.' => return self.makeToken(.Dot),
            '+' => return self.makeToken(.Plus),
            '-' => {
                if (self.match('>')) return self.makeToken(.Arrow);
                return self.makeToken(.Minus);
            },
            '*' => return self.makeToken(.Asterisk),
            '/' => return self.makeToken(.Slash),
            '%' => return self.makeToken(.Percent),
            '&' => return self.makeToken(.Ampersand),
            '|' => return self.makeToken(.Pipe),
            '^' => return self.makeToken(.Caret),
            '<' => return self.scanLess(),
            '>' => return self.scanGreater(),
            '!' => return if (self.match('=')) self.makeToken(.NotEq) else self.makeToken(.Bang),
            '?' => return self.makeToken(.Question),
            '=' => return if (self.match('=')) self.makeToken(.Eq) else self.makeToken(.Assign),
            ':' => return if (self.match(':')) self.makeToken(.Cons) else self.scannerError("unexpected character"),
            '~' => return self.makeToken(.Tilde),
            '\n' => {
                const token = self.makeToken(.NewLine);
                const next_line_no = self.endLine();
                try self.script_context.appendLine(.init(@intCast(self.current), next_line_no));
                self.column = 0;
                return token;
            },
            '0'...'9' => return self.makeNumber(),
            '"' => return self.makeString(),
            else => {
                if (Scanner.isAlpha(char)) {
                    return self.makeIdentifier();
                }
                return self.scannerError("unexpected character");
            },
        }
    }

    fn scanLess(self: *Scanner) !Token {
        if (self.match('=')) return self.makeToken(.LtOrEq);
        if (self.match('<')) return self.makeToken(.LeftShift);
        return self.makeToken(.Lt);
    }

    fn scanGreater(self: *Scanner) !Token {
        if (self.match('=')) return self.makeToken(.GtOrEq);
        if (self.match('>')) return self.makeToken(.RightShift);
        return self.makeToken(.Gt);
    }

    fn makeString(self: *Scanner) !Token {
        while (self.peek() != '"' and !self.isAtEnd()) {
            _ = self.advance();
        }
        if (self.isAtEnd()) return self.scannerError("unterminated string");
        _ = self.advance();
        return self.makeToken(.String);
    }

    fn makeNumber(self: *Scanner) Token {
        while (std.ascii.isDigit(self.peek()) and !self.isAtEnd()) {
            _ = self.advance();
        }
        if (self.peek() != '.' or self.peekNext() == '.') return self.makeToken(.Int);
        _ = self.advance();
        while (std.ascii.isDigit(self.peek()) and !self.isAtEnd()) {
            _ = self.advance();
        }
        return self.makeToken(.Float);
    }

    fn makeIdentifier(self: *Scanner) Token {
        while (!self.isAtEnd() and (Scanner.isAlpha(self.peek()) or std.ascii.isDigit(self.peek()))) {
            _ = self.advance();
        }
        return self.makeToken(self.identifierType());
    }

    fn identifierType(self: *Scanner) TokenType {
        switch (self.script_context.source[self.start]) {
            'a' => return self.checkKeyword(1, "nd", .And),
            'm' => return self.checkKeyword(1, "atch", .Match),
            'w' => return self.checkKeyword(1, "ith", .With),
            'o' => return self.checkKeyword(1, "r", .Or),
            'f' => return self.checkKeyword(1, "alse", .False),
            'i' => return self.checkKeyword(1, "f", .If),
            't' => if (self.current - self.start > 1) {
                switch (self.script_context.source[self.start + 1]) {
                    'r' => return self.checkKeyword(2, "ue", .True),
                    'h' => return self.checkKeyword(2, "en", .Then),
                    else => return .Identifier,
                }
            },
            'e' => {
                if (self.current - self.start > 1) {
                    switch (self.script_context.source[self.start + 1]) {
                        'l' => {
                            if (self.current - self.start > 2) {
                                switch (self.script_context.source[self.start + 2]) {
                                    's' => return self.checkKeyword(3, "e", .Else),
                                    'i' => return self.checkKeyword(3, "f", .Elif),
                                    else => return .Identifier,
                                }
                            }
                        },
                        else => return .Identifier,
                    }
                }
            },
            else => return .Identifier,
        }
        return .Identifier;
    }

    fn checkKeyword(self: *Scanner, start: usize, rest: []const u8, token_type: TokenType) TokenType {
        const has_correct_length = self.current - self.start == start + rest.len;
        if (!has_correct_length) return .Identifier;

        const start_index = self.start + start;
        const matches = std.mem.eql(u8, self.script_context.source[start_index .. start_index + rest.len], rest);

        return if (matches) token_type else .Identifier;
    }
};
