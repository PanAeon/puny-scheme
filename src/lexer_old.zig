
const Token = struct {
    id: Id,
    start: usize,
    end: usize,


    pub const Id = enum {
        invalid,
        lparen,
        rparen,
        identifier,
        _true,
        _false,
        number,
        string,
        character,
        vector,
        eof
    };

    pub fn slice(self: Token, buff: [] const u8) []const u8 {
        return buff[self.start..self.end];
    }
};


const TokenizerError = error {
   InvalidCharacter,
   InvalidHash,
   InvalidDot
};


const Tokenizer = struct {
    buffer: [:0] const u8,
    index: usize,
    // pending_invalid_token: ?Token,

    const State = enum {
        start,
        quotedString,
        quotedStringBackslash,
        number,
        id,
        hash,
        comment,
        character,
        dot,
        dotdot
    };

    pub fn init(buff: [:0]const u8) Tokenizer {
        return .{
            .buffer = buff,
            .index = 0,
        };
    }

    pub fn next(self: *Tokenizer) TokenizerError!Token {
        var state:State = .start;
        var result: Token = .{
            .id = .eof,
            .start = self.index,
            .end = undefined
        };
        while (self.buffer[self.index] != 0) : (self.index += 1) {
            const c = self.buffer[self.index];
            switch (state) {
                .start => switch (c) {
                    '\r', '\n', ' ', '\t' => result.start = self.index + 1,
                    '(', ')' => {
                        self.index += 1;
                        result.end = self.index;
                        result.id = if (c == '(') .lparen else .rparen;
                        break;
                    },
                    '0'...'9' => {
                        result.id = .number;
                        state = .number;
                    },
                    ';' => {
                        state = .comment;
                    },
                    '"' => {
                        state = .quotedString;
                        result.id = .string;
                        result.start = self.index + 1;
                    },
                    '_', 'a'...'z', 'A'...'Z', '!', '$', '%', '&', '*', '/', ':', '<', '=', '>', '?', '^', '~'=> {
                        state = .id;
                        result.id = .identifier;
                    },
                    '+', '-', '`', '\'' => {
                        result.id = .identifier;
                        state = .id;
                        self.index += 1;
                        result.end = self.index;
                        break;
                    },
                    '.' => {
                        state = .dot;
                        result.id = .identifier;
                    },
                    '#' => {
                        state = .hash;
                    },
                    else => {
                        return error.InvalidCharacter;
                    }
                },
                .quotedString => switch (c) { // TODO: backslash!
                    '"' => {
                        result.end = self.index;
                        self.index += 1;
                        break;
                    },
                    '\\' => {
                        state = .quotedStringBackslash;
                    },
                    else => {}
                },
                .quotedStringBackslash => {
                    state = .quotedString;
                },
                .number => switch (c) {
                    '0' ... '9' => {
                    },
                    else => {
                        result.end = self.index;
                        break;
                    }
                },
                .id => switch (c) {
                    '_', 'a'...'z', 'A'...'Z', '0'...'9', '+', '-', '.', '@' => {
                    },
                    else => {
                        result.end = self.index;
                        break;
                    }
                },
                .hash => switch (c) {
                    't', 'f' => {
                        result.id = if (c == 't') ._true else ._false;
                        self.index += 1;
                        result.end = self.index;
                        break;
                    },
                    '\\' => {
                        state = .character;
                        result.id = .character;
                        result.start = self.index + 1;
                    },
                    '(' => {
                        result.id = .vector;
                        result.end = self.index;
                        break;
                    },
                    else => {
                        return error.InvalidHash;
                    }
                },
                .comment => switch (c) {
                    '\n' => { state = .start; },
                    else => {}
                },
                .character => {
                    if (matchSequence("space", self.buffer, self.index)) {
                        self.index += 5;
                        result.end = self.index;
                        state = .start;
                        break;
                    } else if (matchSequence("newline", self.buffer, self.index)) {
                        self.index += 7;
                        result.end = self.index;
                        state = .start;
                        break;
                    } else {
                        self.index += 1;
                        result.end = self.index;
                        state = .start;
                        break;
                    }
                },
                .dot => switch (c) {
                    '.' => {
                        state = .dotdot;
                    },
                    else => {
                        result.end = self.index;
                        break;
                    },
                },
                .dotdot => switch (c) {
                    '.' => {
                        self.index += 1;
                        result.end = self.index;
                        break;
                    },
                    else => {
                        return error.InvalidDot;
                    }
                }
            }
        }
        return result;
    }
    pub fn matchSequence(comptime s: []const u8, buff: []const u8, pos: usize) bool {
        var i:usize = 0;
        while (i < s.len and s[i] == buff[pos+i]) {
            i += 1;
        } else {
            if (i == s.len) {
                return true;
            } else {
                return false;
            }
        }
    }
};

