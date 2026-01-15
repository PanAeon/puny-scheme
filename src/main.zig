const std = @import("std");
const GC = @import("GC.zig");
const lex = @import("lexer.zig");

const VMError = error {
   StackOverflow,
   StackUnderflow,
   UnknownName,
   IllegalDefine,
   MultipleExprsAfterId,
   NotAList,
   NotCallable,
   ArityMismatch,
   NotExhastiveMatch,
};

const ParserError = error {
   WrongImproperList,
   IllegalUseOfDot
};

pub var _nilNode: Node.Nil = .{ .base = .{.id = .nil}};
pub const _nil: *Node  = &_nilNode.base;
pub var _voidNode: Node = .{ .id = .void};
pub const _void: *Node  = &_voidNode;

pub var _trueNode: Node.Bool = .{ .base = .{ .id = .bool}, .value = true};
pub const @"#t": *Node  = &_trueNode.base;
pub var _falseNode: Node.Bool = .{ .base = .{ .id = .bool}, .value = false};
pub const @"#f": *Node  = &_falseNode.base;

pub const Node = struct {
    id: Id,
    marked: bool = false,
    next: ?*Node = null,


    pub const Id = enum {
        atom,
        number,
        string,
        bool,
        primitive,
        procedure,
        pair,
        nil,
        vector,
        void,

        pub fn Type(comptime id: Id) type {
            return switch (id) {
                .atom => Atom,
                .number => Number,
                .string => String,
                .bool => Bool,
                .primitive => Primitive,
                .procedure => Procedure,
                .vector => Vector,
                .pair => Pair,
                .nil => Nil,
                .void => Node,
            };
        }
    };
    pub fn cast(base: *Node, comptime id: Id) *id.Type() {
        if (base.id != id) {
            std.debug.panic("wrong cast expected: {}, got: {}", .{id, base.id});
        }
        return @alignCast(@fieldParentPtr("base", base));
        // if (base.id == id) {
        //     return @alignCast(@fieldParentPtr("base", base));
        // }
        // return null;
    }


    pub const Primitive = struct {
        base: Node = .{ .id = .primitive },
        body: *const fn (*VM) anyerror!void
    };

    pub const Procedure = struct {
        base: Node = .{ .id = .procedure },
        args: *Node,
        body: *Node,
        env:  *Node,
    };

    pub const Atom = struct {
        base: Node = .{ .id = .atom },
        name: []const u8
    };
    pub const Vector = struct {
        base: Node = .{ .id = .atom },
        xs: []*Node,
    };
    pub const Pair = struct {
        base: Node = .{ .id = .pair },
        fst: *Node,
        snd: *Node,
    };
    pub const Number = struct {
        base: Node = .{ .id = .number },
        // n: Token,
        value: i32 
    };
    pub const String = struct {
        base: Node = .{ .id = .string },
        s: []u8,
    };
    pub const Bool = struct {
        base: Node = .{ .id = .bool },
        value: bool
    };
    
    pub const Nil = struct {
        base: Node = .{ .id = .nil },
    };

// pub const EnvEntry = struct {
//     base: Node = .{ .id = .enventry },
//     nextEntry: ?*EnvEntry,
//     names: [][]const u8,
//     data: []*Node,
//
// };

    
    pub fn debugprint(self: *Node, msg: []const u8) void {
        std.debug.print("{s} >> ", .{msg});
        self.print();
        std.debug.print("\n", .{});
    }
    pub fn printList(n: *Node) void {
        const p = n.cast(.pair);
        std.debug.print("(", .{});
        print(p.fst);
        var x = p.snd;
        while (x.id == .pair) {
           var p1 = x.cast(.pair);
           print(p1.fst);
           x = p1.snd;
        }
        // std.debug.print(" . ", .{});
        if (x.id != .nil) {
           std.debug.print(". ", .{});
           print(x);
        }
        std.debug.print(")", .{});
    }
    pub fn print(n: *Node) void {
        switch (n.id)  {
                .atom => {
                    const b = n.cast(.atom);
                    std.debug.print("{s} ", .{b.name});
                },
                .pair => {
                    const p = n.cast(.pair);
                    std.debug.print("'(", .{});
                    print(p.fst);
                    var x = p.snd;
                    while (x.id == .pair) {
                       var p1 = x.cast(.pair);
                       print(p1.fst);
                       x = p1.snd;
                    }
                    // std.debug.print(" . ", .{});
                    if (x.id != .nil) {
                       std.debug.print(". ", .{});
                       print(x);
                    }
                    std.debug.print(") ", .{});
                },
                .nil => {
                   std.debug.print("() ", .{});
                },
                .void => {
                },
                .number => {
                    const b = n.cast(.number);
                    std.debug.print("{d} ", .{b.value});
                },
                .primitive => {
                    std.debug.print("<builtin> func", .{});
                },
                .vector => {
                    const v = n.cast(.vector);
                    std.debug.print("#(", .{});
                    for (v.xs) |x| {
                       print(x);
                    }
                    std.debug.print(")", .{});
                },
                .procedure => {
                    const p = n.cast(.procedure);
                    std.debug.print("( ...", .{});
                    p.args.printList();
                    p.body.printList();
                    std.debug.print(")", .{});
                },
                .string => {
                    const b = n.cast(.string);
                    std.debug.print("{s} ", .{b.s});
                },
                .bool => {
                    const b = n.cast(.bool);
                    if (b.value) {
                        std.debug.print("#t ", .{});
                    } else {
                        std.debug.print("#f ", .{});
                    }
                },
        }
    }

    pub fn getName(self: *Node) []const u8 {
        if (self.id != .atom) {
            std.debug.panic("can't getName on {any}", .{self.id});
        }
        return self.cast(.atom).name;
    }

    pub fn head(self: *Node) *Node {
        if (self.id != .pair) {
            std.debug.panic("can't head on {any}", .{self.id});
        }
        return self.cast(.pair).fst;
    }
    pub fn tail(self: *Node) *Node {
        if (self.id != .pair) {
            std.debug.panic("can't head on {any}", .{self.id});
        }
        return self.cast(.pair).snd;
    }

    pub fn len(self: *Node) usize {
        if (self.id == .nil) {
            return 0;
        } else if (self.id == .pair) {
            return 1 + self.tail().len();
        } else {
            std.debug.panic("can't len on {any}", .{self.id});
        }
    }

    // pub fn prepend(self: *Node) *Node {
    //     if (self.id == .nil
    // }


};

pub const Parser = struct {
    lexer: *lex.Lexer,
    allocator: std.mem.Allocator,
    vm: *VM,

    token: lex.Token = undefined,

    pub fn init(lexer: *lex.Lexer, allocator: std.mem.Allocator, vm: *VM) Parser {
        return .{
            .lexer = lexer,
            .allocator = allocator,
            .vm = vm,
        };
    }

    pub fn parse(self: *Parser) !void{
        try self.parseExprs();
    }

    pub fn parseExprs(self: *Parser) !void {
        var n: usize = 0;
        while (true) {
            self.token = self.lexer.nextToken();
            if (self.token.id == .eof) {
                break;
            }
            try self.parseExpr();
            n += 1;
        }
        try self.vm.newList();
        for (0..n) |_| {    try self.vm.appendToListRev(); }
        try self.vm.newAtom("begin");
        try self.vm.appendToList();
    }
    pub fn parseExpr(self: *Parser) anyerror!void {
        switch (self.token.id) {
            .boolean => {
                const b = std.mem.eql(u8, "#t", self.token.slice(self.lexer.yyinput));
                try self.vm.newBool(b);
            },
            .lparen => {
                var n: usize = 0;
                const isDotted = try self.parseList(&n);
                if (!isDotted) {
                   try self.vm.newList();
                } else {
                    n -=1;
                }
                for (0..n) |_| {
                    try self.vm.appendToListRev();
                }
            },
            .number => {
                const n = try std.fmt.parseInt(i32, self.token.slice(self.lexer.yyinput), 0);
                try self.vm.newNumber(n);
            },
            .string => {
                // FIXME: remove quotes, deal with \\
                try self.vm.newString(self.token.slice(self.lexer.yyinput));
            },
            .identifier => {
                try self.vm.newAtom(self.token.slice(self.lexer.yyinput));
            },
            .quote => {
                self.token = self.lexer.nextToken();
                try self.parseExpr();
                try self.vm.newList();
                try self.vm.appendToListRev();
                try self.vm.newAtom("quote");
                try self.vm.appendToList();
            },
            else => {
                std.debug.panic("not implemented {any}\n", .{self.token.id});
            }
        }
    }
    pub fn parseList(self: *Parser, n:*usize) !bool {
        while (true) {
            self.token = self.lexer.nextToken();
            if (self.token.id == .rparen) {
                break;
            }
            if (self.token.id == .identifier and std.mem.eql(u8, ".", self.token.slice(self.lexer.yyinput))) {
                if (n.* == 0) {
                    return error.IllegalUseOfDot;
                }
                self.token = self.lexer.nextToken();
                try self.parseExpr();
                n.* += 1;
                self.token = self.lexer.nextToken();
                if (self.token.id != .rparen) {
                    _ = try self.vm.pop();
                    return error.WrongImproperList;
                }
                return true;
            }
            try self.parseExpr();
            n.* += 1;
        }
        return false;
    }
};

pub fn _head(p: *Node) !?*Node {
    if (p.id == .nil) {
        return null;
    }
    if (p.id == .pair) {
        return p.cast(.pair).fst;
    }
    return error.NotAList;
}
pub fn _tail(p: *Node) !?*Node {
    if (p.id == .nil) {
        return null;
    }
    if (p.id == .pair) {
        return p.cast(.pair).snd;
    }
    return error.NotAList;
}


pub fn _pairLen(p: *Node.Pair) i32 {
    if (p.snd.id == .pair) {
        return 1 + _pairLen(p.snd.cast(.pair));
    }
    return 1;
}

pub fn _listLen(l: *Node) i32 {
    if (l.id == .nil) {
        return 0;
    }
    if (l.id == .pair) {
        return _pairLen(l.cast(.pair));
    }
    @panic("_listlen works only on lists");
}

pub fn __fold(node:*Node, z:i32, f: *const fn (i32, i32) i32) i32 {
    if (node.id == .nil) {
        return z;
    } else if (node.id == .pair) {
        const p = node.cast(.pair);
        if (p.fst.id != .number) {
            std.debug.panic("can fold only numbers, got: {}", .{p.fst.id});
        }
        const v = p.fst.cast(.number);
        return f(v.value, __fold(p.snd, z, f)); 
    } else {
        @panic("fold works only on lists");
    }
}
pub fn __add(a:i32, b:i32) i32 { return a + b;}
pub fn __mul(a:i32, b:i32) i32 { return a * b;}
pub fn _add(vm: *VM) anyerror!void {
            const args = try vm.head();
            // Node.debugprint(try vm.head());
            if (!(args.id == .nil or args.id == .pair)) {
                 @panic("args must be a list");
            }
            try vm._evalList();
            // Node.debugprint(try vm.head());
            // must eval args first!
            const res = __fold(try vm.pop(), 0, __add); 
            try vm.newNumber(res);
     // std.debug.print("return from add:\n", .{});
}
pub fn _mul(vm: *VM) anyerror!void {
            // const args = try vm.head();
            // std.debug.print("before>\n", .{});
            // if (!(args.id == .nil or args.id == .pair)) {
            //      @panic("args must be a list");
            // }
            try vm._evalList();
            // std.debug.print("after>\n", .{});
            // vm.printStack();
            // must eval args first!
            const res = __fold(try vm.pop(), 1, __mul); 
            try vm.newNumber(res);
     // std.debug.print("return from add:\n", .{});
}
pub fn _sub(vm: *VM) anyerror!void {
            try vm._evalList();
            const args = try vm.pop();
            var first = (try _head(args)).?.cast(.number).value;
            var nxt = (try _tail(args)).?;
            if (nxt.id == .nil) {
               first = -first;
            }
            while (nxt.id != .nil) {
               first -= nxt.cast(.pair).fst.cast(.number).value;
               nxt = nxt.cast(.pair).snd;
            }
            try vm.newNumber(first);
}

pub fn @"zero?"(vm: *VM) anyerror!void {
    const args = try vm.pop();
    try vm.push(args.cast(.pair).fst);
    try vm._eval();
    const n = try vm.pop();
    // Node.debugprint(n);
    const isZero = (n.cast(.number).value == 0);
    try vm.newBool(isZero);
}

pub fn _recur(_: *VM) anyerror!void {
}

pub fn _cond(vm: *VM) anyerror!void {
    const args = try vm.pop();
    try vm.protect(args);
    defer _ = vm.unprotect() catch { @panic("protect underflow");};
    var nxt = args;
    while (nxt.id != .nil) {
       const a = nxt.cast(.pair).fst; //  [(zero? n) 1]
       try vm.push(a.cast(.pair).fst);
       try vm._eval();
        const res = try vm.pop();
        if (res.cast(.bool).value) {
            // try vm.push(a.cast(.pair).snd.cast(.pair).fst);
            try vm.push(a.cast(.pair).snd);
            try vm.newAtom("begin");
            try vm.appendToList();
            try vm._eval();
            return;
        }
       nxt = nxt.cast(.pair).snd;
    }
    return error.NotExhastiveMatch;
}
pub fn _quote(vm: *VM) anyerror!void {
    const args = try vm.pop();
    try vm.push((try _head(args)).?);
}

pub fn _define(vm: *VM) anyerror!void {
    const args = try vm.pop(); // FIXME: protect
    const argsLength = _listLen(args);
    if (argsLength < 2) {
        return error.IllegalDefine;
    }
    if (args.cast(.pair).fst.id == .atom) {
        if (argsLength != 2) {
            return error.MultipleExprsAfterId;
        }
        try vm.newList();
        try vm.push(args.cast(.pair).fst);
        try vm.appendToList();
        try vm.newList();
        try vm.push(args.cast(.pair).snd.cast(.pair).fst);
        try vm.appendToList();
         // &.{args[0].cast(.atom).name}, &.{args[1]}
        try vm.newEnv();
        // try interpreter.defines.put(args[0].cast(.atom).name, args[1]);
    } else if (args.cast(.pair).fst.id == .pair) {
        const len = _listLen(args.cast(.pair).fst);
        const xs = args.cast(.pair).fst.cast(.pair);
        if (len == 0) {
            @panic("define requires at least function name");
        }
        const name = xs.fst;
        if (name.id != .atom) {
            @panic("function name must be identifier");
        }

        try vm.newList();
        try vm.push(name); 
        try vm.appendToList();
        try vm.newList();
        try vm.push(vm.env);
        try vm.push((try _tail(args)).?); // body
        try vm.newAtom("begin");
        try vm.appendToList();
        try vm.push(xs.snd);
        try vm.newProc();
        const proc = try vm.head();
        try vm.appendToList();
        try vm.newEnv();
        proc.cast(.procedure).env = vm.env;
    } else {
        std.debug.print("can't define not atom, got: {}\n", .{args.cast(.pair).fst.id});
    }
    try vm.push(_void);
}
pub fn _lambda(vm: *VM) anyerror!void {
    const params = try vm.pop();
    const args = (try _head(params)).?;
    const body = (try _tail(params)).?;
    try vm.push(vm.env);
    try vm.push(body);
        try vm.newAtom("begin");
        try vm.appendToList();
    // Node.debugprint(try vm.head());
    try vm.push(args);
    try vm.newProc();
    // Node.debugprint(try vm.head());
}

pub fn _begin(vm: *VM) anyerror!void {
    var x = try vm.pop();
    try vm.protect(x);
    defer vm.unprotectOrDie();
    // interpret all but last
    while (x.cast(.pair).snd.id != .nil) {
        try vm.push(x.cast(.pair).fst);
        try vm._eval();
        _ = try vm.pop();
        // _ = try self.pop(); // what are we popping?
        x = x.cast(.pair).snd;
    }
    // _ = try self.pop(); // drop pair
    try vm.push(x.cast(.pair).fst);
    try vm._eval();
    // jump to start
    // continue;
}

pub fn getEnv(env: *Node, name: []const u8) ?*Node {
    var current = env;
    while (current.id != .nil) {
        var p = current.cast(.pair);
        const frame = p.fst.cast(.pair);
        var names = frame.fst;
        var data  = frame.snd.cast(.pair).fst;
        while (names.id != .nil) {
            const n = names.cast(.pair).fst.cast(.atom);
            if (std.mem.eql(u8, n.name, name)) {
                return data.cast(.pair).fst;
            }
            names = names.cast(.pair).snd;
            data  = data.cast(.pair).snd;
        }
        current = p.snd;
    }
    return null;
}
pub const MaxStack:usize = 1024;
pub const MaxProtectedStack:usize = 1024;
pub const InitialGCThreshold:usize = 8;

pub const VM = struct {
    allocator: std.mem.Allocator,
    // arena: std.mem.Allocator,
    env: *Node = _nil,
    lastNode: ?*Node = null,
    numObjects: usize = 0,
    maxObjects: usize = InitialGCThreshold,
    stack: [MaxStack]*Node = undefined,
    stackSize: usize = 0,
    parsing: bool = false,
    protected: [MaxProtectedStack]*Node = undefined,
    protectedSize: usize = 0,

    pub fn init(allocator: std.mem.Allocator) !*VM {
        const vm = try allocator.create(VM);
        vm.* = .{
            .allocator = allocator,
        };
        try vm.createInitialEnv();
        return vm;
    }
    pub fn destroy(self: *VM) void {
        self.parsing = false;
        self.stackSize = 0;
        self.protectedSize = 0;
        self.env = _nil;
        self.gc();
        self.allocator.destroy(self);
    }
    pub fn push(self: *VM, value: *Node) !void {
        if (self.stackSize >= MaxStack) {
            return error.StackOverflow;
        }
        self.stack[self.stackSize] = value;
        self.stackSize += 1;
    }
    pub fn pop(self: *VM) !*Node {
       if (self.stackSize == 0) {
            return error.StackUnderflow;
       }
       self.stackSize -=1;
       return self.stack[self.stackSize];
    }
    pub fn protect(self: *VM, value: *Node) !void {
        if (self.protectedSize >= MaxProtectedStack) {
            return error.StackOverflow;
        }
        self.protected[self.protectedSize] = value;
        self.protectedSize += 1;
    }
    pub fn unprotect(self: *VM) !*Node {
       if (self.protectedSize == 0) {
            return error.StackUnderflow;
       }
       self.protectedSize -=1;
       return self.protected[self.protectedSize];
    }
    pub fn unprotectOrDie(self: *VM) void {
       if (self.protectedSize == 0) {
            @panic("protect underflow");
       }
       self.protectedSize -=1;
    }
    pub fn head(self: *VM) !*Node {
       if (self.stackSize == 0) {
            return error.StackUnderflow;
       }
       return self.stack[self.stackSize-1];
    }

    pub fn appendToList(self: *VM) !void {
        try self.newPair();
    }
    pub fn appendToListRev(self: *VM) !void {
        const a = try self.pop();
        const b = try self.pop();
        try self.push(a);
        try self.push(b);
        try self.newPair();
    }
    pub fn newList(self: *VM) !void {
        try self.push(_nil);
    }

    // pub fn newList(self: *VM, n:usize) !void {
    //     if (self.numObjects >= self.maxObjects) {
    //         self.gc();
    //     }
    //     const l = try self.allocator.create(Node.List);
    //     var exprs : std.ArrayList(*Node) = .empty;
    //     defer exprs.deinit(self.allocator);
    //     for (0..n) |_| {
    //         try self.newPair();
    //         // try exprs.append(self.allocator, try self.pop());
    //     }
    //     l.* = .{
    //         .xs = try self.pop(),
    //     };
    //     // l.* = .{
    //     //     .xs = try self.allocator.dupe(*Node, xs),
    //     // };
    //     l.base.next = self.lastNode;
    //     self.lastNode = &l.base;
    //     self.numObjects += 1;
    //     try self.push(&l.base);
    // }
    pub fn newProc(self: *VM) !void {
        if (self.numObjects >= self.maxObjects) {
            self.gc();
        }
        const l = try self.allocator.create(Node.Procedure);
        l.* = .{
            .args =  try self.pop(),
            .body = try self.pop(),
            .env  = try self.pop(),
        };
        l.base.next = self.lastNode;
        self.lastNode = &l.base;
        self.numObjects += 1;

        try self.push(&l.base);
    }
    pub fn newString(self: *VM, xs: []const u8) !void {
        if (self.numObjects >= self.maxObjects) {
            self.gc();
        }
        const l = try self.allocator.create(Node.String);
        l.* = .{
            .s = try self.allocator.dupe(u8, xs),
        };
        l.base.next = self.lastNode;
        self.lastNode = &l.base;
        self.numObjects += 1;
        try self.push(&l.base);
    }
    pub fn newAtom(self: *VM, xs: []const u8) !void {
        if (self.numObjects >= self.maxObjects) {
            self.gc();
        }
        const l = try self.allocator.create(Node.Atom);
        l.* = .{
            .name = try self.allocator.dupe(u8, xs),
        };
        l.base.next = self.lastNode;
        self.lastNode = &l.base;
        self.numObjects += 1;
        try self.push(&l.base);
    }
    pub fn newPair(self: *VM) !void {
        if (self.numObjects >= self.maxObjects) {
            self.gc();
        }
        const p = try self.allocator.create(Node.Pair);
        const fst = try self.pop();
        const snd = try self.pop();
        // std.debug.print("first: {any}; snd: {any}; \n", .{fst.id, snd.id});
        p.* = .{
            .fst = fst,
            .snd = snd,
        };
        p.base.next = self.lastNode;
        self.lastNode = &p.base;
        self.numObjects += 1;
        try self.push(&p.base);
    }
    pub fn newNumber(self: *VM, n: i32) !void {
        if (self.numObjects >= self.maxObjects) {
            self.gc();
        }
        const l = try self.allocator.create(Node.Number);
        l.* = .{
            .value = n
        };
        l.base.next = self.lastNode;
        self.lastNode = &l.base;
        self.numObjects += 1;
        try self.push(&l.base);
    }
    pub fn newBool(self: *VM, b: bool) !void {
        if (b) {
          try self.push(@"#t");
        } else {
          try self.push(@"#f");
        }
    }
    pub fn newBuiltin(self: *VM,  f: *const fn (*VM) anyerror!void) !void {
        if (self.numObjects >= self.maxObjects) {
            self.gc();
        }
        const func = try self.allocator.create(Node.Primitive);
        func.* = .{
            .body = f
        };
        func.base.next = self.lastNode;
        self.lastNode = &func.base;
        self.numObjects += 1;
        try self.push(&func.base);
    }
    pub fn newEnv(self: *VM) !void {
        try self.newList();
        try self.appendToListRev(); // push data
        try self.appendToListRev(); // push names;

        try self.push(self.env);
        try self.appendToListRev();
        self.env = try self.pop();
    }

    pub fn createInitialEnv(self: *VM) !void{
        const names: []const []const u8 = &.{
            "+", "-", "define", "lambda", "quote", "zero?",
            "*", "cond", "recur", "begin"
        };
        const procs: []const *const fn (*VM) anyerror!void = &.{
            _add, _sub, _define, _lambda, _quote, @"zero?",
            _mul, _cond, _recur, _begin
        };
        try self.newList();
        try self.newAtom("else");
        try self.appendToList();
        for (names) |n| {
            try self.newAtom(n);
            try self.appendToList();
        }
        try self.newList();
        try self.newBool(true);
        try self.appendToList();
        for (procs) |proc| {
            try self.newBuiltin(proc);
            try self.appendToList();
        }
        try self.newEnv();
        // return self.newEnv(&.{"+", "define"}, &.{try self.newBuiltin(_add), try self.newBuiltin(_define)});
    }

    pub fn markAll(self: *VM) void {
        mark(self.env);
        for(0..self.stackSize) |i| {
            mark(self.stack[i]);
        }
        for(0..self.protectedSize) |i| {
            mark(self.protected[i]);
        }
    }
    pub fn mark(node: *Node) void {
        if (node.marked) {
            return;
        }
        node.marked = true;
        switch (node.id) {
            .bool, .string, .atom, .number, .primitive, .nil, .void  => {},
            .procedure => {
                const p = node.cast(.procedure);
                mark(p.args);
                mark(p.body);
            },
            .vector => {
                const l = node.cast(.vector);
                for (l.xs) |x| { mark(x); }
                mark(&l.base);
            },
            .pair => {
                const p = node.cast(.pair);
                mark(p.fst);
                mark(p.snd);
            },
        }
    }
    pub fn sweep(self: *VM) void {
        var object:*?*Node = &self.lastNode;
        while (object.* != null) {
            if (!object.*.?.marked) {
                const unreached = object.*.?;
                // std.debug.print("collected: {any} \n", .{unreached});
                object.* = unreached.next;
                switch (unreached.id) {
                    .bool => {
                        self.allocator.destroy(unreached.cast(.bool));
                    },
                    .number => {
                        self.allocator.destroy(unreached.cast(.number));
                    },
                    .primitive => {
                        self.allocator.destroy(unreached.cast(.primitive));
                    },
                    .string => {self.allocator.free(unreached.cast(.string).s);},
                    .atom => {
                        const a = unreached.cast(.atom);
                        self.allocator.free(a.name);
                        self.allocator.destroy(a);

                    },
                    .pair => {
                        const p = unreached.cast(.pair);
                        self.allocator.destroy(p);
                    },
                    .vector => {
                        const l = unreached.cast(.vector);
                        self.allocator.free(l.xs);
                        self.allocator.destroy(l);
                    },
                    .procedure => {
                        const p = unreached.cast(.procedure);
                        // self.allocator.free(p.args);
                        // self.allocator.free(p.body);
                        self.allocator.destroy(p);
                    },
                    .nil, .void => {}
                }
                self.numObjects -=1;
            } else {
                object.*.?.marked = false;
                object = &(object.*.?.next);
            }
        }
    }
    pub fn gc(self: *VM) void {
        if (self.parsing) {
            return;
        }
        const numObjects = self.numObjects;
        self.markAll();
        self.sweep();
        self.maxObjects = if (self.numObjects == 0) InitialGCThreshold else self.numObjects * 2;
        std.debug.print("Collected {d} objects, {d} remaining.\n", .{numObjects - self.numObjects,
         self.numObjects});
    }
    pub fn printLastEnv(self: *VM) anyerror!void {
        const top = self.env.cast(.pair).fst;
        top.debugprint("lastenv:>");
    }
    pub fn _eval(self: *VM) anyerror!void {
        // self.env.debugprint("in eval:");
        // try self.printLastEnv();
        var prevEnv = self.env;
        try self.protect(prevEnv);
        defer {
             // self.env = self.unprotect() catch { @panic("missing protected environment");};
            _ = self.unprotect() catch { @panic("missing protected environment");};
            self.env = prevEnv;
        }
        var node = try self.pop();
        interp: while (true) {
            // try self.printLastEnv();
            switch (node.id) {
               .bool, .number, .string, .void, => { 
                    try self.push(node);
                    return;
                },
               .atom => {
                    if (getEnv(self.env, node.getName())) |y| {
                        try self.push(y);
                        return;
                    } else {
                        std.debug.print("name: {s}\n", .{node.cast(.atom).name});
                        return error.UnknownName;
                    }
                },
               .pair => {
                    const pair = (node).cast(.pair);
                    if (pair.fst.id == .atom) {
                       if (std.mem.eql(u8, "begin", pair.fst.cast(.atom).name)) {
                            try self.protect(node);
                            var x = pair.snd.cast(.pair);
                            // interpret all but last
                            while (x.snd.id != .nil) {
                                try self.push(x.fst);
                                try self._eval();
                                _ = try self.pop();
                                x = x.snd.cast(.pair);
                            }
                            // _ = try self.pop(); // drop pair
                            node = x.fst;
                            _ = try self.unprotect();
                            // jump to start
                            continue;
                       } else if (std.mem.eql(u8, "cond", pair.fst.cast(.atom).name)) {
                            const args = pair.snd;
                            try self.protect(args);
                            var nxt = args; // FIXME: protect args!
                            while (nxt.id != .nil) {
                               const a = nxt.cast(.pair).fst; //  [(zero? n) 1]
                               try self.push(a.cast(.pair).fst);
                               try self._eval();
                                const res = try self.pop();
                                if (res.cast(.bool).value) {
                                    // node =  a.cast(.pair).snd.cast(.pair).fst;
                                    // node.debugprint("in cond");
                                    // self.printStack();
                                    // try vm.push(a.cast(.pair).snd.cast(.pair).fst);
                                    try self.push(a.cast(.pair).snd);
                                    try self.newAtom("begin");
                                    try self.appendToList();
                                    node = try self.pop();
                                    self.unprotectOrDie();
                                    continue :interp;
                                }
                               nxt = nxt.cast(.pair).snd;
                            }
                            self.unprotectOrDie();
                            return error.NotExhastiveMatch;
                       } else if (std.mem.eql(u8, "if", pair.fst.cast(.atom).name)) {
                            // Node.debugprint(pair.snd);
                            continue;
                        } else if (std.mem.eql(u8, "define", pair.fst.cast(.atom).name)) {
                            try self.push(pair.snd);
                            try _define(self);
                            prevEnv = self.env;
                            return;
                        }
                    }
                    try self.push(pair.snd); //args
                    try self.push(pair.fst); // f
                    // self.printStack();
                    try self._eval();
                    // apply:
                    const f = try self.pop();
                    try self.protect(f);
                    if (f.id == .primitive) {
                        if (f.cast(.primitive).body == &_recur) {
                                std.debug.print(">>\n", .{});
                                // _ = try self.pop();
                                self.printStack();
                                try self._evalList();
                                self.env.cast(.pair).fst.cast(.pair).snd.cast(.pair).fst = try self.pop();
                                // Node.debugprint(self.env.cast(.pair).fst);
                                // self.printStack();
                                // replace args in env
                                // Node.debugprint(try self.head());
                                // try self.evalSeq();
                                // Node.debugprint(try self.head());
                            // const res = try self.pop();
                            // self.env = try self.pop();
                            // try self.push(res);
                                // const res = try self.pop();
                                // self.env = try self.pop();
                                // try self.push(res);
                                continue;
                                 // self.pop
                        }
                        try f.cast(.primitive).body(self);
                        _ = try self.unprotect();
                        return;
                    } else if (f.id == .procedure) {
                        // std.debug.print("procedure>>\n", .{});
                        // Node.debugprint(f);
                        const p = f.cast(.procedure);
                        // Node.debugprint(try self.head());
                        try self._evalList(); // eval args first
                        // Node.debugprint(p.env, "fact env:");

                        const args = try self.pop();
                        // try self.protect(self.env);
                        // try self.push(self.env);
                        self.env = p.env;
                        // p.args.debugprint("names, we pushing to env"); !!
                        try self.push(p.args); // first names;
                        // args.debugprint("args, we pushing to env"); !!
                        try self.push(args); // then data?
                        try self.newEnv();
                        // try self.push(p.body);
                        _ = try self.unprotect();

                        node = p.body;
                        // try self._eval();
                        // self.env = try self.unprotect();
                        continue;
                    } else {
                        return error.NotCallable;
                    }
                },
               else => { std.debug.panic("eval not implemented: {any}", .{node.id});}
            }
        }
    }
    pub fn _evalList(self: *VM) anyerror!void {
        const node = try self.pop();
        try self.protect(node);
        defer self.unprotectOrDie();

        // const m = node.len();
        // var xs = try std.ArrayList(*Node).initCapacity(self.allocator, m);
        // defer xs.deinit(self.allocator);

        // node.debugprint("in eval list");
        std.debug.assert(node.id == .pair or node.id == .nil);
        var x = node;
        var n:usize = 0;
        while (x.id != .nil) {
            const p = x.cast(.pair);
            try self.push(p.fst);
            // Node.debugprint(try self.head(), "1:");
            try self._eval();
            // xs.appendAssumeCapacity(try self.pop());
            // Node.debugprint(try self.head(), "2:");
            // try self._eval();
            // Node.debugprint(try self.head(), "3:");
            n += 1;
            x = p.snd;
        }
        try self.newList();
        // for (0..n) |i| {
        //     try self.push(xs.items[i]);
        //     try self.appendToList(); 
        // } // i hope the order is correct (apparently not)..
        for (0..n) |_| { try self.appendToListRev(); } // i hope the order is correct (apparently not)..
        // Node.debugprint(try self.head(), "result:");
        // try self.reverseList(n);
    }

    pub fn printStack(self: *VM) void {
        std.debug.print("stack: \n", .{});
        for (0..self.stackSize) |i| {
            Node.debugprint(self.stack[i], ">> ");
        }
        std.debug.print("--- \n", .{});
    }
    pub fn printProtected(self: *VM) void {
        std.debug.print("protected: \n", .{});
        for (0..self.protectedSize) |i| {
            Node.debugprint(self.protected[i], ">> ");
        }
        std.debug.print("--- \n", .{});
    }
    pub fn reverseList(self: *VM, n:usize) anyerror!void {
        var xs = try std.ArrayList(*Node).initCapacity(self.allocator, n);
        defer xs.deinit(self.allocator);
        var ys = try self.pop();
        try self.protect(ys);
        defer self.unprotectOrDie();
        for (0..n) |_| {xs.appendAssumeCapacity(ys.head()); ys = ys.tail();}
        try self.newList();
        for (0..n) |i| {
            try self.push(xs.items[i]);
            try self.appendToList();
        }
    }
};
// Closures and Scope: When a lambda expression is evaluated, it "remembers" the environment in which it was created.
// This forms a closure, allowing the created procedure to access variables that were in scope at the time it was defined,
// even when called from a different scope later.
// now tco!
pub fn main() !void {
    const buffer = 
    // \\(begin
    // \\(define x 10)
    // \\x)
    // \\ (define (add1 a) (+ a 1)) 
    // \\ (add1  3)
    // \\ (add1 5)
    // \\ (define (add2 a) (add1 a))
    // \\ (cond [#f 0] [else 3])
    // \\ (cond [else 1] )
       // \\ (define (add a b) (+ a b)) (add 2 3)
    // \\ (cond [(zero? 0) 1] [else 5])
    // \\ (define (factorial n)
    // \\      (cond
    // \\        [(zero? n) 1]
    // \\        [else (* n (factorial (- n 1)))]
    // \\      )
    // \\    )
    // \\  (factorial 5)
    // \\ (define (mysumm n)
    // \\      (cond
    // \\        [(zero? n) 1]
    // \\        [else (* 1 (add1 (- n 1)))] ; Recursive step: n * factorial of (n-1)
    // \\      )
    // \\    )
    // \\  (mysumm 0)
    
    // \\ (define (fact n r)
    // \\   (cond
    // \\     [(zero? n) r]
    // \\     [else (fact (- n 1) (* r n))]
    // \\   )
    // \\ )
    // \\ (fact 12 1)

    \\ (define (fact n r)
    \\   (cond
    \\     [(zero? n) r]
    \\     [else (fact (- n 1) (+ r 1))]
    \\   )
    \\ )
    \\ (fact 0 1)
    \\ (fact 5000 1)

    // \\ (define (fact n r)
    // \\   (cond
    // \\     [(zero? n) r]
    // \\     [else (fact (- n 1) (* r n))]
    // \\   )
    // \\ )
    // \\ (fact 5 1)

    //
        // \\ '(+ 2 3) '(quote (1 2 . (3))) '(you can 'me) '(+ 2 3)
            //  \\ (+ 2 3)
            // \\ (define (add1 a) (+ a 5) (+ a 1)) (add1 3)
            // \\ ((lambda (a b) (+ b a) ) 3 4)
            // \\ (define pi 3) (define (add a b) (+ a (add1 b))) (add pi pi)

           // \\ (define pi 3) (+ pi 2)
          // \\ (+ 2 3) (+) (+ 1) (+ (+ 2 3) 3)
          // \\ (+ 2 3) (define (pi x y) (+ x y)) (pi 0 3) (1 2) ()
        // \\ (define (pi x y) (+ x y)) (pi 2 3)
    ;
    // const buffer =
    //    \\ (#t (#f)  (+ foo . 32)) (a . (b . (c . (d . (e . ()))))) (null? obj)
    // ;
    var gpa = std.heap.GeneralPurposeAllocator(.{}).init;
    defer _ = gpa.deinit();
    const allocator = gpa.allocator();
    // var arena = std.heap.ArenaAllocator.init(allocator);
    // defer arena.deinit();
    var lexer = lex.Lexer.init(buffer);
    var vm = try VM.init(allocator);
    defer vm.destroy();
    // vm.parsing = true;
    var parser = Parser.init(&lexer, allocator, vm);
    try parser.parse();
    // vm.parsing = false;
    // try vm.push(node);
    const node = try vm.head();
    node.debugprint("parsed:");
    // std.debug.print("stack size: {d}\n", .{vm.stackSize});

    try vm._eval();
    const res = try vm.pop();
    vm.printStack();
    vm.printProtected();
    // try vm.printLastEnv();
    res.debugprint("res:");
    // var xs = node; // or nil
    // while (xs.id != .nil) {
    // // for (xs) |x| {
    //    // try vm.eval();
    //    //  const res = try vm.pop();
    //    // res.debugprint();
    //    // xs = xs.cast(.pair).snd;
    // }
   std.debug.print("\n", .{});
    // try GC.run(allocator);
    // ast.deinit();
    // const buffer = 
    //     \\ "\"" #\space #\newline . ...
    //     \\ #\a '() "foo" #( 123 ) + - ("bar") foo (bar) #t #f ; foo bar
    //     ;
    // var lexer = Tokenizer.init(buffer);
    // var token: Token = lexer.next() catch |e| {
    //         std.debug.print("lexer error: {any}", .{e});
    //         return;
    // };
    // while (token.id != .eof) {
    //     std.debug.print("Token: {any} {s}\n", .{token.id, token.slice(buffer)});
    //     token = lexer.next() catch |e| {
    //         std.debug.print("lexer error: {any}", .{e});
    //         return;
    //     };
    // }
}

