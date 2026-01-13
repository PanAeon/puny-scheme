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

    
    pub fn debugprint(self: *Node) void {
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
            try vm.evalList();
            // Node.debugprint(try vm.head());
            // must eval args first!
            const res = __fold(try vm.pop(), 0, __add); 
            try vm.newNumber(res);
     // std.debug.print("return from add:\n", .{});
}
pub fn _mul(vm: *VM) anyerror!void {
            const args = try vm.head();
            // Node.debugprint(try vm.head());
            if (!(args.id == .nil or args.id == .pair)) {
                 @panic("args must be a list");
            }
            try vm.evalList();
            // Node.debugprint(try vm.head());
            // must eval args first!
            const res = __fold(try vm.pop(), 1, __mul); 
            try vm.newNumber(res);
     // std.debug.print("return from add:\n", .{});
}
pub fn _sub(vm: *VM) anyerror!void {
            try vm.evalList();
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
    try vm.eval();
    const n = try vm.pop();
    // Node.debugprint(n);
    const isZero = (n.cast(.number).value == 0);
    try vm.newBool(isZero);
}

pub fn _recur(_: *VM) anyerror!void {
}

pub fn _cond(vm: *VM) anyerror!void {
    const args = try vm.head();
    var nxt = args;
    while (nxt.id != .nil) {
       const a = nxt.cast(.pair).fst; //  [(zero? n) 1]
       try vm.push(a.cast(.pair).fst);
       try vm.eval();
        const res = try vm.pop();
       // Node.debugprint(res);
        if (res.cast(.bool).value) {
            _ = try vm.pop(); // pop all args
            try vm.push(a.cast(.pair).snd.cast(.pair).fst);
            try vm.eval();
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
    const args = try vm.pop();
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
    try vm.push(args);
    try vm.newProc();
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

    pub fn init(allocator: std.mem.Allocator) !*VM {
        const vm = try allocator.create(VM);
        vm.* = .{
            .allocator = allocator,
        };
        try vm.createInitialEnv();
        // vm.env = try vm.createInitialEnv();
        return vm;
    }
    pub fn destroy(self: *VM) void {
        self.stackSize = 0;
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
            "*", "cond", "recur"
        };
        const procs: []const *const fn (*VM) anyerror!void = &.{
            _add, _sub, _define, _lambda, _quote, @"zero?",
            _mul, _cond, _recur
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
    pub fn _eval(self: *VM) anyerror!void {
        while (true) {
            var node = try self.pop();
            switch (node.id) {
               .bool, .number, .string => { return;},
               .atom => {
                    if (getEnv(self.env, node.cast(.atom).name)) |y| {
                        _ = try self.pop();
                        try self.push(y);
                        return;
                    } else {
                        return error.UnknownName;
                    }
                },
               .pair => {
                    const pair = (try self.head()).cast(.pair);
                    if (pair.fst.id == .atom) {
                       if (std.mem.eql(u8, "begin", pair.fst.cast(.atom).name)) {
                            var x = pair;
                            // interpret all but last
                            while (x.snd.id != .nil) {
                                try self.push(x.fst);
                                try self._eval();
                                _ = try self.pop();
                                x = x.snd.cast(.pair);
                            }
                            _ = try.self.pop(); // drop pair
                            try self.push(x.fst);
                            // jump to start
                            continue;
                       }
                    }
                    try self.push(pair.snd); //args
                    try self.push(pair.fst); // f
                    try self.eval();
                    // apply:
                    const f = try self.pop();
                    if (f.id == .primitive) {
                        const g = f.cast(.primitive);
                        // const args = try self.pop();
                        try g.body(self);
                        return;
                    } else if (f.id == .procedure) {
                        // Node.debugprint(f);
                        const p = f.cast(.procedure);
                        try self.evalList(); // eval args first
                        const args = try self.pop();
                        try self.push(self.env);
                        self.env = p.env;
                        try self.push(p.args); // first names;
                        try self.push(args); // then data?
                        try self.newEnv();
                        try self.push(p.body);
                        try self.evalSeq(); // we need a loop here to support tailrec? now we need an IP?
                        const res = try self.pop();
                        self.env = try self.pop();
                        try self.push(res);
                        // self.env = self.env.cast(.pair).snd;
                        //p.args
                        return;
                    } else {
                        return error.NotCallable;
                    }
                    // try self.apply();
                },
               else => { std.debug.panic("eval not implemented: {any}", .{node.id});}
            }
        }
    }
    pub fn eval(self: *VM) anyerror!void {
        const node = try self.head();
        switch (node.id) {
           .bool, .number, .string => {},
           .atom => {
                const a = node.cast(.atom);
                if (getEnv(self.env, a.name)) |x| {
                    _ = try self.pop();
                    try self.push(x);
                } else {
                    return error.UnknownName;
                }
            },
           .pair => try self.evalPair(),
           else => { std.debug.panic("eval not implemented: {any}", .{node.id});}
        }
    }
    pub fn evalSeq(self: *VM) anyerror!void {
        const node = try self.head();
        std.debug.assert(node.id == .pair or node.id == .nil);
        var x = node;
        var n:usize = 0;
        var res:*Node = _void;
        while (x.id != .nil) {
            const p = x.cast(.pair);
            try self.push(p.fst);
            // Node.debugprint(try self.head());
            try self.eval();
            res = try self.pop();
            n += 1;
            x = p.snd;
        }
        _ = try self.pop();
        try self.push(res);
        // try self.newList();
        // for (0..n) |_| { try self.appendToListRev(); } // i hope the order is correct
        // Node.debugprint(try self.head());
        // const list = try self.pop();
        // _ = try self.pop(); // drop old args
        // try self.push(list);
    }
    pub fn evalList(self: *VM) anyerror!void {
        const node = try self.head();
        std.debug.assert(node.id == .pair or node.id == .nil);
        var x = node;
        var n:usize = 0;
        while (x.id != .nil) {
            const p = x.cast(.pair);
            try self.push(p.fst);
            // Node.debugprint(try self.head());
            try self.eval();
            n += 1;
            x = p.snd;
        }
        try self.newList();
        for (0..n) |_| { try self.appendToListRev(); } // i hope the order is correct
        // Node.debugprint(try self.head());
        const list = try self.pop();
        _ = try self.pop(); // drop old args
        try self.push(list);
    }
    pub fn evalPair(self: *VM) !void {
        const pair = (try self.pop()).cast(.pair);
        const f = pair.fst;
        const args = pair.snd;
        try self.push(args);
        try self.push(f);
        try self.eval();
        // const g = try self.head();
        // if (g.id == .primitive) {
        //      if (g.cast(.primitive).body == &_recur) {
        //         std.debug.print(">>\n", .{});
        //         _ = try self.pop();
        //         // self.printStack();
        //         try self.evalList();
        //         self.env.cast(.pair).fst.cast(.pair).snd.cast(.pair).fst = try self.pop();
        //         // Node.debugprint(self.env.cast(.pair).fst);
        //         // self.printStack();
        //         // replace args in env
        //         // Node.debugprint(try self.head());
        //         try self.evalSeq();
        //         Node.debugprint(try self.head());
        //     // const res = try self.pop();
        //     // self.env = try self.pop();
        //     // try self.push(res);
        //         // const res = try self.pop();
        //         // self.env = try self.pop();
        //         // try self.push(res);
        //         return;
        //          // self.pop
        //      }
        //  }
            // std.debug.print("evaluated: \n", .{});
        // Node.debugprint(try self.head());
        // eval args, but not for define?...
        try self.apply();
    }

    pub fn apply(self: *VM) !void {
        const f = try self.pop();
        if (f.id == .primitive) {
            const g = f.cast(.primitive);
            // const args = try self.pop();
            try g.body(self);
            return;
        } else if (f.id == .procedure) {
            // Node.debugprint(f);
            const p = f.cast(.procedure);
            try self.evalList(); // eval args first
            const args = try self.pop();
            try self.push(self.env);
            self.env = p.env;
            try self.push(p.args); // first names;
            try self.push(args); // then data?
            try self.newEnv();
            try self.push(p.body);
            try self.evalSeq(); // we need a loop here to support tailrec? now we need an IP?
            const res = try self.pop();
            self.env = try self.pop();
            try self.push(res);
            // self.env = self.env.cast(.pair).snd;
            //p.args
            return;
        } else {
            return error.NotCallable;
        }
    }
    pub fn printStack(self: *VM) void {
        std.debug.print("stack: \n", .{});
        for (0..self.stackSize) |i| {
            Node.debugprint(self.stack[i]);
        }
        std.debug.print("--- \n", .{});
    }
};
// Closures and Scope: When a lambda expression is evaluated, it "remembers" the environment in which it was created.
// This forms a closure, allowing the created procedure to access variables that were in scope at the time it was defined,
// even when called from a different scope later.
// now tco!
pub fn main() !void {
    const buffer = 
    // \\ (cond [else 5])
    // \\ (define (factorial n)
    // \\      (cond
    // \\        [(zero? n) 1] ; Base case: factorial of 0 is 1
    // \\        [else (* n (factorial (- n 1)))] ; Recursive step: n * factorial of (n-1)
    // \\      )
    // \\    )
    // \\  (factorial 5)
    \\ (define (fact n r)
    \\   (cond
    \\     [(zero? n) r]
    \\     [else (fact (- n 1) (* r n))]
    \\   )
    \\ )
    \\ (fact 5 1)
    //
        // \\ '(+ 2 3) '(quote (1 2 . (3))) '(you can 'me)
            // \\ (lambda (a b) (+ a b) (+ a b)) 
            //  \\ (+ 2 3)
            // \\ (define (add1 a) (+ a 1))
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
    node.debugprint();
    // std.debug.print("stack size: {d}\n", .{vm.stackSize});

    try vm.evalSeq();
    const res = try vm.pop();
    res.debugprint();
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

