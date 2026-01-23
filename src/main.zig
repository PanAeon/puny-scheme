const std = @import("std");
const builtin = @import("builtin");
const GC = @import("GC.zig");
const lex = @import("lexer.zig");
const Stack = @import("Stack.zig").Stack;
const linenoise = @import("linenoise.zig");

const VMError = error{
    StackOverflow,
    StackUnderflow,
    UnknownName,
    IllegalDefine,
    MultipleExprsAfterId,
    NotAList,
    NotCallable,
    ArityMismatch,
    NotExhastiveMatch,
    IllegalArgument,
    AssignmentDisallowed,
    InvalidSyntaxDefinition,
    NotImplemented,
    UserError,
    ArgsTooLong
};

const ParserError = error{ WrongImproperList, IllegalUseOfDot, UnmatchedParen, UnmatchedRParen };

pub const _nil: NodePtr  = NodePtr.initU64(0, .{ .id = .nil });
pub const _void: NodePtr = NodePtr.initU64(1, .{ .id = .void });
pub const @"#t": NodePtr = NodePtr.initU64(2, .{ .id = .bool });
pub const @"#f": NodePtr = NodePtr.initU64(3, .{ .id = .bool });

// 0x0000 0048  1030 8C90 0200
//   └───┬───┘  └─────┬──────┘
//   Data Bits  48-bit Address
//              7fff 7d55 16f0
const CanonicalAddressSize:u64 = 48;
const PtrMask:u64   = 0x0000FFFFFFFFFFFF;
const FloatMask:u64 = 0x00000000FFFFFFFF;
const IntMask:u64   = 0x0000FFFFFFFFFFFF;

//credit https://vectrx.substack.com/p/pointer-tagging-in-c-the-art-of-packing
pub const NodePtr = struct {
    ptr: u64,

    pub const Tag = packed struct (u16) {
        id: NodePtr.Id,
        _ : u11 = 0,
    };

    pub const Id = enum (u5) {
        atom,
        intNumber,
        floatNumber,
        string,
        bool,
        primitive,
        procedure,
        pair,
        nil,
        vector,
        void,
        currentCont,

        pub fn Type(comptime id: Id) type {
            return switch (id) {
                .atom => Node.Atom,
                .intNumber => Node.Atom,
                .floatNumber => NodePtr,
                .string => Node.String,
                .bool => Node.String,
                .primitive => Node.Primitive,
                .procedure => Node.Procedure,
                .vector => Node.Vector,
                .pair => Node.Pair,
                .nil => Node.Nil,
                .void => Node,
                .currentCont => Node.CurrentCont,
            };
        }
    };

    pub fn initU64(p: u64, tag: Tag) NodePtr {
        var _p: NodePtr = .{ .ptr = p};
        _p.packTag(tag);
        return _p;
    }

    pub fn init(p: *Node, tag: Tag) NodePtr {
        var _p: NodePtr = .{ .ptr = @as(u64, @intFromPtr(p)) };
        _p.packTag(tag);
        return _p;
    }

    pub fn packTag(self: *NodePtr, data: Tag) void {
        const packedData = @as(u64, @as(u16, @bitCast(data))) << CanonicalAddressSize;
        const maskedPtr = self.ptr & PtrMask;
        self.ptr = packedData | maskedPtr;
    }

    pub fn extractTag(self: *const NodePtr) Tag {
        return @bitCast(@as(u16, @intCast(self.ptr >> CanonicalAddressSize)));
    }

    pub fn raw(self: *const NodePtr) *Node {
        var masked = self.ptr & PtrMask;
        if (builtin.cpu.arch == .x86_64) {
            const signBit = @as(u64, 1) << @as(u64, 47);
            const signExtensionBits:u64 = 0xFFFF000000000000;
            if ((masked & signBit) != 0) {
              masked |= signExtensionBits;
            }
        }
        return @ptrFromInt(masked);
    }
    pub fn setRawPointer(self: *NodePtr, p: *Node) void {
        const data = self.extractTag();
        self.ptr = @intFromPtr(p);
        self.packTag(data);
    }
    // -------------------------- Node API -------------------------------------

    pub fn getId(self: *const NodePtr) Id {
        return self.extractTag().id;
    }
    pub fn getBoolValue(self: *const NodePtr) bool {
        if (self.getId() != .bool) {
            std.debug.panic("can't get bool value from: {}", .{self.getId()});
        }
        return self.equal(&@"#t");
    }

    pub fn getIntValue(self: *const NodePtr) i48 {
        if (self.getId() != .intNumber) {
            std.debug.panic("can't get intvalue from: {}", .{self.getId()});
        }
        return @bitCast(@as(u48, @truncate(self.ptr & IntMask)));
    }
    pub fn tryGetIntValue(self: *const NodePtr) anyerror!i48 {
        if (self.getId() != .intNumber) {
            std.debug.print("is not int: {d}", .{self.getId()});
            return error.IllegalArgument;
        }
        return @bitCast(@as(u48, @truncate(self.ptr & IntMask)));
    }
    
    pub fn getFloatValue(self: *const NodePtr) f32 {
        if (self.getId() != .floatNumber) {
            std.debug.panic("can't get float value from: {}", .{self.getId()});
        }
        return @bitCast(@as(u32, @truncate(self.ptr & FloatMask)));
    }
    pub fn tryGetFloatValue(self: *const NodePtr) anyerror!f32 {
        if (self.getId() != .floatNumber) {
            std.debug.panic("can't get float value from: {}", .{self.getId()});
        }
        return @bitCast(@as(u32, @truncate(self.ptr & FloatMask)));
    }

    pub fn equal(a: *const NodePtr, b: *const NodePtr) bool {
        return ((a.ptr == b.ptr) and (a.extractTag() == b.extractTag()));
    }

    pub fn cast(self: *const NodePtr, comptime id: Id) *id.Type() {
        if (self.getId() != id) {
            std.debug.panic("wrong cast expected: {}, got: {}", .{ id, self.getId() });
        }
        return @alignCast(@fieldParentPtr("base", self.raw()));
    }

    pub fn tryCast(self: *const NodePtr, comptime id: Id) anyerror!*id.Type() {
        if (self.getId() != id) {
            std.debug.print("{} is not  {}\n", .{self.getId(), id});
            return error.IllegalArgument;
        }
        return @alignCast(@fieldParentPtr("base", self.raw()));
    }



    pub fn convertToFloat(self: *const NodePtr) anyerror!f32 {
            if (self.getId() == .floatNumber) {
              return self.getFloatValue();
            } else if (self.getId() == .intNumber) {
              return @floatFromInt(self.getIntValue());
            } else {
                return error.IllegalArgument;
            }
    }

    pub fn isMacro(self: *const NodePtr) bool {
        if (self.getId() == .procedure) {
            return self.cast(.procedure).isMacro;
        } else if (self.getId() == .primitive) {
            return self.cast(.primitive).isMacro;
        }
        return false;
    }

    pub fn debugprint(self: *const NodePtr, msg: []const u8) void {
        std.debug.print("{s} ", .{msg});
        self.print();
        std.debug.print("\n", .{});
    }
    pub fn printList(n: *const NodePtr) void {
        const p = n.cast(.pair);
        std.debug.print("(", .{});
        print(&p.fst);
        var x = p.snd;
        while (x.getId() == .pair) {
            var p1 = x.cast(.pair);
            print(&p1.fst);
            x = p1.snd;
        }
        // std.debug.print(" . ", .{});
        if (x.getId() != .nil) {
            std.debug.print(". ", .{});
            print(&x);
        }
        std.debug.print(")", .{});
    }
    pub fn print(n: *const NodePtr) void {
        switch (n.getId()) {
            .atom => {
                const b = n.cast(.atom);
                std.debug.print("'{s} ", .{b.name});
            },
            .pair => {
                const p = n.cast(.pair);
                std.debug.print("'(", .{});
                print(&p.fst);
                var x = p.snd;
                while (x.getId() == .pair) {
                    var p1 = x.cast(.pair);
                    print(&p1.fst);
                    x = p1.snd;
                }
                // std.debug.print(" . ", .{});
                if (x.getId() != .nil) {
                    std.debug.print(". ", .{});
                    print(&x);
                }
                std.debug.print(") ", .{});
            },
            .nil => {
                std.debug.print("() ", .{});
            },
            .void => {},
            .currentCont => {
                std.debug.print("<continuation>", .{});
            },
            .intNumber => {
                std.debug.print("{d} ", .{n.getIntValue()});
            },
            .floatNumber => {
                std.debug.print("{d} ", .{n.getFloatValue()});
            },
            .primitive => {
                const p = n.cast(.primitive);
                if (p.isMacro) {
                    std.debug.print("<builtin macro> {s}", .{p.name});
                } else {
                    std.debug.print("<builtin> {s}", .{p.name});
                }
            },
            .vector => {
                const v = n.cast(.vector);
                std.debug.print("#(", .{});
                for (v.xs) |x| {
                    print(&x);
                }
                std.debug.print(")", .{});
            },
            .procedure => {
                const p = n.cast(.procedure);
                if (p.isMacro) {
                  std.debug.print("( <macro>", .{});
                } else {
                  std.debug.print("( ...", .{});
                }
                p.args.print();
                p.body.printList();
                std.debug.print(")", .{});
            },
            .string => {
                const b = n.cast(.string);
                std.debug.print("\"{s}\" ", .{b.s});
            },
            .bool => {
                if (n.getBoolValue()) {
                    std.debug.print("#t ", .{});
                } else {
                    std.debug.print("#f ", .{});
                }
            },
        }
    }

    pub fn getName(self: *const NodePtr) []const u8 {
        if (self.getId() != .atom) {
            std.debug.panic("can't getName on {any}", .{self.getId()});
        }
        return self.cast(.atom).name;
    }

    pub fn head(self: *const NodePtr) NodePtr {
        if (self.getId() != .pair) {
            std.debug.panic("can't head on {any}", .{self.getId()});
        }
        return self.cast(.pair).fst;
    }
    pub fn tryHead(self: *const NodePtr) anyerror!NodePtr {
        if (self.getId() != .pair) {
            return error.IllegalArgument;
        }
        return self.cast(.pair).fst;
    }
    pub fn tail(self: *const NodePtr) NodePtr {
        if (self.getId() != .pair) {
            std.debug.panic("can't head on {any}", .{self.getId()});
        }
        return self.cast(.pair).snd;
    }

    pub fn len(self: *const NodePtr) i48 {
        if (self.getId() == .nil) {
            return 0;
        } else if (self.getId() == .pair) {
            return 1 + self.tail().len();
        } else {
            return 1;
        }
    }
    pub fn isImproperList(self: *const NodePtr) bool { // TODO: replace with iteration
        if (self.getId() == .nil) {
            return false;
        } else if (self.getId() == .pair) {
            return isImproperList(&self.tail());
        } else {
            return true;
        }
    }

};


pub fn intNumberFromPtr(ptr: *NodePtr) i48 {
    const maskedPtr:u64 = @intFromPtr(ptr) & PtrMask;
    const truncated: u48 = @truncate(maskedPtr);
    return @bitCast(truncated);
}

pub fn ptrFromIntNumber(num: i48) *NodePtr {
    var masked: u64 = @as(u48, @bitCast(num));
    if (builtin.cpu.arch == .x86_64) {
        const signBit = @as(u64, 1) << @as(u64, 47);
        const signExtensionBits:u64 = 0xFFFF000000000000;
        if ((masked & signBit) != 0) {
          masked |= signExtensionBits;
        }
    }
    return @ptrFromInt(masked);
}


pub const Node = struct {
    marked: bool = false,
    next: ?NodePtr = null,



    pub const Primitive = struct { 
        base: Node = .{}, 
        body: *const fn (*VM) anyerror!void, name: []const u8,
        isMacro: bool = false
    };

    pub const Procedure = struct {
        base: Node = .{},
        args: NodePtr,
        body: NodePtr,
        optimized: ?NodePtr = null,
        env: NodePtr,
        isMacro: bool = false
    };

    pub const Atom = struct { base: Node = .{}, name: []const u8 };
    pub const Vector = struct {
        base: Node = .{},
        xs: []NodePtr,
    };
    pub const Pair = struct {
        base: Node = .{},
        fst: NodePtr,
        snd: NodePtr,
    };
    pub const String = struct {
        base: Node = .{},
        s: []u8,
    };
    pub const Bool = struct { base: Node = .{}, value: bool };

    pub const Nil = struct {
        base: Node = .{},
    };

    pub const CurrentCont = struct {
        base: Node = .{},
        callStack: []StackFrame,
        returnStack: []NodePtr,
    };
};

pub const Parser = struct {
    lexer: lex.Lexer = undefined,
    allocator: std.mem.Allocator,
    vm: *VM,
    token: lex.Token = undefined,

    pub fn init(vm: *VM, allocator: std.mem.Allocator) Parser {
        return .{
            .allocator = allocator,
            .vm = vm,
        };
    }

    pub fn parse(self: *Parser, buff: [:0]const u8) !void {
        self.lexer = lex.Lexer.init(buff);
        try self.parseExprs();
    }

    pub fn parseExprs(self: *Parser) !void {
        var n: usize = 0;
        while (true) {
            self.token = try self.lexer.nextToken();
            if (self.token.id == .eof) {
                break;
            }
            try self.parseExpr();
            n += 1;
        }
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
                    n -= 1;
                }
                for (0..n) |_| {
                    try self.vm.appendToListRev();
                }
            },
            .intNumber => {
                const n = try std.fmt.parseInt(i48, self.token.slice(self.lexer.yyinput), 0);
                try self.vm.newIntNumber(n);
            },
            .floatNumber => {
                const n = try std.fmt.parseFloat(f32, self.token.slice(self.lexer.yyinput));
                try self.vm.newFloatNumber(n);
            },
            .string => {
                // TODO: deal with \\
                const slice = self.token.slice(self.lexer.yyinput);
                try self.vm.newString(slice[1..(slice.len - 1)]);
            },
            .identifier => {
                try self.vm.newAtom(self.token.slice(self.lexer.yyinput));
            },
            .quote => {
                self.token = try self.lexer.nextToken();
                try self.parseExpr();
                try self.vm.newList();
                try self.vm.appendToListRev();
                try self.vm.newAtom("quote");
                try self.vm.appendToList();
            },
            .quasiquote => {
                self.token = try self.lexer.nextToken();
                try self.parseExpr();
                try self.vm.newList();
                try self.vm.appendToListRev();
                try self.vm.newAtom("quasiquote");
                try self.vm.appendToList();
            },
            .unquote => {
                self.token = try self.lexer.nextToken();
                try self.parseExpr();
                try self.vm.newList();
                try self.vm.appendToListRev();
                try self.vm.newAtom("unquote");
                try self.vm.appendToList();
            },
            .unquote_splicing => {
                self.token = try self.lexer.nextToken();
                try self.parseExpr();
                try self.vm.newList();
                try self.vm.appendToListRev();
                try self.vm.newAtom("unquote-splicing");
                try self.vm.appendToList();
            },
            .eof => {
                return error.UnmatchedParen;
            },
            .rparen => {
                return error.UnmatchedRParen;
            },
            else => {
                std.debug.panic("not implemented {any}\n", .{self.token.id});
            },
        }
    }
    pub fn parseList(self: *Parser, n: *usize) !bool {
        while (true) {
            self.token = try self.lexer.nextToken();
            if (self.token.id == .rparen) {
                break;
            }
            if (self.token.id == .identifier and std.mem.eql(u8, ".", self.token.slice(self.lexer.yyinput))) {
                if (n.* == 0) {
                    return error.IllegalUseOfDot;
                }
                self.token = try self.lexer.nextToken();
                try self.parseExpr();
                n.* += 1;
                self.token = try self.lexer.nextToken();
                if (self.token.id != .rparen) {
                    _ = try self.vm.returnStack.pop();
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



pub fn assertArityEq(expected: i48, actual: i48) anyerror!void {
    if (expected != actual) {
        return error.ArityMismatch;
    }
}
pub fn assertArityGreaterOrEq(expected: i48, actual: i48) anyerror!void {
    if (actual < expected) {
        return error.ArityMismatch;
    }
}

pub fn hasFloats(vm: *VM, n: i48) bool {
    for (0..@intCast(n)) |i| {
        const j = vm.returnStack.size - 1 - i ;
        if (j < 0) {
            @panic("return stack underflow");
        }
        if (vm.returnStack.items[j].getId() == .floatNumber) {
            return true;
        }
    }
    return false;
}

pub fn __set(vm: *VM) anyerror!void {
    _ = try vm.returnStack.pop();
    // vm.printReturnStack();
    const value = try vm.returnStack.pop();
    const name = (try (try vm.returnStack.pop()).tryCast(.atom)).name;
    if (getEnvRef(vm.env, name)) |ref| {
        ref.* = value;
    } else {
        return error.AssignmentDisallowed;
    }
    try vm.returnStack.push(_void);
}
// TODO:  (apply + 1 2 3 '(1 2 3))
pub fn apply(vm: *VM) anyerror!void {
    // std.debug.print("in apply\n", .{});
    // vm.printReturnStack();
    const _n  = (try vm.returnStack.pop()).getIntValue();
    _ = &_n;
    const f = try vm.returnStack.pop();
    const args = (try vm.returnStack.pop());
    // const f = pair.snd.head();
    const n =args.len();
    try vm.pushStackFrame(vm.builtins.__ap, vm.env, n, .{.isReturn = true});
    try vm.returnStack.push(args);
    try vm._evalList();
    try vm.pushStackFrame(f, vm.env, args.len(), .{});
    std.debug.print("out of apply\n", .{});
}

pub fn @"define-macro"(vm: *VM) anyerror!void {
    const n = (try vm.returnStack.pop()).getIntValue();
    try assertArityGreaterOrEq(2, n);
    const _p = try vm.returnStack.pop();
    vm.protect(_p);
    const p = try _p.tryCast(.pair);
    const name = p.fst;
    const args = p.snd;
    // try vm.returnStack.push(&keyword.base);
    // try vm.pushStackFrame(vm.getBuiltin("define-macro1"), vm.env, 2, .{.isReturn = true});
    // try vm.pushStackFrame(transformer_spec, vm.env, 0, .{});



    try vm.newList();
    for (0.. @intCast(n-1)) |_| {
        try vm.appendToListRev();
    }
    try vm.reverseList();
    // if (body.id == .pair) { // TODO: think about this
    //   try vm.returnStack.push(body);
    // } else {
    //     try vm.newList();
    //     try vm.returnStack.push(body);
    //     try vm.appendToList();
    // }
        try vm.newAtom("begin"); // TODO: insert begin only if not already there
        try vm.appendToList();

    const body = try vm.returnStack.pop();
    vm.protect(body);


    try vm.returnStack.push(name);
    try vm.returnStack.push(vm.env);
    try vm.returnStack.push(body);
    // Node.debugprint(try vm.head());
    try vm.returnStack.push(args);
    try vm.newProc(true);
    const proc = try vm.returnStack.head();
    proc.cast(.procedure).env = vm.env;
    try vm.appendToLastEnv();
    proc.cast(.procedure).env = vm.env;
    try vm.returnStack.push(_void);
}

pub fn _define(vm: *VM) anyerror!void {
    const args = try vm.returnStack.pop();
    vm.protect(args);
    const argsLength = args.len();
    if (argsLength < 2) {
        return error.IllegalDefine;
    }
    if (args.cast(.pair).fst.getId() == .atom) {
        if (argsLength != 2) {
            return error.MultipleExprsAfterId;
        }
        try vm.returnStack.push(args.cast(.pair).fst);
        try vm.pushStackFrame(vm.getBuiltin("_define1"), vm.env, 2, .{.isReturn = true});
        try vm.pushStackFrame(args.cast(.pair).snd.cast(.pair).fst, vm.env, 0, .{});
        return;
        // try vm.returnStack.push(args.cast(.pair).snd.cast(.pair).fst);
        // try vm.appendToLastEnv();
    } else if (args.cast(.pair).fst.getId() == .pair) {
        const len = args.cast(.pair).fst.len();
        const xs = args.cast(.pair).fst.cast(.pair);
        if (len == 0) {
            @panic("define requires at least function name");
        }
        const name = xs.fst;
        if (name.getId() != .atom) {
            @panic("function name must be identifier");
        }

        try vm.returnStack.push(name);
        try vm.returnStack.push(vm.env);
        try vm.returnStack.push(args.tail());
        try vm.newAtom("begin");
        try vm.appendToList();
        try vm.returnStack.push(xs.snd);
        try vm.newProc(false);
        const proc = try vm.returnStack.head();
        try vm.appendToLastEnv();
        proc.cast(.procedure).env = vm.env;
        doLexicalScoping(vm, proc.cast(.procedure));
        try vm.returnStack.push(_void);
    } else {
        std.debug.print("can't define not atom, got: {}\n", .{args.cast(.pair).fst.getId()});
    }
}

// yeah, only we need to expand all macros first...
pub fn doLexicalScoping(vm: *VM, proc: *Node.Procedure) void {
    proc.optimized = traverseLambda(vm, proc.body, proc.args, proc.env) catch { @panic("something went wrong"); };
    // proc.optimized.?.debugprint("optimized");
    vm.protectStack.clear();
}
pub fn getArgPos(args: NodePtr, name: []const u8) ?i48 {
    var i:i48 = 0;
    var xs = args;
    while (xs.getId() == .pair) {
        const p = xs.cast(.pair);
        if (std.mem.eql(u8, name, p.fst.cast(.atom).name)) {
            return i;
        }
        i += 1;
        xs = p.snd;
    }
    
    return null;
}

pub fn traverseLambda(vm: *VM, node: NodePtr, args: NodePtr, env: NodePtr) anyerror!NodePtr {
    const id = node.getId();
    switch (id) {
        .pair => {
            const p = node.cast(.pair);
            const h = try traverseLambda(vm, p.fst, args, env);
            const t = try traverseLambda(vm, p.snd, args, env);
            try vm.returnStack.push(t);
            try vm.returnStack.push(h);
            try vm.newPair();
            const p1 = try vm.returnStack.pop(); 
            vm.protect(p1);
            return p1;
        },
        .atom => {
            const atom = node.cast(.atom);
            if (getArgPos(args, atom.name)) |pos| {
                try vm.newList();
                try vm.newIntNumber(pos);
                try vm.appendToList();
                try vm.returnStack.push(vm.builtins.__retrieveArg);
                try vm.appendToList();
                const res = try vm.returnStack.pop();
                vm.protect(res);
                return res;
            } if (getEnvRef(env, atom.name)) |ref| { // ref is a *NodePtr, so we can pack it
                try vm.newList();
                try vm.newIntNumber(intNumberFromPtr(ref));
                try vm.appendToList();
                try vm.returnStack.push(vm.builtins.__retrieve);
                try vm.appendToList();
                const res = try vm.returnStack.pop();
                vm.protect(res);
                return res;
            } else {
                return node;
            }
        },
        else => {
            return node;
        }
    }
}


pub fn _define1(vm: *VM) anyerror!void {
    _ = (try vm.returnStack.pop()).getIntValue();
    try vm.appendToLastEnv();
    try vm.returnStack.push(_void);
}

pub fn _lambda(vm: *VM) anyerror!void {
    const params = try vm.returnStack.pop();
    vm.protect(params);
    const args = params.head();
    const body = params.tail();
    try vm.returnStack.push(vm.env);
    try vm.returnStack.push(body);
        try vm.newAtom("begin"); // TODO: insert begin only if not already there
        try vm.appendToList();
    // Node.debugprint(try vm.head());
    try vm.returnStack.push(args);
    try vm.newProc(false);
    const proc = try vm.returnStack.head();
    proc.cast(.procedure).env = vm.env;
    doLexicalScoping(vm, proc.cast(.procedure));
}

pub fn __sub(vm: *VM) anyerror!void {
    const n = (try vm.returnStack.pop()).getIntValue();
    try assertArityGreaterOrEq(1, n);
    if (hasFloats(vm, n)) {
        var res:f32 = (try (try vm.returnStack.pop()).convertToFloat());
        if (n == 1) {
          try vm.newFloatNumber(-res);
          return;
        }
        for (1..@intCast(n)) |_|{
            res -= (try (try vm.returnStack.pop()).convertToFloat());
        }
        try vm.newFloatNumber(res);
    } else {
        var res:i48 = (try (try vm.returnStack.pop()).tryGetIntValue());
        if (n == 1) {
          try vm.newIntNumber(-res);
          return;
        }
        for (1..@intCast(n)) |_|{
            res -= (try (try vm.returnStack.pop()).tryGetIntValue());
        }
        try vm.newIntNumber(res);
    }

}
// quotient     remainder     modulo
// max          min           abs
// numerator    denominator   gcd
// lcm          floor         ceiling
// truncate     round         rationalize
// expt
//
// procedure:  (number? obj) 
// procedure:  (real? obj) 
// procedure:  (integer? obj)
//
// procedure:  (= z1 z2 z3 ...) 
// procedure:  (< x1 x2 x3 ...) 
// procedure:  (> x1 x2 x3 ...) 
// procedure:  (<= x1 x2 x3 ...) 
// procedure:  (>= x1 x2 x3 ...)
// These procedures return #t if their arguments are (respectively): equal, monotonically increasing, monotonically decreasing, monotonically nondecreasing, or monotonically nonincreasing.
// 

//
// library procedure:  (max x1 x2 ...) 
// library procedure:  (min x1 x2 ...)
//  (abs x)
//  procedure:  (floor x) 
// procedure:  (ceiling x) 
// procedure:  (truncate x) 
// procedure:  (round x)
// procedure:  (exp z) 
// procedure:  (log z) 
// procedure:  (sin z) 
// procedure:  (cos z) 
// procedure:  (tan z) 
// procedure:  (asin z) 
// procedure:  (acos z) 
// procedure:  (atan z) 
// procedure:  (atan y x)
// procedure:  (sqrt z)
// procedure:  (number->string z) 
// procedure:  (number->string z radix)
// procedure:  (string->number string) 
// procedure:  (string->number string radix)
// library procedure:  (not obj)
//

pub fn @"="(vm: *VM) anyerror!void {
    const n = (try vm.returnStack.pop()).getIntValue();
    try assertArityGreaterOrEq(1, n);
    var res = true;
    if (hasFloats(vm, n)) {
        const first:f32 = try (try vm.returnStack.pop()).convertToFloat();
        for (1..@intCast(n)) |_|{
            res &= (first == try (try vm.returnStack.pop()).convertToFloat());
        }
    } else {
        const first = (try (try vm.returnStack.pop()).tryGetIntValue());
        for (1..@intCast(n)) |_|{
            res &= first == (try (try vm.returnStack.pop()).tryGetIntValue());
        }
    }
    try vm.newBool(res);
}
pub fn @"positive?"(vm: *VM) anyerror!void {
    const numArgs = (try vm.returnStack.pop()).getIntValue();
    try assertArityEq(1, numArgs);
    const n = try vm.returnStack.pop();
    var positive = false;
    if (n.getId() == .intNumber) {
      positive = (try n.tryGetIntValue()) > 0;
    } else if (n.getId() == .floatNumber) {
      positive = (try n.tryGetFloatValue()) > 0.0;
    } else {
        return error.IllegalArgument;
    }
    try vm.newBool(positive);
}

pub fn @"zero?"(vm: *VM) anyerror!void {
    const numArgs = (try vm.returnStack.pop()).getIntValue();
    try assertArityEq(1, numArgs);
    const n = try vm.returnStack.pop();
    var isZero = false;
    if (n.getId() == .intNumber) {
      isZero = (try n.tryGetIntValue()) == 0;
    } else if (n.getId() == .floatNumber) {
      isZero = (try n.tryGetFloatValue()) == 0.0;
    } else {
        return error.IllegalArgument;
    }
    try vm.newBool(isZero);
}

pub fn @"boolean?"(vm: *VM) anyerror!void {
    const numArgs = (try vm.returnStack.pop()).getIntValue();
    try assertArityEq(1, numArgs);
    const n = try vm.returnStack.pop();
    try vm.newBool(n.getId() == .bool);
}

pub fn _not(vm: *VM) anyerror!void {
    const numArgs = (try vm.returnStack.pop()).getIntValue();
    try assertArityEq(1, numArgs);
    const n = try vm.returnStack.pop();
    try vm.newBool(((n.getId() == .bool and n.getBoolValue() == false)));
}

// list ops -----------------------------------------------------------------------------
pub fn _cons(vm: *VM) anyerror!void {
    const numArgs = (try vm.returnStack.pop()).getIntValue();
    try assertArityEq(2, numArgs);
    // const a = try vm.returnStack.pop();
    // const b = try vm.returnStack.pop();
    try vm.newPair();
}
pub fn _car(vm: *VM) anyerror!void {
    const numArgs = (try vm.returnStack.pop()).getIntValue();
    try assertArityEq(1, numArgs);
    const a = try vm.returnStack.pop();
    try vm.returnStack.push((try a.tryCast(.pair)).fst);
}
pub fn _cdr(vm: *VM) anyerror!void {
    const numArgs = (try vm.returnStack.pop()).getIntValue();
    try assertArityEq(1, numArgs);
    const a = try vm.returnStack.pop();
    try vm.returnStack.push((try a.tryCast(.pair)).snd);
}
pub fn @"null?"(vm: *VM) anyerror!void {
    const numArgs = (try vm.returnStack.pop()).getIntValue();
    try assertArityEq(1, numArgs);
    const n = try vm.returnStack.pop();
    try vm.newBool(n.getId() == .nil);
}
pub fn @"pair?"(vm: *VM) anyerror!void {
    const numArgs = (try vm.returnStack.pop()).getIntValue();
    try assertArityEq(1, numArgs);
    const n = try vm.returnStack.pop();
    try vm.newBool(n.getId() == .pair);
}
pub fn @"list?"(vm: *VM) anyerror!void {
    const numArgs = (try vm.returnStack.pop()).getIntValue();
    try assertArityEq(1, numArgs);
    const n = try vm.returnStack.pop();
    try vm.newBool(n.getId() == .nil or n.getId() == .pair);
}
pub fn @"set-car!"(vm: *VM) anyerror!void {
    const numArgs = (try vm.returnStack.pop()).getIntValue();
    try assertArityEq(2, numArgs);
    const a = try vm.returnStack.pop();
    const xs = try a.tryCast(.pair);
    const b = try vm.returnStack.pop();
    xs.fst = b;
    try vm.returnStack.push(_void);
}
pub fn @"set-cdr!"(vm: *VM) anyerror!void {
    const numArgs = (try vm.returnStack.pop()).getIntValue();
    try assertArityEq(2, numArgs);
    const a = try vm.returnStack.pop();
    const xs = try a.tryCast(.pair);
    const b = try vm.returnStack.pop();
    xs.snd = b;
    try vm.returnStack.push(_void);
}

pub fn @"number?"(vm: *VM) anyerror!void {
    const numArgs = (try vm.returnStack.pop()).getIntValue();
    try assertArityEq(1, numArgs);
    const n = try vm.returnStack.pop();
    try vm.newBool(n.getId() == .intNumber or n.getId() == .floatNumber);
}
pub fn @"symbol?"(vm: *VM) anyerror!void {
    const numArgs = (try vm.returnStack.pop()).getIntValue();
    try assertArityEq(1, numArgs);
    const n = try vm.returnStack.pop();
    try vm.newBool(n.getId() == .atom);
}

pub fn @"integer?"(vm: *VM) anyerror!void {
    const numArgs = (try vm.returnStack.pop()).getIntValue();
    try assertArityEq(1, numArgs);
    const n = try vm.returnStack.pop();
    try vm.newBool(n.getId() == .intNumber);
}

pub fn @"string?"(vm: *VM) anyerror!void {
    const numArgs = (try vm.returnStack.pop()).getIntValue();
    try assertArityEq(1, numArgs);
    const n = try vm.returnStack.pop();
    try vm.newBool(n.getId() == .string);
}

pub fn @"real?"(vm: *VM) anyerror!void {
    const numArgs = (try vm.returnStack.pop()).getIntValue();
    try assertArityEq(1, numArgs);
    const n = try vm.returnStack.pop();
    try vm.newBool(n.getId() == .floatNumber);
}

pub fn __add(vm: *VM) anyerror!void {
    const n = (try vm.returnStack.pop()).getIntValue();
    if (hasFloats(vm, n)) {
        var res:f32 = 0.0;
        for (0..@intCast(n)) |_|{
            res += try (try vm.returnStack.pop()).convertToFloat();
        }
        try vm.newFloatNumber(res);
    } else {
        var res:i48 = 0;
        for (0..@intCast(n)) |_|{
            res += (try (try vm.returnStack.pop()).tryGetIntValue());
        }
        try vm.newIntNumber(res);
    }
}
pub fn @"string-append"(vm: *VM) anyerror!void {
    const n = (try vm.returnStack.pop()).getIntValue();
    if (n == 0) {
        try vm.newString("");
    } else if (n > 512) {
        return error.ArgsTooLong;
    } else {
        for (0..@intCast(n)) |i| {
            if (!((try vm.returnStack.nth(i)).getId() == .string)) {
                return error.IllegalArgument;
            }
        }
        var buff:[512][]const u8 = undefined;
        for (0..@intCast(n)) |i| {
            const _s = try vm.returnStack.pop();
            vm.protect(_s);
            buff[i] = _s.cast(.string).s;
        }
        
        const res = try std.mem.concat(vm.allocator, u8, buff[0..@intCast(n)]);
        defer vm.allocator.free(res);
        try vm.newString(res);
    }
}
pub fn @"string->atom"(vm: *VM) anyerror!void { // TODO: radix..
    const n = (try vm.returnStack.pop()).getIntValue();
    try assertArityEq(1, n);
    const string = try vm.returnStack.pop();
    vm.protect(string);
    if (string.getId() == .string) {
        try vm.newAtom(string.cast(.string).s);
    } else {
        return error.IllegalArgument;
    }
}
pub fn @"number->string"(vm: *VM) anyerror!void { // TODO: radix..
    const n = (try vm.returnStack.pop()).getIntValue();
    try assertArityGreaterOrEq(1, n);
    const number = try vm.returnStack.pop();
    if (number.getId() == .intNumber) {
        const s = try std.fmt.allocPrint(vm.allocator, "{d}", .{number.getIntValue()});
        defer vm.allocator.free(s);
        try vm.newString(s);
    } else if (number.getId() == .floatNumber) {
        const s = try std.fmt.allocPrint(vm.allocator, "{d}", .{number.getFloatValue()});
        defer vm.allocator.free(s);
        try vm.newString(s);
    } else {
        return error.IllegalArgument;
    }
}
pub fn __mul(vm: *VM) anyerror!void {
    const n = (try vm.returnStack.pop()).getIntValue();
    if (hasFloats(vm, n)) {
        var res:f32 = 1.0;
        for (0..@intCast(n)) |_|{
            res *= try (try vm.returnStack.pop()).convertToFloat();
        }
        try vm.newFloatNumber(res);
    } else {
        var res:i48 = 1;
        for (0..@intCast(n)) |_|{
            res *= (try (try vm.returnStack.pop()).tryGetIntValue());
        }
        try vm.newIntNumber(res);
    }
}
pub fn __div(vm: *VM) anyerror!void {
    const n = (try vm.returnStack.pop()).getIntValue();
    if (n != 1 and n != 2) {
        return error.ArityMismatch;
    }
    if (hasFloats(vm, n)) {
        var res:f32 = try (try vm.returnStack.pop()).convertToFloat();
        if (n == 1) {
            try vm.newFloatNumber(1.0 / res);
            return;
        }
        res /= try (try vm.returnStack.pop()).convertToFloat();
        try vm.newFloatNumber(res);
    } else {
        var res:i48 = (try (try vm.returnStack.pop()).tryGetIntValue());
        if (n == 1) {
            if (res == 0) {
                return error.IllegalArgument;
            }
            try vm.newIntNumber(0);
            return; 
        }
        const b = (try (try vm.returnStack.pop()).tryGetIntValue());
        if (b == 0) {
            return error.IllegalArgument;
        }
        res = @divExact(res, b);
        try vm.newIntNumber(res);
    }
}
pub fn _display(vm: *VM) anyerror!void {
    const n = (try vm.returnStack.pop()).getIntValue();
    try assertArityEq(1, n);
    const a = try vm.returnStack.pop();
    a.print(); // todo: prettyprint..
    try vm.returnStack.push(_void);
}
pub fn _displaynl(vm: *VM) anyerror!void {
    const n = (try vm.returnStack.pop()).getIntValue();
    try assertArityEq(1, n);
    const a = try vm.returnStack.pop();
    a.print(); // todo: prettyprint..
    std.debug.print("\n", .{});
    try vm.returnStack.push(_void);
}
pub fn _newline(vm: *VM) anyerror!void {
    const n = (try vm.returnStack.pop()).getIntValue();
    try assertArityEq(0, n);
    std.debug.print("\n", .{});
    try vm.returnStack.push(_void);
}
pub fn _print(vm: *VM) anyerror!void {
    const n = (try vm.returnStack.pop()).getIntValue();
    try assertArityEq(1, n);
    const a = try vm.returnStack.pop();
    a.print(); // todo: prettyprint..
    try vm.returnStack.push(_void);
}
pub fn __time(vm: *VM) anyerror!void { // for simplicity nested time not allowed.
    const n = (try vm.returnStack.pop()).getIntValue();
    try assertArityEq(1, n);
    vm.stats.startTime = try std.time.Instant.now();
    vm.stats.numAllocs = 0;
    vm.stats.numAllocConses = 0;
    const a = try vm.returnStack.pop();
    try vm.pushStackFrame(vm.getBuiltin("__time1"), vm.env, 1, .{.isReturn = true});
    try vm.pushStackFrame(a, vm.env, 0, .{});
}
pub fn __time1(vm: *VM) anyerror!void {
    const n = (try vm.returnStack.pop()).getIntValue();
    try assertArityEq(1, n);
    const now = try std.time.Instant.now();
    const elapsed = now.since(vm.stats.startTime) / 1000_000;
    std.debug.print("* Elapsed: {d}ms\n* Total allocs: {d}\n* Cons Allocs: {d}\n", .{elapsed, vm.stats.numAllocs, vm.stats.numAllocConses});
    // const a = try vm.returnStack.pop();
    // try vm.pushStackFrame(a, vm.env, 0, .{});
}
pub fn __eval(vm: *VM) anyerror!void {
    const n = (try vm.returnStack.pop()).getIntValue();
    try assertArityEq(1, n);
    const a = try vm.returnStack.pop();
    try vm.pushStackFrame(a, vm.env, 0, .{});
}

pub fn _transform(vm: *VM) anyerror!void {
    _ = (try vm.returnStack.pop()).getIntValue();
    vm.printReturnStack();
    const syntax = getEnv(vm.env, "syntax").?;
    const literals = getEnv(vm.env, "literals").?;
    const patterns =  getEnv(vm.env, "patterns").?;
    syntax.debugprint("syntax");
    literals.debugprint("literals");
    patterns.debugprint("patterns");
    // vm.printLastEnv();
    // vm.env = vm.env.cast(.pair).snd;
    // vm.printLastEnv();
    return error.NotImplemented;
}

pub fn @"syntax-rules"(vm: *VM) anyerror!void {
    const n = (try vm.returnStack.pop()).getIntValue();
    try assertArityGreaterOrEq(2, n);

    const literals = try vm.returnStack.pop();
    vm.protect(literals);
    // now n-1 patterns
    try vm.newList();
    for (0.. @intCast(n-1)) |_| {
        try vm.appendToListRev();
    }
    try vm.reverseList();
    const patterns = try vm.returnStack.pop();
    vm.protect(patterns);

    try vm.newList();
    try vm.newAtom("literals");
    try vm.appendToList();
    try vm.newAtom("patterns");
    try vm.appendToList();

    try vm.newList();
    try vm.returnStack.push(literals);
    try vm.appendToList();
    try vm.returnStack.push(patterns);
    try vm.appendToList();
    try vm.newEnv();

    
    // now we must return a macro procedure that will accept a syntax and returns a syntax

    // const params = try vm.returnStack.pop();
    // vm.protect(params);
    // const args = params.head();
    // const body = params.tail();
    try vm.returnStack.push(vm.env);
    // body
    try vm.newList();
    try vm.newAtom("_transform");
    try vm.appendToList();
    // try vm.newAtom("literals");
    // try vm.appendToList();
    // try vm.newAtom("patterns");
    // try vm.appendToList();
    // try vm.newAtom("syntax");
    // try vm.appendToList();
    // try vm.reverseList();
    // args
    // try vm.newList();
    try vm.newAtom("syntax");
    // try vm.appendToList();
    try vm.newProc(true);
    // const proc = try vm.returnStack.head();
    // proc.cast(.procedure).env = vm.env;
}

pub fn @"define-syntax"(vm: *VM) anyerror!void {
    const n = (try vm.returnStack.pop()).getIntValue();
    try assertArityEq(2, n);
    const _kw = try vm.returnStack.pop();
    _ = try _kw.tryCast(.atom);
    const transformer_spec = try vm.returnStack.pop();
    try vm.returnStack.push(_kw);
    try vm.pushStackFrame(vm.getBuiltin("define-syntax1"), vm.env, 2, .{.isReturn = true});
    try vm.pushStackFrame(transformer_spec, vm.env, 0, .{});
}
pub fn @"define-syntax1"(vm: *VM) anyerror!void {
    _ = (try vm.returnStack.pop()).getIntValue();
    try vm.appendToLastEnv();
    try vm.returnStack.push(_void);
}

pub fn @"eq?"(vm: *VM) anyerror!void {
    const n = (try vm.returnStack.pop()).getIntValue();
    try assertArityEq(2, n);
    const a = try vm.returnStack.pop();
    const b = try vm.returnStack.pop();
    try vm.newBool(a.equal(&b));
}

pub fn @"eqv?"(vm: *VM) anyerror!void {
    const n = (try vm.returnStack.pop()).getIntValue();
    try assertArityEq(2, n);
    const a = try vm.returnStack.pop();
    const b = try vm.returnStack.pop();
    if (a.getId() == .intNumber and b.getId() == .intNumber) {
       try vm.newBool(a.getIntValue() == b.getIntValue());
       return;
    } else if (a.getId() == .floatNumber and b.getId() == .floatNumber) {
       try vm.newBool(a.getFloatValue() == b.getFloatValue());
       return;
    }
    try vm.newBool(a.equal(&b));
}
pub fn equal(a: *const NodePtr, b: *const NodePtr) bool {
    if (a.getId() != b.getId()) {
       return false;
    }
    if (a.getId() == .intNumber) {
       return (a.getIntValue() == b.getIntValue());
    } else if (a.getId() == .floatNumber) {
       return (a.getFloatValue() == b.getFloatValue());
    } else if ( a.getId() == .string ) {
        return (std.mem.eql(u8, a.cast(.string).s, b.cast(.string).s));
    } else if ( a.getId() == .atom ) {
        return (std.mem.eql(u8, a.cast(.atom).name, b.cast(.atom).name));
    } else if (a.getId() == .pair) {
        return (listEqual(a.cast(.pair),b.cast(.pair)));
    }
    return a == b;
}
pub fn listEqual(a: *Node.Pair, b: *Node.Pair) bool {
    if (!equal(&a.fst, &b.fst)) {
        return false;
    }
    if (a.snd.equal(&b.snd)) {
        return true;
    }
    if (a.snd.getId() != .pair or b.snd.getId() != .pair) {
        return equal(&a.snd, &b.snd);
    }
    return listEqual(a.snd.cast(.pair), b.snd.cast(.pair));
}
pub fn @"equal?"(vm: *VM) anyerror!void {
    const n = (try vm.returnStack.pop()).getIntValue();
    try assertArityEq(2, n);
    const a = try vm.returnStack.pop();
    const b = try vm.returnStack.pop();
    if (a.getId() != b.getId()) {
       try vm.newBool(false);
       return;
    }
    if (a.equal(&b)) {
       try vm.newBool(true);
       return;
    }
    if (a.getId() == .intNumber or a.getId() == .floatNumber or a.getId() == .string or a.getId() == .atom or a.getId() == .pair) {
       try vm.newBool(a.equal(&b));
       return;
    }
    try vm.newBool(false);
}



pub fn __returnLast(vm: *VM) anyerror!void {
    var n = (try vm.returnStack.pop()).getIntValue();
    if (n == 0) {
        try vm.returnStack.push(_void);
    } else {
        const res = try vm.returnStack.pop();
        while ( n > 1 ) {
            _ = try vm.returnStack.pop();
            n -= 1;
        }
        try vm.returnStack.push(res);
    }
}
// If no exprs are provided, then result is #t.
//
// If a single expr is provided, then it is in tail position, so the results of the and expression
// are the results of the expr.
//
// Otherwise, the first expr is evaluated. If it produces #f, the result of the and expression is #f.
// Otherwise, the result is the same as an and expression with the remaining exprs in tail position with
// respect to the original and form.
pub fn __and(vm: *VM) anyerror!void {
    const _n = try vm.returnStack.pop();
    const n = _n.getIntValue();
    if (n == 0) {
        try vm.newBool(true);
    } else if (n == 1) {
        const expr = try vm.returnStack.pop();
        try vm.pushStackFrame(expr, vm.env, 0, .{});
    } else {
        const expr = try vm.returnStack.pop();
        try vm.pushStackFrame(vm.getBuiltin("__and1"), vm.env, n-1, .{.isReturn = true});
        try vm.pushStackFrame(expr, vm.env, 0, .{});
    }
}
pub fn __and1(vm: *VM) anyerror!void {
    const _n = try vm.returnStack.pop();
    const n = _n.getIntValue();
    const res = try vm.returnStack.pop();
    if (res.getId() == .bool and res.equal(&@"#f")) {
        for (0..@intCast(n)) |_| try vm.returnStack.drop1();
        try vm.returnStack.push(res);
    } else {
        try vm.pushStackFrame(vm.getBuiltin("and"), vm.env, n, .{ .isReturn = true });
    }
}

pub fn __or(vm: *VM) anyerror!void {
    const _n = try vm.returnStack.pop();
    const n = _n.getIntValue();
    if (n == 0) {
        try vm.newBool(false);
    } else if (n == 1) {
        const expr = try vm.returnStack.pop();
        try vm.pushStackFrame(expr, vm.env, 0, .{});
    } else {
        const expr = try vm.returnStack.pop();
        try vm.pushStackFrame(vm.getBuiltin("__or1"), vm.env, n-1, .{.isReturn = true});
        try vm.pushStackFrame(expr, vm.env, 0, .{});
    }
}
pub fn __or1(vm: *VM) anyerror!void {
    const _n = try vm.returnStack.pop();
    const n = _n.getIntValue();
    const res = try vm.returnStack.pop();
    if (res.getId() != .bool or (res.getId() == .bool and !(res.equal(&@"#f")))) {
        for (0..@intCast(n)) |_| try vm.returnStack.drop1();
        try vm.returnStack.push(res);
    } else {
        try vm.pushStackFrame(vm.getBuiltin("or"), vm.env, n, .{ .isReturn = true });
    }
}

pub fn __cond(vm: *VM) anyerror!void {
    // vm.printReturnStack();
    const _n = try vm.returnStack.pop();
    const n = _n.getIntValue();
    if (n == 0) {
        try vm.returnStack.push(_void);
    } else {
        const expr = try (try vm.returnStack.pop()).tryCast(.pair);
        const cond =  expr.fst;
        if (expr.snd.getId() == .nil) {
           try vm.returnStack.push(cond);
        } else {
           const body =  expr.snd.head();
           try vm.returnStack.push(body);
        }
        try vm.pushStackFrame(vm.getBuiltin("__cond1"), vm.env, n-1, .{.isReturn = true});
        try vm.pushStackFrame(cond, vm.env, 0, .{});
    }
}
pub fn __cond1(vm: *VM) anyerror!void {
    const _n = try vm.returnStack.pop();
    const n = _n.getIntValue();
    const res = try vm.returnStack.pop();
    if (res.getId() != .bool or (res.getId() == .bool and res.equal(&@"#t"))) {
        const body = try vm.returnStack.pop();
        for (0..@intCast(n)) |_| try vm.returnStack.drop1();
        try vm.pushStackFrame(body, vm.env, 0, .{});
    } else {
        _ = try vm.returnStack.pop();
        try vm.pushStackFrame(vm.getBuiltin("cond"), vm.env, n, .{ .isReturn = true });
    }
}
pub fn __case(vm: *VM) anyerror!void {
    const _n = try vm.returnStack.pop();
    const n = _n.getIntValue();
    try assertArityGreaterOrEq(1, n);
    if (n == 1) {
        try vm.returnStack.push(_void);
    } else {
        const expr = try vm.returnStack.pop();
        try vm.pushStackFrame(vm.getBuiltin("__case1"), vm.env, n-1, .{.isReturn = true});
        try vm.pushStackFrame(expr, vm.env, 0, .{});
    }
}
pub fn contains(xs: *Node.Pair, x: *const NodePtr) anyerror!bool { // FIXME: replace with iteration
    if (equal(&xs.fst, x)) {
        return true;
    }
    if (xs.snd.getId() == .nil) {
        return false;
    }
    return contains(try xs.snd.tryCast(.pair), x);
}
pub fn __case1(vm: *VM) anyerror!void {
    const _n = try vm.returnStack.pop();
    const n = _n.getIntValue();
    if (n == 0) {
        _ = try vm.returnStack.pop();
        try vm.returnStack.push(_void);
        return;
    }
    const value = try vm.returnStack.pop();
    vm.protect(value);
    const _clause = try vm.returnStack.pop();
    vm.protect(_clause);
    const clause = try _clause.tryCast(.pair);
    if ((clause.fst.getId() == .atom and std.mem.eql(u8, "else", clause.fst.cast(.atom).name))) {
        for (0..@intCast(n-1)) |_| try vm.returnStack.drop1();
        try vm.pushStackFrame(clause.snd.head(), vm.env, 0, .{});
        return;
    }
    const xs = (try clause.fst.tryCast(.pair));
    if (try contains(xs, &value)) {
        for (0..@intCast(n-1)) |_| try vm.returnStack.drop1();
        try vm.pushStackFrame(clause.snd.head(), vm.env, 0, .{});
        return;
    }
    try vm.returnStack.push(value);
    try vm.pushStackFrame(vm.getBuiltin("__case1"), vm.env, n-1, .{ .isReturn = true });
}

// (let ([id val-expr] ...) body ...+)
// (let proc-id ([id init-expr] ...) body ...+)
pub fn _let(vm: *VM) anyerror!void {
    const _n = try vm.returnStack.pop();
    const n = _n.getIntValue();
    try assertArityGreaterOrEq(2, n);
    const a = try vm.returnStack.pop();
    vm.protect(a);
    if (a.getId() == .atom) {
        // named let...
        try assertArityGreaterOrEq(3, n);
        const params = try vm.returnStack.pop();
        vm.protect(params);

        try vm.returnStack.push(a);

        var x = params;
        while (x.getId() != .nil) {
            try vm.returnStack.push(try (try x.tryHead()).tryHead()); // TODO: must check that id is unique
            x = x.tail();
        }
        try vm.pushStackFrame(vm.getBuiltin("_namedlet1"), vm.env, params.len(), .{.isReturn = true});
        x = params;
        while (x.getId() != .nil) {
            vm.protect(x.head().tail().head());
            x = x.tail();
        }
        x = params;
        while (x.getId() != .nil) {
            const b = try vm.protectStack.pop();
            try vm.pushStackFrame(b, vm.env, 0, .{});
            x = x.tail();
        }
        
    } else if (a.getId() == .pair) {
        var x = a;
        while (x.getId() != .nil) {
            try vm.returnStack.push(try (try x.tryHead()).tryHead()); // TODO: must check that id is unique
            x = x.tail();
        }
        try vm.pushStackFrame(vm.getBuiltin("_let1"), vm.env, a.len(), .{.isReturn = true});
        x = a;
        while (x.getId() != .nil) {
            vm.protect(x.head().tail().head());
            x = x.tail();
        }
        x = a;
        while (x.getId() != .nil) {
            const b = try vm.protectStack.pop();
            try vm.pushStackFrame(b, vm.env, 0, .{});
            x = x.tail();
        }
        // vm.printStack();
        // vm.printReturnStack();

    } else if (a.getId() == .nil) {
        try vm.pushStackFrame(vm.getBuiltin("_let1"), vm.env, 0, .{.isReturn = true});
    } else {
        return error.IllegalArgument;
    }
}
pub fn _let1(vm: *VM) anyerror!void {
    const _n = try vm.returnStack.pop();
    const n = _n.getIntValue();

    try vm.newList();
    for (0..@intCast(n)) |_| {
        try vm.appendToListRev();
    }
    const data = try vm.returnStack.pop();
    vm.protect(data);
    try vm.newList();
    for (0..@intCast(n)) |_| {
        try vm.appendToListRev();
    }
    try vm.returnStack.push(data);
    try vm.newEnv();
    const body = try vm.returnStack.pop();
    try vm.pushStackFrame(body, vm.env, 0, .{});
}
pub fn _namedlet1(vm: *VM) anyerror!void {
    // vm.printLastEnv();
    const _n = try vm.returnStack.pop();
    const n = _n.getIntValue();

    try vm.newList();
    for (0..@intCast(n)) |_| {
        try vm.appendToListRev();
    }
    
    const data = try vm.returnStack.pop();
    vm.protect(data);
    try vm.newList();
    for (0..@intCast(n)) |_| {
        try vm.appendToListRev();
    }
    const args = try vm.returnStack.head();
    try vm.returnStack.push(data);
    try vm.newEnv();
    const name = try vm.returnStack.pop();
    const body = try vm.returnStack.pop();

        try vm.returnStack.push(name);

        try vm.returnStack.push(vm.env);
        try vm.newList();
        try vm.returnStack.push(body);
        try vm.appendToList();
        try vm.newAtom("begin");
        try vm.appendToList();
        try vm.returnStack.push(args);
        try vm.newProc(false);
        const proc = try vm.returnStack.head();
        // proc.debugprint("proc?");
        // vm.printReturnStack();
        try vm.appendToLastEnv();
        // vm.printLastEnv();
        // vm.printReturnStack();
        proc.cast(.procedure).env = vm.env;
        doLexicalScoping(vm, proc.cast(.procedure));
        // try vm.returnStack.push(proc);
        // try vm.pushStackFrame(vm.getBuiltin("__ap"), vm.env, 0, .{.isReturn = true});

        try vm.pushStackFrame(proc.cast(.procedure).body, vm.env, 0, .{});
}

pub fn __error(vm: *VM) anyerror!void {
    const n = (try vm.returnStack.pop()).getIntValue();
    try assertArityGreaterOrEq(1, n);
    for (0..@intCast(n)) |_| {
        const msg = try vm.returnStack.pop();
        msg.debugprint("");
    }
    return error.UserError;
}
pub fn __printLastEnv(vm: *VM) anyerror!void {
    _ = try vm.returnStack.pop();
        // const top = vm.env.cast(.pair).snd.cast(.pair).snd.cast(.pair).fst;
        // top.debugprint("prevenv:>");
    vm.printLastEnv();
    try vm.returnStack.push(_void);
}
pub fn __exec(vm: *VM) anyerror!void {
    _ = try vm.returnStack.pop();
    const expr = try vm.returnStack.pop();
    expr.debugprint("expanded>>> ");
    try vm.pushStackFrame(expr, vm.env, 0, .{});
}
pub fn __ap0(vm: *VM) anyerror!void {
    const _n = try vm.returnStack.pop();
    const n = _n.getIntValue();
    const f = try vm.returnStack.pop();
    vm.protect(f);
    if (f.getId() == .procedure or f.getId() == .currentCont or f.getId() == .primitive) {
        if (f.isMacro()) {
            try vm.pushStackFrame(vm.builtins.__ap, vm.env, n, .{.isReturn = true});
            var args = (try vm.returnStack.pop());
            try vm.returnStack.push(f);
            while (args.getId() != .nil) { // TODO: maybe just push args all together..
                try vm.returnStack.push(args.head());
                args = args.tail();
            }
            // vm.printReturnStack();
        } else {
            try vm.pushStackFrame(vm.builtins.__ap, vm.env, n, .{.isReturn = true});
            try vm._evalList();
            try vm.returnStack.push(f);
        }
    } else {
        return error.NotCallable;
    }
}
pub fn __retrieve(vm: *VM) anyerror!void {
    const n = (try vm.returnStack.pop()).getIntValue();
    try assertArityEq(1, n);
    const num = (try vm.returnStack.pop()).getIntValue();
    const ptr = ptrFromIntNumber(num);

    try vm.returnStack.push(ptr.*);
}
pub fn __retrieveArg(vm: *VM) anyerror!void {
    const n = (try vm.returnStack.pop()).getIntValue();
    try assertArityEq(1, n);
    const num = (try vm.returnStack.pop()).getIntValue();

    if (getEnvByPos(vm.env, 0, num)) |y| {
        try vm.returnStack.push(y);
    } else {
        std.debug.print("aaah wrong atom pos: {d}{d}\n", .{0, num});
        return error.UnknownName;
    }
}
pub fn __ap(vm: *VM) anyerror!void {
    // std.debug.print(">> in __ap\n", .{});
    // vm.printStack();
    const _n = try vm.returnStack.pop();
    const n = _n.getIntValue();
    var arr = try std.ArrayList(NodePtr).initCapacity(vm.allocator, @intCast(n));
    defer arr.deinit(vm.allocator);
    for (0..@intCast(n)) |_| {
        const node = try vm.returnStack.pop();
        vm.protect(node);
        arr.appendAssumeCapacity(node);
    }
    const f = try vm.returnStack.pop();
    if (f.getId() == .primitive) {
        for (0..@intCast(n)) |i| {
            try vm.returnStack.push(arr.items[i]);
        }
        try vm.returnStack.push(_n);
        try f.cast(.primitive).body(vm);
    } else if (f.getId() == .procedure) {
        // try self.returnStack.push(f);
        // std.debug.print("procedure>>\n", .{});
        // Node.debugprint(f);
        const p = f.cast(.procedure);
        // Node.debugprint(try self.head());
        // try vm._evalList(); // eval args first
        // Node.debugprint(p.env, "fact env:");
        const varargs = p.args.isImproperList();
        const m = p.args.len();

        try vm.newList();

        
        if (varargs) {
            // std.debug.print("{d}, {d}", .{n, m});
            try vm.newList();
            for (@intCast(0)..@intCast(n-m+1)) |i| {
                try vm.returnStack.push(arr.items[i]);
                try vm.appendToList();
            }
            try vm.appendToList();
            for (@intCast(n-m+1)..@intCast(n)) |i| {
                try vm.returnStack.push(arr.items[i]);
                try vm.appendToList();
            }
        } else {
            for (0..@intCast(n)) |i| {
                try vm.returnStack.push(arr.items[i]);
                try vm.appendToList();
            }
        }
        const args = try vm.returnStack.pop();
        vm.protect(args);
        // try self.returnStack.push(self.env);
        // try self.push(self.env);
        if (!f.isMacro()) {
          vm.env = p.env;
        }
        // p.args.debugprint("names, we pushing to env"); !!
        try vm.returnStack.push(p.args); // first names;
        if (varargs) {
            try vm.mkProperList();
        } 

        try vm.returnStack.push(args); // then data?
        try vm.newEnv();
        if (f.isMacro()) {
            try vm.pushStackFrame(vm.builtins.__exec, vm.env, 0, .{.isReturn = true});
            try vm.pushStackFrame(p.body, vm.env, 0, .{});
        } else {
            // if (p.optimized) |opt| {
            //     try vm.pushStackFrame(opt, vm.env, 0, .{});
            // } else {
                try vm.pushStackFrame(p.body, vm.env, 0, .{});
            // }
        }
    } else if (f.getId() == .currentCont) {
        try vm.restore(f.cast(.currentCont));
        for (0..@intCast(n)) |i| {
            try vm.returnStack.push(arr.items[i]);
        }
        // vm.printReturnStack();
        // vm.printStack();
    } else {
        std.debug.print("can't apply: {any}\n", .{f.getId()});
        return error.NotCallable;
    }
}
pub fn __quasiquote(vm: *VM) anyerror!void {
    const n = (try vm.returnStack.pop()).getIntValue(); // num args
    try assertArityEq(1, n);

    vm.printReturnStack();
    return error.NotImplemented;
}
pub fn __if1(vm: *VM) anyerror!void {
    _ = try vm.returnStack.pop(); // num args
    const _b = try vm.returnStack.pop();
    const b = (_b.getId() == .bool and _b.getBoolValue()) or (_b.getId() != .bool);
    if (b) {
        _ = try vm.returnStack.pop();
        const res = try vm.returnStack.pop();
        try vm.pushStackFrame(res, vm.env, 0, .{});
    } else {
        const res = try vm.returnStack.pop();
        _ = try vm.returnStack.pop();
        try vm.pushStackFrame(res, vm.env, 0, .{});
    }
}

pub fn getEnvByPos(env: NodePtr, _level: i48, _pos: i48) ?NodePtr {
    var level = _level;
    var current = env;
    while (level >= 0 and current.getId() != .nil) {
        var pos   = _pos;
        var p = current.cast(.pair);
        if (level == 0) { // FIXME: make it look a little better
        const frame = p.fst.cast(.pair);
        var data = frame.snd.cast(.pair).fst;
        while (pos >= 0 and data.getId() != .nil) {
            if (pos == 0) {
                return data.cast(.pair).fst;
            }
            data = data.cast(.pair).snd;
            pos -= 1;
        }
        }
        level -= 1;
        current = p.snd;
    }
    return null;
}

pub fn getEnv(env: NodePtr, name: []const u8) ?NodePtr {
    var current = env;
    while (current.getId() != .nil) {
        var p = current.cast(.pair);
        const frame = p.fst.cast(.pair);
        var names = frame.fst;
        var data = frame.snd.cast(.pair).fst;
        while (names.getId() != .nil) {
            const n = names.cast(.pair).fst.cast(.atom);
            if (std.mem.eql(u8, n.name, name)) {
                return data.cast(.pair).fst;
            }
            names = names.cast(.pair).snd;
            data = data.cast(.pair).snd;
        }
        current = p.snd;
    }
    return null;
}
pub fn getEnvRef(env: NodePtr, name: []const u8) ?*NodePtr {
    var current = env;
    while (current.getId() != .nil) {
        var p = current.cast(.pair);
        const frame = p.fst.cast(.pair);
        var names = frame.fst;
        var data = frame.snd.cast(.pair).fst;
        while (names.getId() != .nil) {
            const n = names.cast(.pair).fst.cast(.atom);
            if (std.mem.eql(u8, n.name, name)) {
                return &data.cast(.pair).fst;
            }
            names = names.cast(.pair).snd;
            data = data.cast(.pair).snd;
        }
        current = p.snd;
    }
    return null;
}
pub const MaxStack: usize = 1024;
pub const MaxReturnStack: usize = 1024;
pub const MaxProtectStack: usize = 1024;
pub const InitialGCThreshold: usize = 8;

pub const StackFrame = struct {
    expr: NodePtr,
    env: NodePtr,
    flags: Flags,
    numargs: i48,

    const Flags = packed struct(u64) { isReturn: bool = false, _: u63 = 0 };
};

pub const VM = struct {
    allocator: std.mem.Allocator,
    env: NodePtr = _nil,
    topLevelEnv: NodePtr = _nil,
    lastNode: ?NodePtr = null, // we need id
    numObjects: usize = 0,
    maxObjects: usize = InitialGCThreshold,
    callStack: Stack(StackFrame) = undefined,
    returnStack: Stack(NodePtr) = undefined,
    protectStack: Stack(NodePtr) = undefined,
    disableGC: bool = false,
    verboseGC: bool = true,
    builtins: Builtins = .{},
    stats: Stats = .{},
    
    pub const Builtins = struct {
        __retrieve: NodePtr = _void,
        __retrieveArg: NodePtr = _void,
        __ap: NodePtr = _void,
        __ap0: NodePtr = _void,
        __exec: NodePtr = _void,
    };

    pub const Stats = struct {
        numAllocs: u64 = 0,
        numAllocConses: u64 = 0,
        startTime: std.time.Instant = undefined,
    };

    pub fn init(allocator: std.mem.Allocator, verboseGC: bool) !*VM {
        const vm = try allocator.create(VM);
        vm.* = .{
            .allocator = allocator,
            .returnStack = try Stack(NodePtr).init(allocator, MaxReturnStack),
            .callStack = try Stack(StackFrame).init(allocator, MaxStack),
            .protectStack = try Stack(NodePtr).init(allocator, MaxProtectStack),
            .verboseGC = verboseGC
        };
        try vm.createInitialEnv();
        vm.topLevelEnv = vm.env;
        vm.stats.startTime = try std.time.Instant.now();
        return vm;
    }
    pub fn destroy(self: *VM) void {
        self.protectStack.clear();
        self.returnStack.clear();
        self.callStack.clear();
        self.disableGC = false;
        self.env = _nil;
        self.gc();
        self.returnStack.deinit(self.allocator);
        self.callStack.deinit(self.allocator);
        self.protectStack.deinit(self.allocator);
        self.allocator.destroy(self);
    }
    pub fn pushStackFrame(self: *VM, expr: NodePtr, env: NodePtr, numargs:i48, flags: StackFrame.Flags) !void {
        try self.callStack.push(.{
            .expr = expr,
            .env  = env,
            .numargs = numargs,
            .flags = flags
        });
    }

    pub fn appendToList(self: *VM) !void {
        try self.newPair();
    }
    pub fn appendToListRev(self: *VM) !void {
        const a = try self.returnStack.pop();
        const b = try self.returnStack.pop();
        try self.returnStack.push(a);
        try self.returnStack.push(b);
        try self.newPair();
    }
    pub fn newList(self: *VM) !void {
        try self.returnStack.push(_nil);
    }

    pub fn newProc(self: *VM, isMacro: bool) !void {
        if (self.numObjects >= self.maxObjects) {
            self.gc();
        }
        self.stats.numAllocs +%= 1;
        const l = try self.allocator.create(Node.Procedure);
        l.* = .{
            .args = try self.returnStack.pop(),
            .body = try self.returnStack.pop(),
            .env = try self.returnStack.pop(),
            .isMacro = isMacro
        };
        l.base.next = self.lastNode;
        const ptr = NodePtr.init(&l.base, .{ .id = .procedure });
        self.lastNode = ptr;
        self.numObjects += 1;

        try self.returnStack.push(ptr);
    }
    pub fn newString(self: *VM, xs: []const u8) !void {
        if (self.numObjects >= self.maxObjects) {
            self.gc();
        }
        self.stats.numAllocs +%= 1;
        const l = try self.allocator.create(Node.String);
        l.* = .{
            .s = try self.allocator.dupe(u8, xs),
        };
        l.base.next = self.lastNode;
        const ptr = NodePtr.init(&l.base, .{ .id = .string });
        self.lastNode = ptr;
        self.numObjects += 1;
        try self.returnStack.push(ptr);
    }
    pub fn newAtom(self: *VM, xs: []const u8) !void {
        if (self.numObjects >= self.maxObjects) {
            self.gc();
        }
        self.stats.numAllocs +%= 1;
        const l = try self.allocator.create(Node.Atom);
        l.* = .{
            .name = try self.allocator.dupe(u8, xs),
        };
        l.base.next = self.lastNode;
        const ptr = NodePtr.init(&l.base, .{ .id = .atom });
        self.lastNode = ptr;
        self.numObjects += 1;
        try self.returnStack.push(ptr);
    }
    pub fn newPair(self: *VM) !void {
        if (self.numObjects >= self.maxObjects) {
            self.gc();
        }
        self.stats.numAllocs +%= 1;
        self.stats.numAllocConses +%= 1;
        const p = try self.allocator.create(Node.Pair);
        const fst = try self.returnStack.pop();
        const snd = try self.returnStack.pop();

        p.* = .{
            .fst = fst,
            .snd = snd,
        };
        p.base.next = self.lastNode;
        const ptr = NodePtr.init(&p.base, .{ .id = .pair });
        self.lastNode = ptr;
        self.numObjects += 1;
        try self.returnStack.push(ptr);
    }
    pub fn newIntNumber(self: *VM, n: i48) !void {
        try self.returnStack.push(NodePtr.initU64(@as(u48,@bitCast(n)), .{ .id = .intNumber }));
    }
    pub fn newFloatNumber(self: *VM, n: f32) !void {
        try self.returnStack.push(NodePtr.initU64(@as(u32,@bitCast(n)), .{ .id = .floatNumber }));
    }
    pub fn newBool(self: *VM, b: bool) !void {
        if (b) {
            try self.returnStack.push(@"#t");
        } else {
            try self.returnStack.push(@"#f");
        }
    }
    pub fn newBuiltin(self: *VM, f: *const fn (*VM) anyerror!void, name: []const u8, isMacro:bool) !void {
        if (self.numObjects >= self.maxObjects) {
            self.gc();
        }
        self.stats.numAllocs +%= 1;
        const func = try self.allocator.create(Node.Primitive);
        func.* = .{ .body = f, .name = name, .isMacro = isMacro };
        func.base.next = self.lastNode;
        const ptr = NodePtr.init(&func.base, .{ .id = .primitive });
        self.lastNode = ptr;
        self.numObjects += 1;
        try self.returnStack.push(ptr);
    }
    pub fn newEnv(self: *VM) !void {
        try self.newList();
        try self.appendToListRev(); // push data
        try self.appendToListRev(); // push names;

        try self.returnStack.push(self.env);
        try self.appendToListRev();
        self.env = try self.returnStack.pop();
    }
    pub fn appendToLastEnv(self: *VM) !void {
        const lastEnv = self.env.head(); // this is two lists ((names...)(data...))
        try self.returnStack.push(lastEnv.tail().head());
        try self.appendToListRev();
        lastEnv.tail().cast(.pair).fst = try self.returnStack.pop();

        try self.returnStack.push(lastEnv.head());
        try self.appendToListRev();
        lastEnv.cast(.pair).fst = try self.returnStack.pop();
    }
    pub fn protect(self: *VM, n: NodePtr) void {
        self.protectStack.push(n) catch {
            @panic("protected stack overflow");
        };
    }
    pub fn clearProtected(self: *VM) void {
        self.protectStack.clear();
    }
    pub fn mkProperList(self: *VM) !void {

        var improper = try self.returnStack.pop();
        self.protect(improper);
        defer self.clearProtected();
        try self.newList();
        while (improper.getId() == .pair) {
            try self.returnStack.push(improper.head());
            try self.appendToList();
            improper = improper.tail();
        }
        try self.returnStack.push(improper);
        try self.appendToList();
        try self.reverseList();
    }

    pub fn newCurrentCont(self: *VM) anyerror!void {
        if (self.numObjects >= self.maxObjects) {
            self.gc();
        }
        self.stats.numAllocs +%= 1;
        const cc = try self.allocator.create(Node.CurrentCont);
        const callSt = try self.allocator.alloc(StackFrame, self.callStack.size);
        for (0..self.callStack.size) |i| callSt[i] = self.callStack.items[i];
        const retSt = try self.allocator.alloc(NodePtr, self.returnStack.size);
        for (0..self.returnStack.size) |i| retSt[i] = self.returnStack.items[i];
        cc.* = .{
            .callStack = callSt,
            .returnStack = retSt,
        };
        cc.base.next = self.lastNode;
        const ptr = NodePtr.init(&cc.base, .{ .id = .currentCont });
        self.lastNode = ptr;
        self.numObjects += 1;
        try self.returnStack.push(ptr);
    }

    pub fn createInitialEnv(self: *VM) !void {
        const xs = [_]struct {[]const u8, *const fn (*VM) anyerror!void}{
          .{"+", __add},
          .{"-", __sub},
          .{"/", __div},
          .{"*", __mul},
          .{"number->string", @"number->string"},
          .{"string->atom", @"string->atom"},
          .{"string-append", @"string-append"},
          .{"__returnLast", __returnLast},
          .{"__retrieve", __retrieve},
          .{"__retrieveArg", __retrieveArg},
          .{"__ap", __ap},
          .{"__ap0", __ap0},
          .{"__if1", __if1},
          .{"zero?", @"zero?"},
          .{"positive?", @"positive?"},
          .{"__set", __set},
          .{"apply", apply},
          .{"boolean?", @"boolean?"},
          .{"number?", @"number?"},
          .{"symbol?", @"symbol?"},
          .{"integer?", @"integer?"},
          .{"string?", @"integer?"},
          .{"real?", @"real?"},
          .{"=", @"="},
          .{"__and1", __and1},
          .{"__or1", __or1},
          .{"__cond1", __cond1},
          .{"_define1", _define1},
          .{"define-syntax1", @"define-syntax1"},
          .{"eq?", @"eq?"},
          .{"eqv?", @"eqv?"},
          .{"equal?", @"equal?"},
          .{"not", _not},
          .{"cons", _cons},
          .{"car", _car},
          .{"cdr", _cdr},
          .{"null?", @"null?"},
          .{"pair?", @"pair?"},
          .{"list?", @"list?"},
          .{"set-car!", @"set-car!"},
          .{"set-cdr!", @"set-cdr!"},
          .{"_let1", _let1},
          .{"_namedlet1", _namedlet1},
          .{"display", _display},
          .{"displaynl", _displaynl},
          .{"newline", _newline},
          .{"print", _print},
          .{"eval", __eval},
          .{"__time1", __time1},
          .{"__exec", __exec},
          .{"printLastEnv", __printLastEnv},
          .{"error", __error},
        };
        const macros = [_]struct {[]const u8, *const fn (*VM) anyerror!void}{
          .{"and", __and},
          .{"or", __or},
          .{"cond", __cond},
          .{"time", __time},
          .{"case", __case},
          .{"let", _let},
          .{"__case1", __case1},
          .{"define-syntax", @"define-syntax"},
          .{"syntax-rules", @"syntax-rules"},
          .{"_transform", _transform},
          .{"define-macro", @"define-macro"},
          // .{"quasiquote", __quasiquote},
        };
        try self.newList();
        try self.newAtom("else"); // TODO: move to cond actually...
        try self.appendToList();
        for (xs) |x| {
            try self.newAtom(x.@"0");
            try self.appendToList();
        }
        for (macros) |x| {
            try self.newAtom(x.@"0");
            try self.appendToList();
        }

        try self.newList();
        try self.newBool(true);
        try self.appendToList();
        for (xs) |x| {
            try self.newBuiltin(x.@"1", x.@"0", false);
            try self.appendToList();
        }
        for (macros) |x| {
            try self.newBuiltin(x.@"1", x.@"0", true);
            try self.appendToList();
        }
        try self.newEnv();
        self.builtins.__ap = self.getBuiltin("__ap");
        self.builtins.__ap0 = self.getBuiltin("__ap0");
        self.builtins.__retrieve = self.getBuiltin("__retrieve");
        self.builtins.__retrieveArg = self.getBuiltin("__retrieveArg");
        self.builtins.__exec = self.getBuiltin("__exec");
    }

    pub fn markAll(self: *VM) void {
        mark(self.env);
        for (0..self.callStack.size) |i| {
            mark(self.callStack.items[i].env);
            mark(self.callStack.items[i].expr);
        }
        for (0..self.returnStack.size) |i| {
            mark(self.returnStack.items[i]);
        }
        for (0..self.protectStack.size) |i| {
            mark(self.protectStack.items[i]);
        }
    }
    pub fn mark(node: NodePtr) void {
        const id = node.getId();
        if (id == .intNumber or id == .floatNumber or id == .bool or id == .nil or id == .void or node.raw().marked) {
            return;
        }
        node.raw().marked = true;
        switch (id) {
            .bool, .string, .atom, .intNumber,  .floatNumber, .primitive, .nil, .void => {},
            .procedure => {
                const p = node.cast(.procedure);
                mark(p.args);
                mark(p.body);
                if (p.optimized) |o| { mark(o); }
            },
            .vector => {
                const l = node.cast(.vector);
                for (l.xs) |x| {
                    mark(x);
                }
            },
            .pair => {
                const p = node.cast(.pair);
                mark(p.fst);
                mark(p.snd);
            },
            .currentCont => {
                const c = node.cast(.currentCont);
                for (c.callStack) |x| {
                    mark(x.env);
                    mark(x.expr);
                }
                for (c.returnStack) |x| {
                    mark(x);
                }
                // mark(c.node);
            },
        }
    }
    pub fn sweep(self: *VM) void {
        var object: *?NodePtr = &self.lastNode;
        while (object.* != null) {
            const raw = object.*.?.raw();
            if (!raw.marked) {
                const unreached = object.*.?;
                object.* = raw.next;
                const id = unreached.getId();
                switch (id) {
                    .bool => {
                        self.allocator.destroy(unreached.cast(.bool));
                    },
                    .primitive => {
                        self.allocator.destroy(unreached.cast(.primitive));
                    },
                    .string => {
                        self.allocator.free(unreached.cast(.string).s);
                        self.allocator.destroy(unreached.cast(.string));
                    },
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
                    .currentCont => {
                        const c = unreached.cast(.currentCont);
                        self.allocator.free(c.callStack);
                        self.allocator.free(c.returnStack);
                        self.allocator.destroy(c);
                    },
                    .procedure => {
                        const p = unreached.cast(.procedure);
                        // self.allocator.free(p.args);
                        // self.allocator.free(p.body);
                        self.allocator.destroy(p);
                    },
                    .nil, .void, .intNumber, .floatNumber => {},
                }
                self.numObjects -= 1;
            } else {
                raw.marked = false;
                object = &(raw.next);
            }
        }
    }
    pub fn gc(self: *VM) void {
        if (self.disableGC) {
            return;
        }
        const numObjects = self.numObjects;
        self.markAll();
        self.sweep();
        self.maxObjects = if (self.numObjects == 0) InitialGCThreshold else self.numObjects * 2;
        if (self.verboseGC) {
           std.debug.print("Collected {d} objects, {d} remaining.\n", .{ numObjects - self.numObjects, self.numObjects });
        }
    }
    pub fn printLastEnv(self: *VM) void {
        const top = self.env.cast(.pair).fst;
        top.debugprint("lastenv:>");
    }
    pub fn getBuiltin(self: *VM, name: []const u8) NodePtr {
        return getEnv(self.env, name).?;
    }
    pub fn _evalList(self: *VM) anyerror!void {
        var x = try self.returnStack.pop();
        var n:u64 = 0;
        while (x.getId() != .nil) {
            self.protect(x.head());
            x = x.tail();
            n += 1;
        }
        for(0..n) |_| {
            const y = try self.protectStack.pop();
            try self.pushStackFrame(y, self.env, 0, .{});
        }
    }
    pub fn _eval(self: *VM) anyerror!void {
        errdefer { self.returnStack.clear();self.callStack.clear();} // or print stacktrace?
        interp: while (self.callStack.size > 0) {
            var currentFrame = try self.callStack.pop();
            self.env = currentFrame.env;
            self.clearProtected();
            self.protect(currentFrame.expr);
            self.protect(currentFrame.env);
            if (currentFrame.flags.isReturn) {
                try self.newIntNumber(currentFrame.numargs);
                try currentFrame.expr.cast(.primitive).body(self);
                continue :interp;
            }
            switch (currentFrame.expr.getId()) {
                .bool, .intNumber, .floatNumber, .string, .void, .procedure, .currentCont, .nil, .primitive => {
                    try self.returnStack.push(currentFrame.expr);
                    continue :interp;
                },
                .atom => {
                    if (getEnv(self.env, currentFrame.expr.getName())) |y| {
                        try self.returnStack.push(y);
                        continue :interp;
                    } else {
                        std.debug.print("name: {s}\n", .{currentFrame.expr.cast(.atom).name});
                        return error.UnknownName;
                    }
                },
                .pair => {
                    const pair = (currentFrame.expr).cast(.pair);

                    if (pair.fst.getId() == .primitive) {
                        // this can happen only after optimizer has run.
                        // so params should be already evaluated..
                        var xs = pair.snd;
                        const n = pair.snd.len();
                        while (xs.getId() == .pair) {
                            try self.returnStack.push(xs.cast(.pair).fst);
                            xs = xs.cast(.pair).snd;
                        }
                        try self.newIntNumber(n);
                        try pair.fst.cast(.primitive).body(self);
                        continue :interp;
                    } else if (pair.fst.getId() == .atom) {
                        if (std.mem.eql(u8, "lambda", pair.fst.cast(.atom).name)) {
                            try self.returnStack.push(pair.snd);
                            try _lambda(self);
                            continue :interp;
                        } else if (std.mem.eql(u8, "begin", pair.fst.cast(.atom).name)) {
                            const n = pair.snd.len();
                            // self.printStack();
                            // self.printReturnStack();
                            if (self.callStack.size > 0 and n > 0) {
                                const lastStackFrame = try self.callStack.headRef();
                                if (lastStackFrame.flags.isReturn and lastStackFrame.expr.cast(.primitive).body == &__returnLast) {
                                    // std.debug.print("yes in return last..\n", .{});
                                    // tailcall?
                                    // FIXME: it's probably wrong... although need to check...
                                    // lastStackFrame.expr = p.body;
                                    // lastStackFrame.flags = .{};
                                    // lastStackFrame.env = self.env;
                                    try self.returnStack.dropN(@intCast(lastStackFrame.numargs - 1));
                                    // for (0..@intCast(lastStackFrame.numargs - 1)) |_| {
                                    //     try self.returnStack.drop1();
                                    // }
                                    lastStackFrame.numargs = n;
                                    try self.returnStack.push(pair.snd);
                                    try self._evalList();
                                    continue :interp;
                                }
                            }
                            if (n == 0) {
                                try self.returnStack.push(_void);
                            } else if (n > 1) {
                                try self.pushStackFrame(self.getBuiltin("__returnLast"), self.env, n,.{.isReturn = true});
                                try self.returnStack.push(pair.snd);
                                try self._evalList();
                            } else {
                                try self.pushStackFrame(pair.snd.head(), self.env, 0, .{});
                            }
                            continue :interp;
                        } else if (std.mem.eql(u8, "if", pair.fst.cast(.atom).name)) {
                            const list = pair.snd; // todo: (if true xxx) works, buf (if #f xxx) throws missing else err
                            const cond = try list.tryHead();
                            const n = list.tail().len();
                            try assertArityEq(2, n);
                            const expr1 = try list.tail().tryHead();
                            const expr2 = try list.tail().tail().tryHead();
                            try self.returnStack.push(expr1);
                            try self.returnStack.push(expr2);
                            try self.pushStackFrame(self.getBuiltin("__if1"), self.env, 3,.{.isReturn = true});
                            try self.pushStackFrame(cond, currentFrame.env, 0, .{});
                            continue :interp;
                        } else if (std.mem.eql(u8, "define", pair.fst.cast(.atom).name)) {
                            try self.returnStack.push(pair.snd);
                            try _define(self);
                            continue :interp;
                        } else if (std.mem.eql(u8, "call/cc", pair.fst.cast(.atom).name)) {
                            // TODO: check arity
                            try self.newCurrentCont();
                            try self.pushStackFrame(self.getBuiltin("ap"), currentFrame.env, 1, .{.isReturn = true});
                            try self.pushStackFrame(try self.returnStack.pop(), currentFrame.env, 0, .{});
                            try self.pushStackFrame(pair.snd.head(), currentFrame.env, 0, .{});
                            continue :interp;
                        } else if (std.mem.eql(u8, "quote", pair.fst.cast(.atom).name)) {
                            try self.returnStack.push(pair.snd.head()); // TODO: why head here?
                            continue :interp;
                        } else if (std.mem.eql(u8, "set!", pair.fst.cast(.atom).name)) {
                            // const name = (try (pair.snd.head()).tryCast(.atom)).name;
                            try self.returnStack.push(pair.snd.head());
                            try self.pushStackFrame(self.getBuiltin("__set"), currentFrame.env, 1, .{.isReturn = true});
                            try self.pushStackFrame(pair.snd.tail().head(), currentFrame.env, 0, .{});
                            continue :interp;
                        }
                    }
                    const args = pair.snd; //args
                    const n =args.len();
                            // try self.push(self.getBuiltin("+"), currentFrame.env, n,.{.isReturn = true});
                            // try self.returnStack.push(pair.snd);
                    const f = pair.fst; // f
                    try self.returnStack.push(args);
                    // here first eval f and check if it is a macro, if not proceed to eval args 
                    try self.pushStackFrame(self.builtins.__ap0, self.env, n, .{.isReturn = true});
                    try self.pushStackFrame(f, self.env, n, .{});

                    // try self.pushStackFrame(self.getBuiltin("ap"), self.env, n, .{.isReturn = true});
                    // try self.returnStack.push(args);
                    // try self._evalList();
                    // try self.pushStackFrame(f, self.env, args.len(), .{});
                    continue :interp;
                },
                else => {
                    std.debug.panic("eval not implemented: {any}", .{currentFrame.expr.getId()});
                },
            }
        }
    }

    pub fn printStack(self: *VM) void {
        std.debug.print("stack: \n", .{});
        for (0..self.callStack.size) |i| {
            Node.debugprint(self.callStack.items[i].expr, ">> ");
        }
        std.debug.print("--- \n", .{});
    }
    pub fn printReturnStack(self: *VM) void {
        std.debug.print("returnStack: \n", .{});
        for (0..self.returnStack.size) |i| {
            NodePtr.debugprint(&self.returnStack.items[i], ">> ");
        }
        std.debug.print("--- \n", .{});
    }
    pub fn reverseList(self: *VM) anyerror!void {
        const n = (try self.returnStack.head()).len();
        var xs = try std.ArrayList(NodePtr).initCapacity(self.allocator, @intCast(n));
        defer xs.deinit(self.allocator);
        var ys = try self.returnStack.pop();
        self.protect(ys);
        defer self.protectStack.popOrDie();
        // try self.returnStack.push(ys);
        // defer self.returnStack.pop();
        for (0..@as(usize, @intCast(n))) |_| {
            xs.appendAssumeCapacity(ys.head());
            ys = ys.tail();
        }
        try self.newList();
        for (0..@intCast(n)) |i| {
            try self.returnStack.push(xs.items[i]);
            try self.appendToList();
        }
    }
    pub fn restore(self: *VM, cont: *Node.CurrentCont) anyerror!void {
        self.callStack.size = cont.callStack.len;
        for (0..self.callStack.size) |i| self.callStack.items[i] = cont.callStack[i];
        self.returnStack.size = cont.returnStack.len;
        for (0..self.returnStack.size) |i| self.returnStack.items[i] = cont.returnStack[i];
    }
    pub fn pushExprsToCallstack(self: *VM) anyerror!void {
        while (self.returnStack.size > 0) {
            try self.pushStackFrame(try self.returnStack.pop(), self.topLevelEnv, 0, .{});
        }
    }
};
// Closures and Scope: When a lambda expression is evaluated, it "remembers" the environment in which it was created.
// This forms a closure, allowing the created procedure to access variables that were in scope at the time it was defined,
// even when called from a different scope later.
pub fn repl(gpa: std.mem.Allocator, vm: *VM, parser: *Parser) !void {
    _ = linenoise.linenoiseHistoryLoad("/tmp/puny-scheme.hist");
    defer _ = linenoise.linenoiseHistorySave("/tmp/puny-scheme.hist");
    var threaded: std.Io.Threaded = .init_single_threaded;
    // var stdin_buffer: [2048]u8 = undefined;
    var stdout_buffer: [2048]u8 = undefined;
    var stdout_writer = std.Io.File.stdout().writer(threaded.io(), &stdout_buffer);
    // var stdin_reader = std.Io.File.stdin().reader(threaded.io(), &stdin_buffer);
    // const stdin = &stdin_reader.interface;
    const stdout = &stdout_writer.interface;

    var lineBuffer = try std.ArrayList(u8).initCapacity(gpa, 4096);
    defer lineBuffer.deinit(gpa);

    try stdout.print(" ** Puny scheme 0.01 **\n", .{});
    try stdout.flush();
    _ = linenoise.linenoiseHistorySetMaxLen(256);
    linenoise.linenoiseSetMultiLine(1);
    var prompt = "==> ";
    repl: while (linenoise.linenoise(prompt)) |line| {
        const lastLineLength = std.mem.len(line);
        try lineBuffer.appendSlice(gpa, std.mem.span(line));
        _ = linenoise.linenoiseHistoryAdd(line);
        linenoise.linenoiseFree(line);

        try lineBuffer.append(gpa, 0);
        parser.parse(lineBuffer.items[0..lineBuffer.items.len-1 :0]) catch |e| {
            switch (e) {
                ParserError.UnmatchedParen, lex.LexerError.UnclosedString => {
                    _ = lineBuffer.pop();
                    if (lastLineLength != 0) {
                        try lineBuffer.append(gpa, '\n');
                        vm.returnStack.clear();
                        prompt = "    ";
                        continue :repl;
                    }
                },
                else => {}
            }
            lineBuffer.clearRetainingCapacity();
            vm.returnStack.clear();
            try stdout.print("parse error: {any}\n", .{e});
            try stdout.flush();
            prompt = "==> ";
            continue :repl;
        };
        try vm.pushExprsToCallstack();
        vm.env = vm.topLevelEnv;
        vm._eval() catch |e| {
            try stdout.print("error: {any}\n", .{e});
            try stdout.flush();
        };
        for (0..vm.returnStack.size) |i| {
            const item = vm.returnStack.items[i];
            if (item.getId() != .void) {
                item.debugprint("");
            }
        }
        lineBuffer.clearRetainingCapacity();
        // vm.printReturnStack();
        vm.returnStack.clear();
        prompt = "==> ";

        // try stdout.print(">> ", .{});
        // try stdout.flush();
    }
}
const initialBuffer = @embedFile("./init.scm");
pub fn main() !void {
    var gpa = std.heap.GeneralPurposeAllocator(.{}).init;
    defer _ = gpa.deinit();
    const allocator = gpa.allocator();
    // var arena = std.heap.ArenaAllocator.init(allocator);
    // defer arena.deinit();
    var vm = try VM.init(allocator, true);
    defer vm.destroy();
    // vm.disableGC = true;
    var parser = Parser.init(vm, allocator);
    try parser.parse(initialBuffer);

    try vm.pushExprsToCallstack();

    // std.debug.print("{*}", .{vm});

    try vm._eval();
    for (0..vm.returnStack.size) |i| {
        const item = vm.returnStack.items[i];
        if (item.getId() != .void) {
            item.debugprint("");
        }
    }
    // vm.printStack();
    // vm.printReturnStack();
    vm.returnStack.clear();

    try repl(allocator, vm, &parser);
    std.debug.print("\n", .{});
}
pub fn testExpr(buff: [:0]const u8) !*VM {
    const allocator = std.testing.allocator;
    var vm = try VM.init(allocator, false);
    errdefer vm.destroy();
    var parser = Parser.init(vm, allocator);
    try parser.parse(buff);
    try vm.pushExprsToCallstack();
    try vm._eval();
    return vm;
}
test "basic interpereter test" {
    var vm = try testExpr("(+ 1 2 3 4 5)");
    defer vm.destroy();

    try std.testing.expectEqual(NodePtr.Id.intNumber, (try vm.returnStack.head()).getId());
    try std.testing.expectEqual(1, vm.returnStack.size);
    try std.testing.expectEqual(15, (try vm.returnStack.head()).getIntValue());
}

test "named let test" {
    const expr = 
    \\(let fac ([n 4])
    \\(if (zero? n)
    \\    1
    \\    (* n (fac (- n 1)))))
    ;
    var vm = try testExpr(expr);
    defer vm.destroy();
    try std.testing.expectEqual(1, vm.returnStack.size);
    try std.testing.expectEqual(24, (try vm.returnStack.head()).getIntValue());
}

// FIXME: print to a stream or something.. (test failed if program outputs anything in stderr);
// test "leak test" {
//        try std.testing.expectError(error.UnknownName, testExpr("_fooBar_unknown_name"));
//
// }
