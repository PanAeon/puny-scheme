const std = @import("std");
const GC = @import("GC.zig");
const lex = @import("lexer.zig");

pub var _voidNode: Node.Void = .{ .base = .{.id = .void}};
pub const _void: *Node  = &_voidNode.base;
pub const Node = struct {
    id: Id,
    marked: bool = false,
    next: ?*Node = null,


    pub const Id = enum {
        atom,
        list,
        dottedList,
        number,
        string,
        bool,
        primitive,
        procedure,
        void,

        pub fn Type(comptime id: Id) type {
            return switch (id) {
                .atom => Atom,
                .list => List,
                .dottedList => DottedList,
                .number => Number,
                .string => String,
                .bool => Bool,
                .primitive => Primitive,
                .procedure => Procedure,
                .void => Void
            };
        }
    };
    pub fn cast(base: *Node, comptime id: Id) *id.Type() {
        return @alignCast(@fieldParentPtr("base", base));
        // if (base.id == id) {
        //     return @alignCast(@fieldParentPtr("base", base));
        // }
        // return null;
    }


    pub const Primitive = struct {
        base: Node = .{ .id = .primitive },
        body: *const fn (*VM, []*Node) anyerror!*Node
    };

    pub const Procedure = struct {
        base: Node = .{ .id = .procedure },
        args: []*Node,
        body: []*Node,
    };

    pub const Atom = struct {
        base: Node = .{ .id = .atom },
        name: []const u8
    };
    pub const List = struct {
        base: Node = .{ .id = .list },
        xs: []*Node,
    };
    pub const DottedList = struct {
        base: Node = .{ .id = .dottedList },
        xs: []*Node,
        last: *Node,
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
    
    pub const Void = struct {
        base: Node = .{ .id = .void },
    };

    
    pub fn debugprint(self: *Node) void {
        self.print();
        std.debug.print("\n", .{});
    }
    pub fn print(n: *Node) void {
        switch (n.id)  {
                .atom => {
                    const b = n.cast(.atom);
                    std.debug.print("{s} ", .{b.name});
                },
                .list => {
                    const b = n.cast(.list);
                    std.debug.print("(", .{});
                    for (b.xs) |expr| {
                      expr.print();
                    }
                    std.debug.print(") ", .{});
                },
                .dottedList => {
                    const b = n.cast(.dottedList);
                    std.debug.print("(", .{});
                    for (b.xs) |expr| {
                      expr.print();
                    }
                    std.debug.print(". ", .{});
                    b.last.print();
                    std.debug.print(") ", .{});
                },
                .number => {
                    const b = n.cast(.number);
                    std.debug.print("{d} ", .{b.value});
                },
                .primitive => {
                    std.debug.print("<builtin> func", .{});
                },
                .void => {
                },
                .procedure => {
                    const p = n.cast(.procedure);
                    std.debug.print("( ...", .{});
                    std.debug.print("(", .{});
                    for (p.args) |expr| {
                      expr.print();
                    }
                    std.debug.print(") ", .{});
                    for (p.body) |expr| {
                      expr.print();
                    }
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

    pub fn parse(self: *Parser) !*Node {
        return try self.parseExprs();
    }
    pub fn parseExprs(self: *Parser) !*Node {
        var exprs : std.ArrayList(*Node) = .empty;
        defer exprs.deinit(self.allocator);

        try self._parseExprs(&exprs);
        return self.vm.newList(exprs.items);
    }

    pub fn _parseExprs(self: *Parser, exprs: *std.ArrayList(*Node)) !void {
        while (true) {
            self.token = self.lexer.nextToken();
            if (self.token.id == .eof) {
                break;
            }
            const expr = try self.parseExpr();
            try exprs.append(self.allocator, expr);
        }
    }
    pub fn parseExpr(self: *Parser) anyerror!*Node {
        switch (self.token.id) {
            .boolean => {
                const b = std.mem.eql(u8, "#t", self.token.slice(self.lexer.yyinput));
                return try self.vm.newBool(b);
            },
            .lparen => {
                var exprs : std.ArrayList(*Node) = .empty;
                var last: *Node = undefined;
                defer exprs.deinit(self.allocator);
                const isDotted = try self.parseList(&exprs, &last);
                if (!isDotted) {
                    return try self.vm.newList(exprs.items);
                } else {
                    return try self.vm.newDottedList(exprs.items, last);
                }
            },
            .number => {
                const n = try std.fmt.parseInt(i32, self.token.slice(self.lexer.yyinput), 0);
                return self.vm.newNumber(n);
            },
            .string => {
                // FIXME: remove quotes, deal with \\
                return try self.vm.newString(self.token.slice(self.lexer.yyinput));
            },
            .identifier => {
                return try self.vm.newAtom(self.token.slice(self.lexer.yyinput));
            },
            else => {
                std.debug.panic("not implemented {any}\n", .{self.token.id});
            }
        }
    }
    pub fn parseList(self: *Parser, exprs: *std.ArrayList(*Node), last: **Node) !bool {
        var isDotted = false;
        while (true) {
            self.token = self.lexer.nextToken();
            if (self.token.id == .rparen) {
                break;
            }
            if (self.token.id == .identifier and std.mem.eql(u8, ".", self.token.slice(self.lexer.yyinput))) {
                isDotted = true;
                self.token = self.lexer.nextToken();
                const expr = try self.parseExpr();
                last.* = expr;
                self.token = self.lexer.nextToken();
                if (self.token.id != .rparen) {
                    @panic("wrong improper list");
                }
                break;
            }
            const expr = try self.parseExpr();
            try exprs.append(self.allocator, expr);
        }
        return isDotted;
    }
};

pub fn _add(interpreter: *VM, args: []*Node) anyerror!*Node {
            var res: i32 = 0;
            for (args) |a| {
                res += a.cast(.number).value;
            }
            const number = try interpreter.arena.create(Node.Number);
            number.* = .{
                .value = res
            };
            return &number.base;
}

pub fn _define(interpreter: *VM, args: []*Node) anyerror!*Node {
    if (args.len < 2) {
        @panic("define requires at least 2 args");
    }
    if (args[0].id == .atom) {
        if (args.len != 2) {
            @panic("multiple expressions after identifier");
        }
        const e = try interpreter.arena.create(EnvEntry);
        e.* = .{
            .names = try interpreter.arena.dupe([]const u8, &.{args[0].cast(.atom).name}),
            .data = try interpreter.arena.dupe(*Node, &.{args[1]}),
            .next = interpreter.env
        };
        interpreter.env = e;
        // try interpreter.defines.put(args[0].cast(.atom).name, args[1]);
        return _void;
    } else if (args[0].id == .list) {
        const xs = args[0].cast(.list).xs;
        if (xs.len == 0) {
            @panic("define requires at least function name");
        }
        const name = xs[0];
        if (name.id != .atom) {
            @panic("function name must be identifier");
        }
        const f = try interpreter.arena.create(Node.Procedure);
        f.* = .{
            .args = xs[1..],
            .body = args[1..]
        };
        const e = try interpreter.arena.create(EnvEntry);
        e.* = .{
            .names = try interpreter.arena.dupe([]const u8, &.{name.cast(.atom).name}),
            .data = try interpreter.arena.dupe(*Node, &.{&f.base}),
            .next = interpreter.env
        };
        interpreter.env = e;
        // try interpreter.defines.put(name.cast(.atom).name, &f.base);
        // return &f.base;
        return _void;
    } else {
        @panic("can't define not atom");
    }
}
pub const EnvEntry = struct {
    next: ?*EnvEntry,
    names: [][]const u8,
    data: []*Node,

    pub fn get(self: *EnvEntry, name: []const u8) ?*Node {
        for (self.names, 0..) |n,i| {
            if (std.mem.eql(u8, n, name)) {
                return self.data[i];
            }
        }
        if (self.next) |nxt| {
           return nxt.get(name);
        }
        return null;
    }
};

pub const MaxStack:usize = 1024;
pub const InitialGCThreshold:usize = 8;

pub const VM = struct {
    allocator: std.mem.Allocator,
    arena: std.mem.Allocator,
    env: ?*EnvEntry = null,
    lastNode: ?*Node = null,
    numObjects: usize = 0,
    maxObjects: usize = InitialGCThreshold,

    pub fn init(arena: std.mem.Allocator) !VM {
        var vm: VM = .{
            .arena = arena,
            .allocator = arena,
        };
        vm.env = try vm.createInitialEnv();
        return vm;
    }

    pub fn newList(self: *VM, xs: []*Node) !*Node {
        if (self.numObjects == self.maxObjects) {
            self.gc();
        }
        const l = try self.allocator.create(Node.List);
        l.* = .{
            .xs = try self.allocator.dupe(*Node, xs),
        };
        l.base.next = self.lastNode;
        self.lastNode = &l.base;
        self.numObjects += 1;
        return &l.base;
    }
    pub fn newProc(self: *VM, args: []*Node, body: []*Node) !*Node {
        if (self.numObjects == self.maxObjects) {
            self.gc();
        }
        const l = try self.allocator.create(Node.Procedure);
        l.* = .{
            .args = try self.allocator.dupe(*Node, args),
            .body = try self.allocator.dupe(*Node, body),
        };
        l.base.next = self.lastNode;
        self.lastNode = &l.base;
        self.numObjects += 1;

        return &l.base;
    }
    pub fn newString(self: *VM, xs: []const u8) !*Node {
        if (self.numObjects == self.maxObjects) {
            self.gc();
        }
        const l = try self.allocator.create(Node.String);
        l.* = .{
            .s = try self.allocator.dupe(u8, xs),
        };
        l.base.next = self.lastNode;
        self.lastNode = &l.base;
        self.numObjects += 1;
        return &l.base;
    }
    pub fn newAtom(self: *VM, xs: []const u8) !*Node {
        if (self.numObjects == self.maxObjects) {
            self.gc();
        }
        const l = try self.allocator.create(Node.Atom);
        l.* = .{
            .name = try self.allocator.dupe(u8, xs),
        };
        l.base.next = self.lastNode;
        self.lastNode = &l.base;
        self.numObjects += 1;
        return &l.base;
    }
    pub fn newDottedList(self: *VM, xs: []*Node, last: *Node) !*Node {
        if (self.numObjects == self.maxObjects) {
            self.gc();
        }
        const l = try self.allocator.create(Node.DottedList);
        l.* = .{
            .xs = try self.allocator.dupe(*Node, xs),
            .last = last
        };
        l.base.next = self.lastNode;
        self.lastNode = &l.base;
        self.numObjects += 1;
        return &l.base;
    }
    pub fn newNumber(self: *VM, n: i32) !*Node {
        if (self.numObjects == self.maxObjects) {
            self.gc();
        }
        const l = try self.allocator.create(Node.Number);
        l.* = .{
            .value = n
        };
        l.base.next = self.lastNode;
        self.lastNode = &l.base;
        self.numObjects += 1;
        return &l.base;
    }
    pub fn newBool(self: *VM, b: bool) !*Node {
        if (self.numObjects == self.maxObjects) {
            self.gc();
        }
        const l = try self.allocator.create(Node.Bool);
        l.* = .{
            .value = b
        };
        l.base.next = self.lastNode;
        self.lastNode = &l.base;
        self.numObjects += 1;
        return &l.base;
    }
    pub fn newBuiltin(self: *VM,  f: *const fn (*VM, []*Node) anyerror!*Node) !*Node {
        if (self.numObjects == self.maxObjects) {
            self.gc();
        }
        const func = try self.allocator.create(Node.Primitive);
        func.* = .{
            .body = f
        };
        func.base.next = self.lastNode;
        self.lastNode = &func.base;
        self.numObjects += 1;
        return &func.base;
    }
    pub fn createInitialEnv(self: *VM) !*EnvEntry {
        const e = try self.arena.create(EnvEntry);
        e.* = .{
            .names = try self.arena.dupe([]const u8, &.{"+", "define"}),
            .data = try self.arena.dupe(*Node, &.{try self.newBuiltin(_add), try self.newBuiltin(_define)}),
            .next = self.env
        };
        return e;
    }

    pub fn markAll(self: *VM) void {
        var entry = self.env;
        while (entry) |e| : (entry = entry.?.next) {
            for (e.data) |n| {
                mark(n);
            }
        }
    }
    pub fn mark(node: *Node) void {
        if (node.marked) {
            return;
        }
        node.marked = true;
        switch (node.id) {
            .bool, .string, .atom, .number, .primitive, .void  => {},
            .procedure => {
                const p = node.cast(.procedure);
                for(p.args) |a| {mark(a);}
                for(p.body) |x| {mark(x);}
            },
            .list => {
                const l = node.cast(.list);
                for (l.xs) |x| { mark(x); }
            },
            .dottedList => {
                const l = node.cast(.dottedList);
                for (l.xs) |x| { mark(x); }
                mark(l.last);
            },
        }
    }
    pub fn sweep(self: *VM) void {
        var object:*?*Node = &self.lastNode;
        while (object.* != null) {
            if (!object.*.?.marked) {
                const unreached = object.*.?;
                object.* = unreached.next;
                self.allocator.destroy(unreached);
                self.numObjects -=1;
            } else {
                object.*.?.marked = false;
                object = &(object.*.?.next);
            }
        }
    }
    pub fn gc(self: *VM) void {
        const numObjects = self.numObjects;
        self.markAll();
        self.sweep();
        self.maxObjects = if (self.numObjects == 0) InitialGCThreshold else self.numObjects * 2;
        std.debug.print("Collected {d} objects, {d} remaining.\n", .{numObjects - self.numObjects,
         self.numObjects});
    }
    pub fn eval(self: *VM, node: *Node) anyerror!*Node {
        switch (node.id) {
           .bool => return node,
           .number => return node,
           .string => return node,
           .atom => {
                const a = node.cast(.atom);
                if (self.env.?.get(a.name)) |x| {
                    return x;
                } else {
                    std.debug.panic("unknown id: {s}", .{a.name});
                }
            },
           // .atom => return node,
           .list => {
                return self.evalList(node.cast(.list));
           },
           else => { std.debug.panic("eval not implemented: {any}", .{node.id});}
           
        }
    }
    pub fn evalList(self: *VM, xs: *Node.List) !*Node {
        if (xs.xs.len == 0) {
            return &xs.base;
        }
        if (xs.xs.len == 2 and xs.xs[0].id == .atom and std.mem.eql(u8, "quote", xs.xs[0].cast(.atom).name)) {
            return xs.xs[1];
        }
        const f = xs.xs[0];
        var args = xs.xs[1..];
        if (f.id == .atom and std.mem.eql(u8, "define", f.cast(.atom).name)) {
        } else {
            for (0..args.len) |i| {
                args[i] = try self.eval(args[i]); // ok for define we don't evaluate args?
            }
        }
        return self.apply(f, args);
    }
    pub fn apply(self: *VM, f: *Node, args: []*Node) !*Node {
        if (f.id == .primitive) {
            std.debug.print("told ya\n", .{});
            const g = f.cast(.primitive);
            return g.body(self, args);
        }
        if (f.id == .atom) {
            if ( self.env.?.get(f.cast(.atom).name)) |node| {
                if (node.id == .primitive) {
                    const g = node.cast(.primitive);
                    return g.body(self, args);
                } else if (node.id == .procedure) {
                    const p = node.cast(.procedure);
                    var names: [64][]const u8 = undefined;
                    for (p.args, 0..) |arg, i| {
                        const a = arg.cast(.atom);
                        names[i] = a.name;
                    }
                    const e = try self.arena.create(EnvEntry);
                    e.* = .{
                        .names = try self.arena.dupe([]const u8, names[0..p.args.len]),
                        .data = try self.arena.dupe(*Node, args),
                        .next = self.env
                    };
                    self.env = e;
                    const res = try self.eval(p.body[0]);
                    self.env = self.env.?.next;
                    return res;
                } else {
                    @panic("not callable expected procedure");
                }
            } else {
              @panic("not found");
            }
        } else {
            @panic("not callable. expected procedure");
        }
        std.debug.panic("not implemented {s}", .{f.name});
    }
};

pub fn main() !void {
    const buffer =
           \\ (+ 2 3) (define (pi x y) (+ x y)) (pi 0 3)
        // \\ (define (pi x y) (+ x y)) (pi 2 3)
    ;
    // const buffer =
    //    \\ (#t (#f)  (+ foo . 32)) (a . (b . (c . (d . (e . ()))))) (null? obj)
    // ;
    var gpa = std.heap.GeneralPurposeAllocator(.{}).init;
    defer _ = gpa.deinit();
    const allocator = gpa.allocator();
    var arena = std.heap.ArenaAllocator.init(allocator);
    defer arena.deinit();
    var lexer = lex.Lexer.init(buffer);
    var vm = try VM.init(arena.allocator());
    var parser = Parser.init(&lexer, allocator, &vm);
    const node  = try parser.parse();
    node.debugprint();

    const xs = node.cast(.list).xs;
    for (xs) |x| {
       const res = try vm.eval(x);
       res.debugprint();
    }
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

