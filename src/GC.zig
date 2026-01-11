const std = @import("std");

pub const ObjectType = enum {
    pair,
    int
};

pub const Object = struct {
    type: ObjectType,
    value: Value,
    marked: u8 = 0,
    next: ?*Object,

    const Value = union {
        int: i32,
        pair: struct {
            head: *Object,
            tail: *Object
        }
    };

    pub fn print(self: *Object) void {
        if (self.type == .int) {
            std.debug.print("{d}", .{ self.value.int });
        } else {
            std.debug.print("(", .{});
            self.value.pair.head.print();
            std.debug.print(", ", .{});
            self.value.pair.tail.print();
            std.debug.print(")", .{});
        }
    }
};

pub const MaxStack:usize = 256;
pub const InitialGCThreshold:usize = 8;

const VM = struct {
    stack: [MaxStack]*Object,
    stackSize: usize,
    allocator: std.mem.Allocator,
    firstObject: ?*Object,
    numObjects: usize,
    maxObjects: usize,

    pub fn init(allocator: std.mem.Allocator) !*VM {
        const vm = try allocator.create(VM);
        vm.stackSize = 0;
        vm.allocator = allocator;
        vm.firstObject = null;
        vm.numObjects = 0;
        vm.maxObjects = InitialGCThreshold;
        return vm;
    }
    pub fn deinit(self: *VM) void {
        self.free();
        self.allocator.destroy(self);
    }
    pub fn push(self: *VM, value: *Object) void {
        if (self.stackSize >= MaxStack) {
            @panic("stack overflow");
        }
        self.stack[self.stackSize] = value;
        self.stackSize += 1;
    }
    pub fn pop(self: *VM) *Object {
       if (self.stackSize == 0) {
            @panic("stack underflow");
       }
       self.stackSize -=1;
       return self.stack[self.stackSize];
    }
    pub fn newObject(self: *VM, _type: ObjectType) !*Object {
        if (self.numObjects == self.maxObjects) {
            self.gc();
        }
        const obj = try self.allocator.create(Object);
        obj.type = _type;
        obj.marked = 0;
        obj.next = self.firstObject;
        self.firstObject = obj;
        self.numObjects += 1;
        return obj;
    }
    pub fn pushInt(self: *VM, i: i32) !void {
        const o = try self.newObject(.int);
        o.value = .{.int = i};
        self.push(o);
    }
    pub fn pushPair(self: *VM) !*Object {
        const o = try self.newObject(.pair);
        o.value = .{.pair = .{.tail = self.pop(), .head = self.pop()}};
        self.push(o);
        return o;
    }
    pub fn markAll(self: *VM) void {
        for(0..self.stackSize) |i| {
            self.mark(self.stack[i]);
        }
    }
    pub fn mark(self: *VM, obj: *Object) void {
        _ = &self;
        if (obj.marked == 1) {
            return;
        }
        obj.marked = 1;
        if (obj.type == .pair) {
            self.mark(obj.value.pair.head);
            self.mark(obj.value.pair.tail);
        }
    }
    pub fn sweep(self: *VM) void {
        var object:*?*Object = &self.firstObject;
        while (object.* != null) {
            if (object.*.?.marked == 0) {
                const unreached = object.*.?;
                object.* = unreached.next;
                self.allocator.destroy(unreached);
                self.numObjects -=1;
            } else {
                object.*.?.marked = 0;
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
    pub fn free(self: *VM) void {
        self.stackSize = 0;
        self.gc();
    }
};
pub fn perfTest(allocator: std.mem.Allocator) !void {
  std.debug.print("Performance Test.\n", .{});
    const vm = try VM.init(allocator);
    defer vm.deinit();

  for (0..1000) |i| {
    for (0..20) |_| {
      try vm.pushInt(@intCast(i));
    }

    for (0..20) |_| {
      _ = vm.pop();
    }
  }
}

pub fn run(allocator: std.mem.Allocator) !void {
    const vm = try VM.init(allocator);
    defer vm.deinit();
    try vm.pushInt(1);
    try vm.pushInt(2);
    _ = try vm.pushPair();
    try vm.pushInt(3);
    try vm.pushInt(4);
    _ = try vm.pushPair();
    const p = try vm.pushPair();
    p.print();
    // _ = vm.pop();
    // _ = vm.pop();
    vm.gc();
    try perfTest(allocator);
    // vm.free();

}
