
const std = @import("std");


const Gc = @This();


// Implementation of GC from the paper
// "An Efficient Non-Moving Garbage Collector for Functional Languages"
// by Katsuhiro Ueno Atsushi Ohori Toshiaki Otomo


// const GarbageCollector = struct {
// };
