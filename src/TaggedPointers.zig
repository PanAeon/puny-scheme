

// 0x0000 0048  1030 8C90 0200
//   └───┬───┘  └─────┬──────┘
//   Data Bits  48-bit Address
//              7fff 7d55 16f0
const CanonicalAddressSize:u64 = 48;
const PtrMask:u64 = 0x0000FFFFFFFFFFFF;

pub const NodePtrTag = packed struct (u16) {
    isInt: bool = false,
    _ : u15 = 0,
};
//credit https://vectrx.substack.com/p/pointer-tagging-in-c-the-art-of-packing
pub const NodePtr = struct {
    ptr: u64,

    pub fn init(p: *Node, tag: NodePtrTag) NodePtr {
        var _p: NodePtr = .{ .ptr = @intFromPtr(p) };
        _p.packTag(tag);
        return _p;
    }

    pub fn packTag(self: *NodePtr, data: NodePtrTag) void {
        const packedData = @as(u64, @as(u16, @bitCast(data))) << CanonicalAddressSize;
        const maskedPtr = self.ptr & PtrMask;
        self.ptr = packedData | maskedPtr;
    }

    pub fn extractTag(self: *NodePtr) NodePtrTag {
        return @bitCast(@as(u16, @intCast(self.ptr >> CanonicalAddressSize)));
    }

    pub fn raw(self: *NodePtr) *Node {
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
};

