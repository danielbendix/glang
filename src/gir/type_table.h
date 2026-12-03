#pragma once

#include "type_id.h"

#include "containers/sharded_array.h"

namespace GIR {
    struct TypeTable {
        struct PointerType {
            TypeID pointeeType;
        };

        struct AlignedPointerType {
            TypeID pointeeType;
            Align alignment;
        };

        struct OptionalType {
            TypeID contained;
        };

        struct FunctionType {
            TypeID returnType;
            Optional<TypeID> errorType;
            u32 numArguments;
            TypeID arguments[];
        };

        struct StructType {
            Symbol name;

            // TODO: Layout
            // TODO: Members
            // TODO: Methods
            // TODO: Static methods
        };

        struct EnumType {
            Symbol name;
        };

        struct UnionType {
            Symbol name;
        };

        struct ProtocolType {
            Symbol name;

            // TODO: Function declarations
        };

        ShardedArray<PointerType> pointers;
        ShardedArray<AlignedPointerType> alignedPointers;
        ShardedArray<OptionalType> optionals;
        ShardedArray<StructType> structs;
        ShardedArray<EnumType> enums;
        ShardedArray<UnionType> unions;
        ShardedArray<ProtocolType> protocols;

        PointerType *NONNULL getPointerType(u32 index) {
            return &pointers[index];
        }

        AlignedPointerType *NONNULL getAlignedPointerType(u32 index) {
            return &alignedPointers[index];
        }

        OptionalType *NONNULL getOptionalType(u32 index) {
            return &optionals[index];
        }

        StructType *NONNULL getStructType(u32 index) {
            return &structs[index];
        }

        EnumType *NONNULL getEnumType(u32 index) {
            return &enums[index];
        }

        UnionType *NONNULL getUnionType(u32 index) {
            return &unions[index];
        }

        ProtocolType *NONNULL getProtocolType(u32 index) {
            return &protocols[index];
        }
    };
}
