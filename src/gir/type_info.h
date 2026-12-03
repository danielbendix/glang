#pragma once

#include "common.h"

#include "type_id.h"
#include "type_table.h"

namespace GIR {
    struct PointerInfo {
        TypeID pointee;
        bool isConst;
        bool isVolatile;
        // TODO: Use a different kind of optional.
        std::optional<Align> alignment;
    };

    struct IntegerInfo {
        bool isSigned;
        u16 bitWidth;
    };

    struct OptionalInfo {
        TypeID contained;
    };

    struct StructInfo {
        TypeTable::StructType *type;
    };

    struct EnumInfo {
        TypeTable::EnumType *type;
    };

    struct UnionInfo {
        TypeTable::UnionType *type;
    };

    struct FunctionInfo {
        TypeTable::FunctionType *type;
    };
}

template <>
struct TypeTagTraits<TypeTag::Special> {
    using Info = SpecialTypes::Tag;
};

template <>
struct TypeTagTraits<TypeTag::PointerInline> {
    static constexpr bool USES_CONTEXT = false;
    using Info = GIR::PointerInfo;

    static constexpr u8 FLAG_BITS = 2;
    static constexpr u8 CONST_BIT = 0;
    static constexpr u8 VOLATILE_BIT = 1;

    Info makeInfo(TypeID id) {
        assert(id.tag() == TypeTag::PointerInline);

        bool isConst = (id.index() >> CONST_BIT) & 1;
        bool isVolatile = (id.index() >> VOLATILE_BIT) & 1;
        TypeID pointee = TypeID(id.index() >> FLAG_BITS);

        return Info{pointee, isConst, isVolatile, {}};
    }
};

template <>
struct TypeTagTraits<TypeTag::Pointer> {
    static constexpr bool USES_CONTEXT = true;
    using Info = GIR::PointerInfo;

    static constexpr u8 FLAG_BITS = 2;
    static constexpr u8 CONST_BIT = 0;
    static constexpr u8 VOLATILE_BIT = 1;

    Info makeInfo(TypeID id, GIR::TypeTable& table) {
        assert(id.tag() == TypeTag::Pointer);

        bool isConst = (id.index() >> CONST_BIT) & 1;
        bool isVolatile = (id.index() >> VOLATILE_BIT) & 1;
        auto *pointerType = table.getPointerType(id.index() >> FLAG_BITS);
        return GIR::PointerInfo{pointerType->pointeeType, isConst, isVolatile, {}};
    }
};

template <>
struct TypeTagTraits<TypeTag::AlignedPointer> {
    static constexpr bool USES_CONTEXT = true;
    using Info = GIR::PointerInfo;

    static constexpr u8 FLAG_BITS = 2;
    static constexpr u8 CONST_BIT = 0;
    static constexpr u8 VOLATILE_BIT = 1;

    Info makeInfo(TypeID id, GIR::TypeTable& table) {
        assert(id.tag() == TypeTag::AlignedPointer);

        bool isConst = (id.index() >> CONST_BIT) & 1;
        bool isVolatile = (id.index() >> VOLATILE_BIT) & 1;
        auto *pointerType = table.getAlignedPointerType(id.index() >> FLAG_BITS);
        return GIR::PointerInfo{pointerType->pointeeType, isConst, isVolatile, pointerType->alignment};
    }
};

template <>
struct TypeTagTraits<TypeTag::Integer> {
    static constexpr bool USES_CONTEXT = false;
    using Info = GIR::IntegerInfo;

    Info makeInfo(TypeID id) {
        assert(id.tag() == TypeTag::OptionalInline);

        IntegerType integer{id};

        return GIR::IntegerInfo{integer.isSigned, integer.bitWidth};
    }
};

template <>
struct TypeTagTraits<TypeTag::OptionalInline> {
    static constexpr bool USES_CONTEXT = false;
    using Info = GIR::OptionalInfo;

    Info makeInfo(TypeID id) {
        assert(id.tag() == TypeTag::OptionalInline);

        TypeID contained = TypeID(id.index());
        return Info{contained};
    }
};

template <>
struct TypeTagTraits<TypeTag::Optional> {
    static constexpr bool USES_CONTEXT = true;
    using Info = GIR::OptionalInfo;

    Info makeInfo(TypeID id, GIR::TypeTable& table) {
        assert(id.tag() == TypeTag::Optional);

        auto *optionalType = table.getOptionalType(id.index());
        return GIR::OptionalInfo{optionalType->contained};
    }
};

template <>
struct TypeTagTraits<TypeTag::Struct> {
    static constexpr bool USES_CONTEXT = true;
    using Info = GIR::StructInfo;

    Info makeInfo(TypeID id, GIR::TypeTable& table) {
        auto *structType = table.getStructType(id.index());
        return GIR::StructInfo{structType};
    }
};

template <>
struct TypeTagTraits<TypeTag::Enum> {
    static constexpr bool USES_CONTEXT = true;
    using Info = GIR::EnumInfo;

    Info makeInfo(TypeID id, GIR::TypeTable& table) {
        auto *enumType = table.getEnumType(id.index());
        return GIR::EnumInfo{enumType};
    }
};

template <>
struct TypeTagTraits<TypeTag::Union> {
    static constexpr bool USES_CONTEXT = true;
    using Info = GIR::EnumInfo;

    Info makeInfo(TypeID id, GIR::TypeTable& table) {
        auto *enumType = table.getEnumType(id.index());
        return GIR::EnumInfo{enumType};
    }
};

template <>
struct TypeTagTraits<TypeTag::Function> {
    static constexpr bool USES_CONTEXT = true;
    using Info = GIR::EnumInfo;

    Info makeInfo(TypeID id, GIR::TypeTable& table) {
        auto *enumType = table.getEnumType(id.index());
        return GIR::EnumInfo{enumType};
    }
};

namespace GIR {

    template <typename T>
    struct TypeInfoHelper;

    template <TypeTag... TypeTags>
    struct TypeInfoHelper<TypeTagSet<TypeTags...>> {
        using Types = TypeList<typename TypeTagTraits<TypeTags>::Info...>;
    };

    using AllTypes = TypeInfoHelper<AllTypeTags>::Types;


    template <typename Visitor>
    struct RVHelperAll {


    };

    template <typename Visitor, typename Fallback>
    struct RVHelperFallback {
        static_assert(std::invocable<Fallback>);


    };

    template <typename Visitor, typename RV = RVHelper<Visitor, >
    RV visitType(TypeID type, TypeTable *table, Visitor&& visitor, Fallback&& fallback) {


    }

    template <typename Visitor, typename Fallback, typename RV = RVHelper<Visitor, Fallback>::Type>
    RV visitType(TypeID type, TypeTable *table, Visitor&& visitor, Fallback&& fallback) {


    }
}
