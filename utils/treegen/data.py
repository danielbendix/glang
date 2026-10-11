from __future__ import annotations

from dataclasses import dataclass, field
from enum import Enum, auto
from typing import List, Optional


class TypeKind(Enum):
    NAMED = auto()
    POINTER = auto()
    ARRAY = auto()
    POINTER_UNION = auto()


@dataclass
class Type:
    kind: TypeKind

    def to_cpp(self) -> str:
        raise NotImplementedError


@dataclass
class NamedType(Type):
    name: str

    def __init__(self, name: str):
        super().__init__(TypeKind.NAMED)
        self.name = name

    def to_cpp(self) -> str:
        return self.name


@dataclass
class PointerType(Type):
    pointee: Type
    is_nullable: bool = False

    def __init__(self, pointee: Type, is_nullable: bool = False):
        super().__init__(TypeKind.POINTER)
        self.pointee = pointee
        self.is_nullable = is_nullable

    def to_cpp(self) -> str:
        modifier = "NULLABLE" if self.is_nullable else "NONNULL"
        return f"{self.pointee.to_cpp()} * {modifier}"


@dataclass
class ArrayType(Type):
    element_type: Type

    def __init__(self, element_type: Type):
        super().__init__(TypeKind.ARRAY)
        self.element_type = element_type

    def to_cpp(self) -> str:
        return f"std::span<{self.element_type.to_cpp()}>"


@dataclass
class PointerUnionType(Type):
    types: List[NamedType]
    is_nullable: bool = False

    def __init__(self, types: List[NamedType], is_nullable: bool = False):
        super().__init__(TypeKind.POINTER_UNION)
        self.types = types
        self.is_nullable = is_nullable

    def to_cpp(self) -> str:
        modifier = "NULLABLE" if self.is_nullable else "NONNULL"
        inner = ", ".join(f"{t.to_cpp()} * {modifier}" for t in self.types)
        return f"llvm::PointerUnion<{inner}>"


@dataclass
class AccessModifier:
    has_get: bool = True
    has_set: bool = True


@dataclass
class FieldDef:
    name: str
    type: Type
    default_value: Optional[str] = None
    access: AccessModifier = field(default_factory=AccessModifier)
    doc_comments: List[str] = field(default_factory=list)

    @property
    def cpp_default_value(self) -> Optional[str]:
        if self.default_value is None:
            return None
        if self.default_value == "nil":
            return "nullptr"
        return self.default_value

    @property
    def getter_name(self) -> str:
        return f"get{self.name[0].upper() + self.name[1:]}"

    @property
    def setter_name(self) -> str:
        return f"set{self.name[0].upper() + self.name[1:]}"


@dataclass
class NodeDef:
    name: str
    parent_name: Optional[str] = None
    is_leaf: bool = False
    fields: List[FieldDef] = field(default_factory=list)
    raw_code_blocks: List[str] = field(default_factory=list)
    doc_comments: List[str] = field(default_factory=list)


@dataclass
class DefinitionFile:
    top_raw_blocks: List[str] = field(default_factory=list)
    nodes: List[NodeDef] = field(default_factory=list)
