from __future__ import annotations

from dataclasses import dataclass, field


class Type:
    def to_cpp(self) -> str:
        raise NotImplementedError


def _nullability(is_nullable: bool) -> str:
    return "NULLABLE" if is_nullable else "NONNULL"


@dataclass
class NamedType(Type):
    name: str

    def to_cpp(self) -> str:
        return self.name


@dataclass
class PointerType(Type):
    pointee: NamedType
    is_nullable: bool = False

    def to_cpp(self) -> str:
        return f"{self.pointee.to_cpp()} * {_nullability(self.is_nullable)}"


@dataclass
class ArrayType(Type):
    element_type: Type

    def to_cpp(self) -> str:
        return f"std::span<{self.element_type.to_cpp()}>"


@dataclass
class PointerUnionType(Type):
    types: list[NamedType]
    is_nullable: bool = False

    def to_cpp(self) -> str:
        modifier = _nullability(self.is_nullable)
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
    default_value: str | None = None
    access: AccessModifier = field(default_factory=AccessModifier)
    doc_comments: list[str] = field(default_factory=list)

    @property
    def cpp_default_value(self) -> str | None:
        if self.default_value == "nil":
            return "nullptr"
        return self.default_value

    @property
    def _capitalized_name(self) -> str:
        return self.name[0].upper() + self.name[1:]

    @property
    def getter_name(self) -> str:
        return f"get{self._capitalized_name}"

    @property
    def setter_name(self) -> str:
        return f"set{self._capitalized_name}"


@dataclass
class NodeDef:
    name: str
    parent_name: str | None = None
    is_leaf: bool = False
    fields: list[FieldDef] = field(default_factory=list)
    raw_code_blocks: list[str] = field(default_factory=list)
    doc_comments: list[str] = field(default_factory=list)


@dataclass
class DefinitionFile:
    top_raw_blocks: list[str] = field(default_factory=list)
    nodes: list[NodeDef] = field(default_factory=list)
