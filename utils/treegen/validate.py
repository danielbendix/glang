from __future__ import annotations

from dataclasses import dataclass, field

from data import (
    ArrayType,
    DefinitionFile,
    FieldDef,
    NamedType,
    NodeDef,
    PointerType,
    PointerUnionType,
    Type,
)

PRIMITIVE_TYPES = {
    "u8",
    "u16",
    "u32",
    "u64",
    "i8",
    "i16",
    "i32",
    "i64",
    "bool",
    "char",
    "void",
    "float",
    "double",
    "size_t",
    "int",
    "unsigned",
    "long",
    "short",
}


@dataclass(eq=False)
class ValidatedNode:
    def_: NodeDef
    parent: ValidatedNode | None = None
    children: list[ValidatedNode] = field(default_factory=list)
    # Leaves in this node's subtree, in Kind order. A leaf lists itself.
    leaf_descendants: list[ValidatedNode] = field(default_factory=list)

    @property
    def name(self) -> str:
        return self.def_.name

    @property
    def is_leaf(self) -> bool:
        return self.def_.is_leaf

    @property
    def fields(self) -> list[FieldDef]:
        return self.def_.fields

    @property
    def raw_code_blocks(self) -> list[str]:
        return self.def_.raw_code_blocks

    @property
    def doc_comments(self) -> list[str]:
        return self.def_.doc_comments

    @property
    def ancestors(self) -> list[ValidatedNode]:
        """Ancestors from the root down to this node's parent."""
        if self.parent is None:
            return []
        return self.parent.ancestors + [self.parent]

    @property
    def all_fields(self) -> list[FieldDef]:
        """All fields in inheritance order (root to this node)."""
        return [f for node in self.ancestors + [self] for f in node.fields]

    @property
    def constructor_fields(self) -> list[FieldDef]:
        """All fields, with defaulted fields moved to the end."""
        all_fields = self.all_fields
        return [f for f in all_fields if f.default_value is None] + [
            f for f in all_fields if f.default_value is not None
        ]

    @property
    def leaf_range(self) -> tuple[str, str] | None:
        """(first_leaf_name, last_leaf_name) of the subtree, or None if it has no leaves."""
        if not self.leaf_descendants:
            return None
        return (self.leaf_descendants[0].name, self.leaf_descendants[-1].name)


@dataclass
class ValidatedTree:
    root: ValidatedNode
    nodes: dict[str, ValidatedNode]
    # Depth-first order, so every subtree's leaves are contiguous. A leaf's
    # index in this list is its Kind value.
    leaf_nodes: list[ValidatedNode]
    top_raw_blocks: list[str]
    external_types: list[str]


def _pointee_names(t: Type) -> list[str]:
    if isinstance(t, PointerType):
        return [t.pointee.name]
    if isinstance(t, PointerUnionType):
        return [nt.name for nt in t.types]
    if isinstance(t, ArrayType):
        return _pointee_names(t.element_type)
    return []


def _by_value_node_name(t: Type, node_names: dict) -> str | None:
    """The node type that `t` holds by value, if any."""
    if isinstance(t, ArrayType):
        t = t.element_type
    if isinstance(t, NamedType) and t.name in node_names:
        return t.name
    return None


def _validate_fields(node: ValidatedNode, node_map: dict[str, ValidatedNode]):
    inherited = {
        f.name: ancestor.name for ancestor in node.ancestors for f in ancestor.fields
    }
    seen: set[str] = set()
    for f in node.fields:
        if f.name in seen:
            raise ValueError(f"{node.name}.{f.name}: duplicate field name")
        if f.name in inherited:
            raise ValueError(
                f"{node.name}.{f.name}: field is already defined in ancestor "
                f"'{inherited[f.name]}'"
            )
        seen.add(f.name)

        by_value = _by_value_node_name(f.type, node_map)
        if by_value is not None:
            raise ValueError(
                f"{node.name}.{f.name}: node type '{by_value}' cannot be used "
                f"by value; use '{by_value}*'"
            )


def _collect_leaves(node: ValidatedNode) -> list[ValidatedNode]:
    if node.is_leaf:
        node.leaf_descendants = [node]
    else:
        node.leaf_descendants = [
            leaf for child in node.children for leaf in _collect_leaves(child)
        ]
    return node.leaf_descendants


def _subtree_names(node: ValidatedNode) -> set[str]:
    names = {node.name}
    for child in node.children:
        names |= _subtree_names(child)
    return names


def validate_tree(df: DefinitionFile) -> ValidatedTree:
    if not df.nodes:
        raise ValueError("Definition file does not contain any nodes.")

    node_map: dict[str, ValidatedNode] = {}
    for node_def in df.nodes:
        if node_def.name in node_map:
            raise ValueError(f"Duplicate node name: '{node_def.name}'")
        node_map[node_def.name] = ValidatedNode(def_=node_def)

    roots: list[ValidatedNode] = []
    for node in node_map.values():
        pname = node.def_.parent_name
        if pname is None:
            roots.append(node)
            continue
        if pname not in node_map:
            raise ValueError(
                f"Node '{node.name}' inherits from unknown parent '{pname}'"
            )
        parent = node_map[pname]
        if parent.is_leaf:
            raise ValueError(
                f"Node '{node.name}' cannot derive from leaf node '{parent.name}'"
            )
        node.parent = parent
        parent.children.append(node)

    if len(roots) == 0:
        raise ValueError("Cycle detected: No root node found (all nodes have parents).")
    if len(roots) > 1:
        root_names = ", ".join(f"'{r.name}'" for r in roots)
        raise ValueError(f"Multiple root nodes found: {root_names}. Exactly one root is allowed.")
    root = roots[0]

    # Every node has at most one parent and there is one root, so the only way
    # to be unreachable from the root is to sit on (or below) a parent cycle.
    unreached = sorted(node_map.keys() - _subtree_names(root))
    if unreached:
        raise ValueError(
            f"Cycle detected: nodes not reachable from root '{root.name}': "
            + ", ".join(f"'{name}'" for name in unreached)
        )

    for node in node_map.values():
        _validate_fields(node, node_map)

    leaf_nodes = _collect_leaves(root)

    # Pointee types that are neither nodes nor primitives need forward declarations.
    external_types = {
        name
        for node_def in df.nodes
        for f in node_def.fields
        for name in _pointee_names(f.type)
        if name not in node_map and name not in PRIMITIVE_TYPES
    }

    return ValidatedTree(
        root=root,
        nodes=node_map,
        leaf_nodes=leaf_nodes,
        top_raw_blocks=df.top_raw_blocks,
        external_types=sorted(external_types),
    )
