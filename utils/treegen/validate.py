from __future__ import annotations

from dataclasses import dataclass, field
from typing import Dict, List, Optional, Set, Tuple

from data import (
    ArrayType,
    DefinitionFile,
    FieldDef,
    NamedType,
    NodeDef,
    PointerType,
    PointerUnionType,
    Type,
    TypeKind,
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


@dataclass
class ValidatedNode:
    def_: NodeDef
    parent: Optional[ValidatedNode] = None
    children: List[ValidatedNode] = field(default_factory=list)
    leaf_descendants: List[ValidatedNode] = field(default_factory=list)

    @property
    def name(self) -> str:
        return self.def_.name

    @property
    def is_leaf(self) -> bool:
        return self.def_.is_leaf

    @property
    def fields(self) -> List[FieldDef]:
        return self.def_.fields

    @property
    def raw_code_blocks(self) -> List[str]:
        return self.def_.raw_code_blocks

    @property
    def doc_comments(self) -> List[str]:
        return self.def_.doc_comments


@dataclass
class ValidatedTree:
    root: ValidatedNode
    nodes: Dict[str, ValidatedNode]
    leaf_nodes: List[ValidatedNode]
    enum_values: Dict[str, int]
    top_raw_blocks: List[str]
    external_types: List[str]

    def get_ancestors(self, node: ValidatedNode) -> List[ValidatedNode]:
        """Returns list of ancestors from root down to node's direct parent."""
        ancestors = []
        curr = node.parent
        while curr is not None:
            ancestors.append(curr)
            curr = curr.parent
        ancestors.reverse()
        return ancestors

    def get_all_fields(self, node: ValidatedNode) -> List[FieldDef]:
        """Returns all fields in inheritance order (root to node)."""
        fields = []
        for ancestor in self.get_ancestors(node):
            fields.extend(ancestor.fields)
        fields.extend(node.fields)
        return fields

    def get_constructor_fields(self, node: ValidatedNode) -> List[FieldDef]:
        """Returns all fields sorted: non-defaulted first, defaulted second."""
        all_fields = self.get_all_fields(node)
        non_default = [f for f in all_fields if f.default_value is None]
        with_default = [f for f in all_fields if f.default_value is not None]
        return non_default + with_default

    def get_leaf_range(self, node: ValidatedNode) -> Optional[Tuple[str, str]]:
        """Returns (first_leaf_name, last_leaf_name) for node, or None if no leaves."""
        if node.is_leaf:
            return (node.name, node.name)
        if not node.leaf_descendants:
            return None
        return (node.leaf_descendants[0].name, node.leaf_descendants[-1].name)


def validate_tree(df: DefinitionFile) -> ValidatedTree:
    if not df.nodes:
        raise ValueError("Definition file does not contain any nodes.")

    # 1. Check duplicate names
    node_map: Dict[str, ValidatedNode] = {}
    for node in df.nodes:
        if node.name in node_map:
            raise ValueError(f"Duplicate node name: '{node.name}'")
        node_map[node.name] = ValidatedNode(def_=node)

    # 2. Wire parent-child relationships and check parent validity
    roots: List[ValidatedNode] = []
    for node in node_map.values():
        pname = node.def_.parent_name
        if pname is None:
            roots.append(node)
        else:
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

    # 3. Verify no cycles by reachable count
    visited: Set[str] = set()

    def check_cycles(curr: ValidatedNode):
        if curr.name in visited:
            raise ValueError(f"Cycle detected involving node '{curr.name}'")
        visited.add(curr.name)
        for child in curr.children:
            check_cycles(child)

    check_cycles(root)
    if len(visited) != len(node_map):
        unreached = set(node_map.keys()) - visited
        raise ValueError(f"Disconnected nodes found: {', '.join(unreached)}")

    # 4. Leaf ordering via depth-first traversal to ensure contiguous enum ranges
    leaf_nodes: List[ValidatedNode] = []

    def collect_leaves(curr: ValidatedNode) -> List[ValidatedNode]:
        if curr.is_leaf:
            leaf_nodes.append(curr)
            curr.leaf_descendants = [curr]
            return [curr]

        leaves: List[ValidatedNode] = []
        for child in curr.children:
            leaves.extend(collect_leaves(child))
        curr.leaf_descendants = leaves
        return leaves

    collect_leaves(root)

    enum_values: Dict[str, int] = {
        leaf.name: idx for idx, leaf in enumerate(leaf_nodes)
    }

    # 5. Collect external types referenced in pointers
    external_types_set: Set[str] = set()

    def inspect_type(t: Type):
        if t.kind == TypeKind.POINTER:
            pt = t  # type: PointerType
            if isinstance(pt.pointee, NamedType):
                name = pt.pointee.name
                if name not in node_map and name not in PRIMITIVE_TYPES:
                    external_types_set.add(name)
        elif t.kind == TypeKind.POINTER_UNION:
            put = t  # type: PointerUnionType
            for nt in put.types:
                if nt.name not in node_map and nt.name not in PRIMITIVE_TYPES:
                    external_types_set.add(nt.name)
        elif t.kind == TypeKind.ARRAY:
            at = t  # type: ArrayType
            inspect_type(at.element_type)

    for node in df.nodes:
        for f in node.fields:
            inspect_type(f.type)

    return ValidatedTree(
        root=root,
        nodes=node_map,
        leaf_nodes=leaf_nodes,
        enum_values=enum_values,
        top_raw_blocks=df.top_raw_blocks,
        external_types=sorted(list(external_types_set)),
    )
