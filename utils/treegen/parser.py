from __future__ import annotations

import re
from typing import List, Optional

import lark
from lark import Lark, Token, Transformer

from data import (
    AccessModifier,
    ArrayType,
    DefinitionFile,
    FieldDef,
    NamedType,
    NodeDef,
    PointerType,
    PointerUnionType,
    Type,
)

GRAMMAR = r"""
start: item*

item: raw_code
    | node_def

raw_code: RAW_CODE

node_def: doc_comments [LEAF] NODE CNAME [":" CNAME] "{" node_item* "}"

LEAF: "leaf"
NODE: "node"

doc_comments: DOC_COMMENT*

node_item: raw_code
         | field_def

field_def: doc_comments CNAME ":" type ["=" default_value] [access_block]

access_block: "{" [access_mod_list] "}"
access_mod_list: (ACCESS_MOD | COMMA)+

ACCESS_MOD: "get" | "set"
COMMA: ","

type: pointer_union_type
    | pointer_type
    | array_type
    | named_type

pointer_union_type: "(" CNAME ("|" CNAME)+ ")" "*" [QUESTION]
pointer_type: CNAME "*" [QUESTION]
array_type: CNAME "[" "]"
named_type: CNAME

QUESTION: "?"

default_value: CNAME | SIGNED_NUMBER | ESCAPED_STRING

RAW_CODE: /\{\{[\s\S]*?\}\}/
DOC_COMMENT: /\/\/\/[^\n]*/
COMMENT: /\/\/(?!\/)[^\n]*/

%import common.CNAME
%import common.SIGNED_NUMBER
%import common.ESCAPED_STRING
%import common.WS
%ignore WS
%ignore COMMENT
"""


class TreegenTransformer(Transformer):
    def start(self, items) -> DefinitionFile:
        top_raw_blocks: List[str] = []
        nodes: List[NodeDef] = []
        for item in items:
            if isinstance(item, str):
                top_raw_blocks.append(item)
            elif isinstance(item, NodeDef):
                nodes.append(item)
        return DefinitionFile(top_raw_blocks=top_raw_blocks, nodes=nodes)

    def item(self, children):
        return children[0]

    def raw_code(self, tokens) -> str:
        text = str(tokens[0])
        # Strip {{ and }}
        if text.startswith("{{") and text.endswith("}}"):
            text = text[2:-2]
        return text.strip("\n")

    def doc_comments(self, tokens) -> List[str]:
        # Return list of doc comment lines as string
        return [str(tok).strip() for tok in tokens]

    def named_type(self, tokens) -> NamedType:
        return NamedType(name=str(tokens[0]))

    def pointer_type(self, tokens) -> PointerType:
        name = str(tokens[0])
        is_nullable = len(tokens) > 1 and tokens[1] is not None
        return PointerType(pointee=NamedType(name), is_nullable=is_nullable)

    def array_type(self, tokens) -> ArrayType:
        name = str(tokens[0])
        return ArrayType(element_type=NamedType(name))

    def pointer_union_type(self, tokens) -> PointerUnionType:
        names = []
        is_nullable = False
        for tok in tokens:
            if tok is None:
                continue
            if isinstance(tok, Token) and tok.type == "QUESTION":
                is_nullable = True
            elif isinstance(tok, Token) and tok.type == "CNAME":
                names.append(NamedType(str(tok)))
        return PointerUnionType(types=names, is_nullable=is_nullable)

    def type(self, children) -> Type:
        return children[0]

    def default_value(self, tokens) -> str:
        return str(tokens[0])

    def access_block(self, children) -> AccessModifier:
        if not children or children[0] is None:
            return AccessModifier(has_get=False, has_set=False)
        mods = children[0]
        return AccessModifier(has_get="get" in mods, has_set="set" in mods)

    def access_mod_list(self, tokens) -> List[str]:
        return [str(tok) for tok in tokens if str(tok) in ("get", "set")]

    def field_def(self, children) -> FieldDef:
        doc_comments = children[0]
        name = str(children[1])
        field_type = children[2]
        default_val = str(children[3]) if children[3] is not None else None
        access_mod = children[4] if len(children) > 4 and children[4] is not None else None

        if access_mod is None:
            # Default when access block omitted: { get set }
            access_mod = AccessModifier(has_get=True, has_set=True)

        return FieldDef(
            name=name,
            type=field_type,
            default_value=default_val,
            access=access_mod,
            doc_comments=doc_comments,
        )

    def node_item(self, children):
        return children[0]

    def node_def(self, children) -> NodeDef:
        doc_comments = children[0]
        is_leaf = children[1] is not None
        node_name = str(children[3])
        parent_name = str(children[4]) if children[4] is not None else None

        fields: List[FieldDef] = []
        raw_code_blocks: List[str] = []

        for item in children[5:]:
            if isinstance(item, FieldDef):
                fields.append(item)
            elif isinstance(item, str):
                raw_code_blocks.append(item)

        return NodeDef(
            name=node_name,
            parent_name=parent_name,
            is_leaf=is_leaf,
            fields=fields,
            raw_code_blocks=raw_code_blocks,
            doc_comments=doc_comments,
        )


def parse_definition(source_code: str) -> DefinitionFile:
    parser = Lark(GRAMMAR, parser="lalr")
    tree = parser.parse(source_code)
    transformer = TreegenTransformer()
    return transformer.transform(tree)


def parse_file(file_path: str) -> DefinitionFile:
    with open(file_path, "r", encoding="utf-8") as f:
        content = f.read()
    return parse_definition(content)
