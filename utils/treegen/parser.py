from __future__ import annotations

from lark import Lark, Transformer

from data import (
    AccessModifier,
    ArrayType,
    DefinitionFile,
    FieldDef,
    NamedType,
    NodeDef,
    PointerType,
    PointerUnionType,
)

# This is the authoritative grammar. grammar.md describes it for readers.
GRAMMAR = r"""
start: item*

?item: raw_code
     | node_def

raw_code: RAW_CODE

node_def: doc_comments [LEAF] "node" CNAME [":" CNAME] "{" node_item* "}"

LEAF: "leaf"

doc_comments: DOC_COMMENT*

?node_item: raw_code
          | field_def

field_def: doc_comments CNAME ":" type ["=" default_value] [access_block]

access_block: "{" (ACCESS_MOD (","? ACCESS_MOD)*)? "}"

ACCESS_MOD: "get" | "set"

?type: array_type
     | element_type

array_type: element_type "[" "]"

?element_type: pointer_union_type
             | pointer_type
             | named_type

pointer_union_type: "(" CNAME ("|" CNAME)+ ")" "*" [QUESTION]
pointer_type: CNAME "*" [QUESTION]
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
        return DefinitionFile(
            top_raw_blocks=[item for item in items if isinstance(item, str)],
            nodes=[item for item in items if isinstance(item, NodeDef)],
        )

    def raw_code(self, tokens) -> str:
        # Strip the {{ and }} delimiters.
        return str(tokens[0])[2:-2].strip("\n")

    def doc_comments(self, tokens) -> list[str]:
        return [str(tok).strip() for tok in tokens]

    def named_type(self, tokens) -> NamedType:
        return NamedType(str(tokens[0]))

    def pointer_type(self, tokens) -> PointerType:
        name, question = tokens
        return PointerType(NamedType(str(name)), is_nullable=question is not None)

    def array_type(self, children) -> ArrayType:
        return ArrayType(children[0])

    def pointer_union_type(self, tokens) -> PointerUnionType:
        *names, question = tokens
        return PointerUnionType(
            [NamedType(str(name)) for name in names],
            is_nullable=question is not None,
        )

    def default_value(self, tokens) -> str:
        return str(tokens[0])

    def access_block(self, tokens) -> AccessModifier:
        return AccessModifier(has_get="get" in tokens, has_set="set" in tokens)

    def field_def(self, children) -> FieldDef:
        doc_comments, name, field_type, default_value, access = children
        return FieldDef(
            name=str(name),
            type=field_type,
            default_value=default_value,
            # An omitted access block means { get set }.
            access=access or AccessModifier(),
            doc_comments=doc_comments,
        )

    def node_def(self, children) -> NodeDef:
        doc_comments, leaf, name, parent_name, *items = children
        return NodeDef(
            name=str(name),
            parent_name=str(parent_name) if parent_name is not None else None,
            is_leaf=leaf is not None,
            fields=[item for item in items if isinstance(item, FieldDef)],
            raw_code_blocks=[item for item in items if isinstance(item, str)],
            doc_comments=doc_comments,
        )


_PARSER = Lark(GRAMMAR, parser="lalr")


def parse_definition(source_code: str) -> DefinitionFile:
    return TreegenTransformer().transform(_PARSER.parse(source_code))
