# Treegen Grammar

Treegen defines a declarative domain-specific language (DSL) for describing class hierarchies with LLVM-style RTTI, allocator-based creation methods, getters, setters, and automated visitors.

## Lexical Grammar

```ebnf
RAW_CODE       ::= "{{" ANY_CHARACTERS* "}}"
DOC_COMMENT    ::= "///" [^\n]*
COMMENT        ::= "//" (?!/) [^\n]*       (* Ignored *)
WS             ::= [ \t\r\n]+              (* Ignored *)

IDENTIFIER     ::= [a-zA-Z_][a-zA-Z0-9_]*
NUMBER         ::= [+-]? [0-9]+
STRING         ::= '"' [^"\\]* '"'
```

## Syntactic Grammar

```ebnf
definition_file ::= ( top_level_item )*

top_level_item  ::= raw_code
                  | node_declaration

raw_code        ::= "{{" C_PLUS_PLUS_CODE "}}"

node_declaration ::= [ doc_comment_list ]
                     [ "leaf" ] "node" IDENTIFIER [ ":" IDENTIFIER ] "{" ( node_item )* "}"

node_item       ::= raw_code
                  | field_declaration

field_declaration ::= [ doc_comment_list ]
                      IDENTIFIER ":" type [ "=" default_value ] [ access_block ]

access_block    ::= "{" [ access_mod ( [","] access_mod )* ] "}"

access_mod      ::= "get"
                  | "set"

type            ::= pointer_union_type
                  | pointer_type
                  | array_type
                  | named_type

named_type      ::= IDENTIFIER

pointer_type    ::= IDENTIFIER "*" [ "?" ]

array_type      ::= IDENTIFIER "[]"

pointer_union_type ::= "(" IDENTIFIER ( "|" IDENTIFIER )+ ")" "*" [ "?" ]

default_value   ::= "nil"
                  | "true"
                  | "false"
                  | NUMBER
                  | STRING
                  | IDENTIFIER

doc_comment_list ::= ( DOC_COMMENT )+
```

## Semantics

### Raw C++ Passthrough
Code delimited by `{{` and `}}` is not parsed or validated.
- **Top-level raw code:** Emitted at the file header (e.g., `#include` directives).
- **Node-level raw code:** Emitted inside the node's class definition (e.g., `friend class BasicBlock;`).

### Comments
- **`//`**: Internal comments in the `.def` file, stripped during parsing.
- **`///`**: Doc comments, preserved and emitted directly above the corresponding C++ declarations.

### Node Definitions
- **`node Name [ : Parent ] { ... }`**: Defines a non-leaf class. Non-leaf classes cannot be directly instantiated via `create()`.
- **`leaf node Name [ : Parent ] { ... }`**: Defines a leaf class with a unique `Kind` enum value and a templated static `create(allocator, ...)` method. No node may derive from a leaf node.

### Types and Pointer Annotations
- **`Type*`**: Non-nullable pointer. Formatted as `Type * NONNULL`.
- **`Type*?`**: Nullable pointer. Formatted as `Type * NULLABLE`.
- **`Type[]`**: Dynamic span. Formatted as `std::span<Type>`.
- **`(TypeA | TypeB)*`**: Pointer union. Formatted as `llvm::PointerUnion<TypeA * NONNULL, TypeB * NONNULL>`.
- **`(TypeA | TypeB)*?`**: Nullable pointer union. Formatted as `llvm::PointerUnion<TypeA * NULLABLE, TypeB * NULLABLE>`.

### Defaults
- `nil` maps to `nullptr`.
- Primitive values (e.g., `0`, `false`) are preserved as-is.

### Access Modifiers
- `{ get }`: Generates getter only.
- `{ set }`: Generates setter only.
- `{ get set }` / `{ get, set }`: Generates getter and setter.
- `{}`: No getter or setter generated (field remains protected).
- *Omitted*: Defaults to `{ get set }`.
