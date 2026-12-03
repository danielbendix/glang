# Treegen Grammar

Treegen is a small declarative language for describing class hierarchies. From a definition it generates C++ classes with LLVM-style RTTI, allocator-based creation methods, getters, setters, and visitors.

The grammar that is actually parsed is the Lark grammar in `parser.py`. This file describes it; if the two disagree, `parser.py` is right.

## Lexical Grammar

```ebnf
RAW_CODE       ::= "{{" ANY_CHARACTERS* "}}"   (* Shortest match: ends at the first "}}" *)
DOC_COMMENT    ::= "///" [^\n]*
COMMENT        ::= "//" (?!/) [^\n]*           (* Ignored *)
WS             ::= [ \t\r\n]+                  (* Ignored *)

IDENTIFIER     ::= [a-zA-Z_][a-zA-Z0-9_]*
NUMBER         ::= [+-]? ( INTEGER | FLOAT )   (* e.g. 0, -1, 1.5, 1e9 *)
STRING         ::= '"' ( [^"\\] | "\\" ANY_CHARACTER )* '"'
```

## Syntactic Grammar

```ebnf
definition_file ::= ( top_level_item )*

top_level_item  ::= RAW_CODE
                  | node_declaration

node_declaration ::= ( DOC_COMMENT )*
                     [ "leaf" ] "node" IDENTIFIER [ ":" IDENTIFIER ] "{" ( node_item )* "}"

node_item       ::= RAW_CODE
                  | field_declaration

field_declaration ::= ( DOC_COMMENT )*
                      IDENTIFIER ":" type [ "=" default_value ] [ access_block ]

access_block    ::= "{" [ access_mod ( [ "," ] access_mod )* ] "}"

access_mod      ::= "get"
                  | "set"

type            ::= element_type
                  | array_type

array_type      ::= element_type "[" "]"

element_type    ::= pointer_union_type
                  | pointer_type
                  | named_type

named_type      ::= IDENTIFIER

pointer_type    ::= IDENTIFIER "*" [ "?" ]

pointer_union_type ::= "(" IDENTIFIER ( "|" IDENTIFIER )+ ")" "*" [ "?" ]

default_value   ::= IDENTIFIER                 (* Including nil, true, false *)
                  | NUMBER
                  | STRING
```

## Semantics

### Raw C++ Passthrough
Code delimited by `{{` and `}}` is not parsed or validated.
- **Top-level raw code:** Emitted near the top of the file, after the standard includes and before the namespace (e.g., `#include` directives).
- **Node-level raw code:** Emitted in the public section of the node's class (e.g., `friend class BasicBlock;`).

### Comments
- **`//`**: Comments local to the `.def` file, discarded during parsing.
- **`///`**: Doc comments, carried over to the output. A node's doc comments are emitted above its class. A field's are emitted above the field and above its getter and setter.

### Node Definitions
- **`node Name [ : Parent ] { ... }`**: Defines a non-leaf class. It has no `create()` method and no `Kind` value.
- **`leaf node Name [ : Parent ] { ... }`**: Defines a leaf class with a unique `Kind` enum value and a templated static `create(allocator, ...)` method.

The following rules are enforced:
- Node names are unique.
- Exactly one node has no parent. It is the root.
- Every other node's parent is defined in the file, is not a leaf, and leads back to the root (no cycles).
- Field names are unique within a node and do not repeat a name from an ancestor.

`Kind` values are assigned to leaves in depth-first order, with children visited in definition order, so the leaves under any node form a contiguous range.

### Types
- **`Type`**: A value of a non-node type, emitted as written. Used for primitives such as `u32` and for types brought in by raw code such as `TypeID`.
- **`Type*`**: Non-nullable pointer. Emitted as `Type * NONNULL`.
- **`Type*?`**: Nullable pointer. Emitted as `Type * NULLABLE`.
- **`(TypeA | TypeB)*`**: Pointer union. Emitted as `llvm::PointerUnion<TypeA * NONNULL, TypeB * NONNULL>`.
- **`(TypeA | TypeB)*?`**: Nullable pointer union. Emitted as `llvm::PointerUnion<TypeA * NULLABLE, TypeB * NULLABLE>`.
- **`T[]`**: Array of any of the above. Emitted as `std::span<T>`, e.g. `Value*[]` becomes `std::span<Value * NONNULL>`. Arrays of arrays are not supported.

Node types can only be held by pointer. Using a node type by value, as in `x: Value` or `x: Value[]`, is an error.

A pointee type that is neither a node nor a known primitive is treated as external and forward-declared as a class in the generated namespace.

### Defaults
- `nil` maps to `nullptr`.
- Any other value (e.g., `0`, `false`) is emitted as written.
- Fields with defaults are moved after fields without them in constructor and `create` parameter lists.

### Access Modifiers
- `{ get }`: Generates getter only.
- `{ set }`: Generates setter only.
- `{ get set }` / `{ get, set }`: Generates getter and setter.
- `{}`: No getter or setter generated (field remains protected).
- *Omitted*: Defaults to `{ get set }`.
