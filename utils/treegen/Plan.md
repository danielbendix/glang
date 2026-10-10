# Treegen

This is a utility to convert a definition into a C++ class hierarchy with LLVM RTTI.
This means that the RTTI is not manually managed, and visitors can be generated automatically.

## Syntax

Some notes about the syntax and sematics of treegen definitions.
`{{` and `}}` delimit C++ code. This means that what's inside these isn't validated and is just emitted in the final file.
`(TypeA | TypeB)*` is a pointer union. It should map to `llvm::PointerUnion<TypeA, TypeB>`
`[]` signifies an array. It should just map to a std::span.
Fields can have default values, by adding = after the type, but before the access modifier block.
`nil` as a default value maps to `nullptr`.
A pointer, signified by `*` is not optional by default.
A field is followed by a block with `get` and/or `set`, saying if there should be a getter and/or setter for a field.

Comments with two slashes `//` are considered local to the definition file, while comments with three slashes `///` are to be preserved in the output, with the three slashes preserved.
Preserved comments should retain their proximity to the construct they're tied to in the definition, e.g. a declaration or a field.

## Define and document grammar
Define and document the grammar in grammar.md

## Create data classes based on grammar
Create the data classes required in data.py

## Implement parser
Implement the parser in parser.py using Lark.

## Validate to output
Implement this in validate.py
Validate the input data, looking at all the nodes.
We want to ensure the following:
- No node derives from a leaf node.
- We have an enum value defined for every leaf node type, with siblings together in the enum ranges, allowing for every static `classof` function to be either an equality check or a single range check.

We should also have a well-structured tree, to allow us to later emit visitors for the entire tree or subtrees from specific nodes.

## Implement emission of tree
Implement this in emit.py
Emit the tree as the following:
- A namespace based on a namespace parameter, should allow valid C++ namespace names, as well as `::` between them to allow direct declaration of nested namespaces)
- Forward declaration of all nodes before actual declarations (brute force, but simple).
- Declarations of all nodes.

Each node should contain the following:
Its fields, as protected members.
A protected constructor.
Getters and setters for fields.
A leaf node should contain a create method like in AST.h, which takes an allocator and the arguments required to initialize.

### Conventions
If a pointer is marked as non-optional, we should add an annotation. I use the NONNULL and NULLABLE macros for this so I can support it in clang, and map it to nothing in other compilers. You can find examples of this in AST.h.

## Implement interface
Implement a command-line interface in main.py using Typer.
This should have options like output file and namespace.

## Add documentation
Add documentation about the program and context in README.md
