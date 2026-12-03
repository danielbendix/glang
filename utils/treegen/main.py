from __future__ import annotations

import sys
from pathlib import Path

import typer
from lark.exceptions import LarkError

from emit import emit_code
from parser import parse_definition
from validate import validate_tree

app = typer.Typer(
    name="treegen",
    help="Generate C++ class hierarchies with LLVM RTTI from declarative definition files.",
    add_completion=False,
)


@app.command()
def main(
    input_file: Path = typer.Argument(
        ...,
        help="Path to the tree definition file (.def).",
        exists=True,
        file_okay=True,
        dir_okay=False,
        readable=True,
    ),
    output: Path | None = typer.Option(
        None,
        "--output",
        "-o",
        help="Path to the output C++ header file. If not provided, prints to stdout.",
    ),
    namespace: str = typer.Option(
        "GIR",
        "--namespace",
        "-n",
        help="C++ namespace to wrap the generated class hierarchy in.",
    ),
):
    try:
        content = input_file.read_text(encoding="utf-8")
        df = parse_definition(content)
        tree = validate_tree(df)
        cpp_code = emit_code(tree, namespace=namespace)

        if output:
            output.parent.mkdir(parents=True, exist_ok=True)
            output.write_text(cpp_code, encoding="utf-8")
        else:
            sys.stdout.write(cpp_code)
    except (ValueError, LarkError, OSError) as e:
        typer.secho(f"Error: {e}", fg=typer.colors.RED, err=True)
        raise typer.Exit(code=1)


if __name__ == "__main__":
    app()
