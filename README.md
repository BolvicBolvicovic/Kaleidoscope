# Kaleidoscope

A Rust compiler and JIT runner for a Kaleidoscope-inspired language, built with [inkwell](https://github.com/TheDan64/inkwell) (LLVM).

## Overview

Kaleidoscope reads a `.kld` source file, parses it into an AST via `ast_builder`, lowers function definitions, `extern` declarations, and top-level expressions to LLVM IR via `codegen`, and executes anonymous top-level expressions (`__anon_expr*`) using LLVM's MCJIT execution engine.

## Usage

```bash
cargo run -- examples/sample.kld

```

Or run the compiled binary directly:

```bash
kaleidoscope <source-file>

```

## Example

Input (`examples/sample.kld`):

```kaleidoscope
def foo(x) x+5;
foo(4);
def bar(a b) a*b+2;
bar(3,4);
extern sin(a);
sin(π/2)*2;
1+2*3;

```

Output:

```text
= 9
= 14
= 2
= 7

```

## Project Structure

* `src/main.rs` — CLI entry point, AST parsing, LLVM module/JIT setup, and execution of top-level expressions (`f64` return values).
* `src/ast_builder.rs` — Lexer/parser and AST representation.
* `src/codegen.rs` — LLVM IR code generation.
* `examples/sample.kld` — Sample Kaleidoscope program.
