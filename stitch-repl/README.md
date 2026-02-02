# stitch-repl

An interactive REPL for the Stitch language.

## Building

```bash
cargo build -p stitch-repl
```

## Running

```bash
cargo run -p stitch-repl
```

## Usage

Enter Stitch code at the `>>>` prompt. Each line is parsed and, if valid, added to the current program. Invalid input shows an error and is discarded, leaving the program in its last valid state.

```
Stitch REPL v0.1.0
Type :help for commands, :quit to exit

>>> let x = 42;
>>> let y = x + 1;
>>> :ast
Ast {
    statements: [
        Let { name: "x", expression: IntLiteral { value: 42, ... } },
        Let { name: "y", expression: BinaryOp { ... } },
    ],
}
>>> :source
let x = 42;
let y = x + 1;
>>> :quit
Goodbye!
```

## Commands

| Command      | Description                        |
|--------------|------------------------------------|
| `:help`, `:h`  | Show available commands          |
| `:quit`, `:q`  | Exit the REPL                    |
| `:ast`         | Pretty-print the current AST     |
| `:source`      | Show accumulated source code     |
| `:clear`       | Clear the program buffer and AST |

## Keyboard Shortcuts

- **Ctrl-C**: Clear current line
- **Ctrl-D**: Exit the REPL
- **Up/Down arrows**: Navigate command history
