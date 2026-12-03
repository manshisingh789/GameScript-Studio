# LumenScript Studio User Manual

LumenScript Studio is an editor and learning environment for writing,
compiling, and exploring LumenScript game scripts. This manual covers setup,
the GUI workflow, basic language syntax, and the current feature boundaries.

## 1. Requirements and launch

Install [Haskell Stack](https://docs.haskellstack.org/en/stable/install_and_upgrade/).
Open a terminal in the `lumenscript-studio` project directory, then build and
launch the GUI:

```text
stack build
stack exec lumenscript-studio-exe -- --gui
```

The GUI opens with a small starter script in the editor. The project also
includes sample scripts in `demos\`, including `api_integration.lum`,
`platformer.lum`, `enemy_ai.lum`, and `dialogue_tree.lum`.

To compile a script file from the terminal instead of opening the GUI:

```text
stack run lumenscript-studio-exe -- demos\api_integration.lum
```

The command-line mode reports compilation errors or prints the compiled
program; it does not provide the GUI's interactive execution controls.

## 2. Write a first script

Enter this example in the editor:

```lumenscript
let score = 0

on key_press SPACE: {
    if score < 100: {
        score = score + 10
        print("Score increased!")
    }
}
```

This declares a mutable variable and registers a handler for the Space key.
When the program is compiled, press Space while the GUI is active to trigger
the handler.

## 3. Compile and inspect a program

1. Edit the source in the **Editor** text area.
2. Select **Compile**.
3. Read the status message and inspect the diagnostics and output panels.
4. If compilation succeeds, use the execution controls or press keys handled
   by the script.

The editor analyzes the source through lexing, parsing, semantic analysis, and
bytecode generation. The interface provides panels for compilation
statistics, errors, tokens, the AST, bytecode, VM stack trace, simulation,
state-machine information, and source-to-pipeline links. Selecting a source
location can highlight corresponding pipeline items in the link panel.

The Error panel indicates which compilation stage succeeded or failed and
shows error details when available. Parse or semantic errors prevent bytecode
from being produced. Correct the source and compile again.

## 4. Execute and debug

After a successful compile, execution starts paused at instruction pointer
`0`.

| Control | What it does |
| --- | --- |
| **Step** | Executes one VM instruction and remains paused. |
| **Run** | Executes continuously until paused or the program reaches its end. |
| **Pause** | Stops continuous execution without resetting the current VM state. |
| **Reset** | Restores the initial execution and simulation state for the compiled program. |

Keyboard handlers are triggered by pressing their registered key while the
GUI is active. The simulation panel shows world changes, and the API explorer
can display live values for supported properties.

## 5. Use the Engine API Explorer

The **Engine API Explorer** lists available objects, properties, methods, and
global functions. Use its search field to filter the catalog. Select a member
to insert its name or a call template at the editor caret. Property rows can
show live values after a program has been compiled and its simulation state
has been initialized.

The available API and each member's behavior are documented in the
[Engine API reference](api_documentation.md). For example:

```lumenscript
let distance = player.distance
player.jump()
print("Jumped!")
```

The built-in **Language Manual** view provides navigable sections on syntax,
events, functions, API members, examples, limitations, and troubleshooting.
Use **Language Manual** to open it and **Editor** to return to the work area.

## 6. Language basics

### Variables and values

Use `let` for a variable that can be reassigned and `const` for an immutable
binding:

```lumenscript
let health = 100
health = health - 10
const maxHealth = 100
```

The language supports integer, string, and boolean values:

```lumenscript
let lives = 3
let message = "Ready!"
let isAlive = true
```

Strings use double quotes. The lexer supports escaped quotes, backslashes,
newlines, and tabs.

### Expressions and conditionals

Supported arithmetic operators are `+`, `-`, `*`, `/`, and `%`. Comparisons
include `==`, `!=`, `<`, `>`, `<=`, and `>=`. Unary `-` and `!` are available.
Use parentheses to make expression grouping explicit.

Conditional blocks use braces and a colon:

```lumenscript
if health > 0: {
    print("Still alive")
} else: {
    print("Game over")
}
```

Statements can be separated by newlines or semicolons. Use `#` for a
single-line comment:

```lumenscript
# Starting health
let health = 100
```

### Keyboard events

Use `on key_press` to register a keyboard handler:

```lumenscript
on key_press SPACE: {
    player.jump()
}
```

Multiple keyboard handlers can be declared in one script. A handler runs when
its matching key is pressed in the active GUI.

## 7. Current limitations

The following are not supported by the current language/compiler workflow:

- Logical `&&` and `||` operators.
- `elif` branches.
- Arrays and array operations.
- Assignments to object members, such as `player.distance = 5`.
- Collision, update, and interact event handlers; current runtime event
  handling is for key presses.

Some unsupported keywords or constructs may appear in older examples or
internal code. Their presence does not mean they are supported by the current
compiler. Use the [Engine API reference](api_documentation.md) for the actual
host API.

## 8. Troubleshooting

| Problem | What to check |
| --- | --- |
| A parse error appears | Check statement syntax, required `=`, colons, parentheses, and matching braces. |
| A semantic error appears | Confirm variables are declared before use, `const` bindings are not reassigned, and API members and argument types are valid. |
| No bytecode is shown | Bytecode is only available after parsing and semantic analysis succeed. |
| Step or Run says to compile first | Select **Compile** and resolve any errors before using execution controls. |
| A key press has no effect | Confirm the handler uses `on key_press`, that the registered key matches the key you pressed, and that compilation succeeded. |
| Stack reports `JUMP` is not in scope in `Bytecode/Instruction.hs` | This is a build issue in the current project checkout, not a script error. See the [test report](test_cases_and_test_reports.md#latest-test-report). |

The editor retains typed source across a page refresh only while the GUI server
process is running. Keep a separate copy of important scripts; the GUI does
not currently provide file open/save controls.

## Related documentation

- [Engine API reference](api_documentation.md)
- [Test cases and test reports](test_cases_and_test_reports.md)
