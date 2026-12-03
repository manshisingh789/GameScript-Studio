# LumenScript Studio Test Cases and Test Reports

This document inventories the automated test coverage currently present in
the project, gives stable case IDs for the engine API tests, and records the
latest test execution result. The test cases are specifications, not a claim
that they passed; see the [latest test report](#latest-test-report).

## Engine API test cases

The API catalog tests are in
[`ApiCatalogSpec.hs`](../lumenscript-studio/test/ApiCatalogSpec.hs), compiler
cross-checks in
[`ApiCatalogCompilerSpec.hs`](../lumenscript-studio/test/ApiCatalogCompilerSpec.hs),
and runtime integration tests in
[`ApiIntegrationSpec.hs`](../lumenscript-studio/test/ApiIntegrationSpec.hs).

| ID | Scenario / procedure | Expected result |
| --- | --- | --- |
| API-CAT-01 | Compare every catalog member with the declarations in `HostBindings`. | The catalog contains all declared members and no undeclared members. |
| API-CAT-02 | Inspect the catalog object groups. | Groups are `player`, `enemy`, `npc`, and global functions. |
| API-CAT-03 | Read every property from an initialized grid world. | Each catalog property resolves to a world value. |
| API-CAT-04 | Read initial `player.distance` and `player.level`; request a live value for a method. | Values are `"0"` and `"1"` respectively; methods have no live property value. |
| API-CAT-05 | Check descriptions and rendered signatures for every member. | No member uses placeholder documentation; signatures match the language API. |
| API-CAT-06 | Request editor insertion text for each member. | Properties insert as member access; methods/functions insert valid call-shaped text with typed placeholders. |
| API-CAT-07 | Search by member/object name using mixed case, whitespace, and an unknown query. | Search is case-insensitive, trims surrounding whitespace, returns the full catalog for a blank query, and returns no matches for an unknown query. |
| API-CAT-08 | Request completion for `player.`, `player.ju`, `npc.s`, and an unknown object. | Only matching members are returned; an unknown object returns no candidates. |
| API-CAT-09 | Request bare-word completion for object and global-function prefixes, including text after other source characters. | Matching object names and global functions are offered; an empty input gives no candidates. |
| API-CAT-10 | Request completion details for `player.ju`. | The candidate detail is the full `player.jump() -> void` signature. |
| API-CAT-11 | Check catalog object names for duplicates. | Object names are unique. |
| API-CMP-01 | Compile a valid event-handler script containing each catalog member. | Every listed property, method, and global function is accepted by the compiler. |
| API-CMP-02 | Compile a call to an undeclared member such as `player.say("x")`. | Semantic analysis rejects the call. |
| API-INT-01 | Compile `demos/api_integration.lum`. | Compilation succeeds and produces six event handlers. |
| API-INT-02 | Trigger the script's `j` and `d` handlers and inspect variables, distance, and log. | Jump updates progress/distance and logs the print; dash adds two distance without changing jumps or level. |
| API-INT-03 | Trigger the `j` handler three times. | Distance is `3` and player level is `2`. |
| API-INT-04 | Trigger the `g` handler. | The global `jump()` increments player distance by `1`. |
| API-INT-05 | Trigger the `e`, `a`, and `n` handlers. | Enemy patrol position changes, attack is logged, and the NPC's last line is set. |

## Broader automated coverage

The main test executable is registered in
[`Spec.hs`](../lumenscript-studio/test/Spec.hs). Its imported specs cover:

| Area | Coverage represented by the existing tests |
| --- | --- |
| Lexer (`LexerSpec`) | Numbers, identifiers, strings, operators, symbols, whitespace/comments, malformed input, edge cases, and golden token streams. |
| Demo scripts (`DemoSpec`) | Tokenization of the full demo script. |
| Parser (`ParserSpec`) | Expression parsing and program/statement parsing. |
| Semantic analysis (`SemanticSpec`) | Valid programs, scope resolution, host members/functions, type checking, and aggregated errors. |
| Bytecode (`BytecodeSpec`) | Declarations, assignments, expressions, calls, conditional labels, and event-handler separation. A test explicitly records that member assignments currently generate no instructions. |
| Compiler (`CompilerSpec`, `CompilerStagesSpec`) | End-to-end compilation, parse/semantic failures, intermediate stage outputs, and agreement between `compile` and `compileStages`. |
| Virtual machine (`VMSpec`) | Branch/label resolution, calls, and runtime error handling. |
| Simulation (`GridWorldSpec`, `SimStateSpec`) | World initialization, player/enemy/NPC operations and properties, event dispatch, and queued events. |
| Execution worker (`ExecutionWorkerSpec`) | Step, continuous run, pause, and reset controls. |
| GUI presentation (`GUIPanelSpec`) | Panel formatting, empty-state placeholders, compiled-program display, and stack-trace formatting. |
| Compilation statistics (`CompilationStatsSpec`) | Metrics available for successful compilation and partial metrics following syntax or semantic failures. |
| API integration (`ApiIntegrationSpec`) | Compilation and execution of the example host API script, including event-driven state changes. |
| Language manual (`LanguageManualSpec`) | The built-in documentation/manual content. |

The Cabal test component also declares
[`Linkbuildspec.hs`](../lumenscript-studio/test/Linkbuildspec.hs),
[`SourceLinkSpec.hs`](../lumenscript-studio/test/SourceLinkSpec.hs),
[`ErrorReportSpec.hs`](../lumenscript-studio/test/ErrorReportSpec.hs),
[`ApiCatalogSpec.hs`](../lumenscript-studio/test/ApiCatalogSpec.hs), and
[`ApiCatalogCompilerSpec.hs`](../lumenscript-studio/test/ApiCatalogCompilerSpec.hs).
They are not currently imported by `Spec.hs`, so their cases are not included
in the `stack test` runner until they are added to its Hspec tree.

## Suggested regression sequence

Run commands from the `lumenscript-studio` package directory:

```text
stack build
stack test
```

After a successful suite run, run the API integration demo manually if a
visible end-to-end smoke check is needed:

```text
stack run lumenscript-studio-exe -- demos/api_integration.lum
```

## Latest Test Report

### Run summary

| Item | Result |
| --- | --- |
| Run date | 2026-12-03 |
| Environment | Windows; Stack build selected GHC 9.6.6 |
| Command | `stack test` from `lumenscript-studio` |
| Build result | **Failed** |
| Test execution | **Blocked: Hspec tests did not start** |
| Pass / fail counts | Not available; the test executable was not built |

### Failure details

The build stops while compiling
[`Bytecode/Instruction.hs`](../lumenscript-studio/src/Bytecode/Instruction.hs):

```text
src/Bytecode/Instruction.hs:36:9:
  Not in scope: data constructor `JUMP'
```

`Instr` declares `JUMP_IF_FALSE`, `LABEL`, and other instruction
constructors, but no `JUMP` constructor. The `NFData` instance nevertheless
matches `JUMP label`. This compile-time error prevents Stack from building the
library and test executable; no Hspec test cases ran in this attempt.

### Test-runner coverage note

`Spec.hs` imports `ApiIntegrationSpec`, so that API integration spec is part of
the main test tree. However, the Cabal component also lists
`ApiCatalogSpec`, `ApiCatalogCompilerSpec`, `LinkBuildSpec`, `SourceLinkSpec`,
and `ErrorReportSpec` without importing them into `Spec.hs`. Those declared
specs are therefore not executed by `stack test` as currently wired.

### Conclusion and follow-up

This run does not establish a passing or failing result for individual test
cases. First resolve the `Instr`/`NFData` constructor mismatch, then rerun
`stack test` from the package directory and update this report with the actual
Hspec totals. If the five declared-but-unimported specs are intended to be part
of the regular suite, add them to the Hspec tree and rerun the suite.

See the [engine API documentation](api_documentation.md) for the host
scripting contract.
