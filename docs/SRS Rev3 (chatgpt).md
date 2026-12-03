LUMENSCRIPT STUDIO  |  SRS  |  Revision 3.0 

_GROUP 10  /  PROJECT DOCUMENTATION_ 

# Software Requirements Specification 

## **LumenScript Studio** 

A Haskell-Based Educational Platform for Compiler Design, Virtual Machine Execution, and Game Scripting 

Revision 3.0 | Final project documentation draft 1 December 2026 

Prepared by 

Aurabhri Sharma Manshi Singh 

Arpita Swain 

LumenScript Studio Project Team 

### **Revision history** 

|Date|Revision|Description|
|---|---|---|
|15 July 2026|1.0|Initial combined SRS and SDS|
|17 July 2026|2.0|SRS and structural updates|
|1 August 2026|2.1|Demo grammar update|
|1 December 2026|3.0|Separate as-built<br>documentation; Tier S and A<br>incorporated|



Group 10  •  1 

LUMENSCRIPT STUDIO  |  SRS  |  Revision 3.0 

## **Contents** 

1. Introduction 

2. General Description 

3. Specific Requirements — Core language and compilation 

3. Specific Requirements — Execution and learning features 

3. Specific Requirements — Quality and acceptance 

4. References 

Basis: combined SRS/SDS revision 2.1; Week 14–15 sprint plan; project implementation discussions and team completion statement. Revision 3.0 is proposed, not an approval record. 

Group 10  •  2 

LUMENSCRIPT STUDIO  |  SRS  |  Revision 3.0 

## **1. Introduction** 

### **1.1 Purpose** 

LumenScript Studio is an educational compiler and runtime environment that connects compiler-design theory with game scripting. This specification defines the functional and non-functional requirements of the completed project for developers, testers, faculty evaluators and learners. Requirements use “shall” to define expected behaviour; they do not constitute a test report. 

### **1.2 Scope** 

The product supports authoring LumenScript programs, tokenisation, parsing into an abstract syntax tree, semantic validation, stack-based bytecode generation and execution in a minimal 2D simulation. Its educational interface includes synchronized pipeline highlighting, interactive AST inspection, stage-aware diagnostics, execution controls, a native engine API explorer, an in-app language manual, compilation statistics and dialogue/enemy state visualization. Platformer Logic, Enemy AI and Dialogue Tree are the three demonstration scenarios. 

The project excludes a production-grade game engine, multiplayer/networked script execution, other source languages, advanced optimization and JIT compilation. User-defined functions, loops and Tier B polish are not part of the confirmed release baseline. No database is required. 

### **1.3 Definitions and abbreviations** 

|Term|Meaning|
|---|---|
|AST|Abstract Syntax Tree|
|ADT|Algebraic Data Type|
|VM / IP|Virtual Machine / Instruction Pointer|
|GUI|Graphical User Interface|
|API|Application Programming Interface|
|LLOC|Nonblank, non-comment-only source lines, as defined for this project|
|FR / NFR|Functional / Non-functional requirement|
|Bytecode|Stack-machine instructions generated from validated source|
|Native API|Host-provided properties and methods available to scripts|



Group 10  •  3 

LUMENSCRIPT STUDIO  |  SRS  |  Revision 3.0 

## **2. General Description** 

### **2.1 Product perspective** 

A self-contained Haskell application with a browser-based Threepenny-GUI presentation layer, compiler core, custom VM and simulation layer. It complements classroom compiler coursework rather than replacing a general-purpose IDE or game engine. 

### **2.1.1 Product functions** 

Users author or select scripts, compile them, inspect intermediate representations and diagnostics, and control execution while observing runtime and simulation state. Learning resources and statistics provide context for the compilation process. 

### **2.1.2 Hardware interfaces** 

Standard desktop or laptop, display, keyboard and mouse. No specialized hardware or graphics device interface is required. 

### **2.1.3 Software and communication interfaces** 

GHC and Stack/Cabal support building and running the Haskell project. Threepenny-GUI presents the application through a browser; Haskell callbacks connect UI actions to local compiler/runtime functions. Internal stages exchange typed Haskell values. No external service or database is required. Exact file persistence formats and browser compatibility require release verification. 

### **2.2 User characteristics** 

Computer science students need explicit links between compilation stages. Beginner game developers need observable scripting effects. Faculty need repeatable demonstrations and clear explanations. 

### **2.3 General constraints** 

The three-member academic project prioritizes educational clarity and a minimal simulation over engine complexity and optimization. Haskell is the core implementation language; Git and GitHub provide version control. The application is intended for ordinary student computers. 

### **2.4 Technologies used** 

|Component|Technology|
|---|---|
|Compiler / runtime|Haskell, GHC, Stack/Cabal|
|Lexer / AST|Custom tokeniser, Haskell ADTs|
|Parser|Token-based parsing by a custom recursive-descent parser in Haskell|
|GUI|Threepenny-GUI|
|Timing|GHC.Clock and deepseq / NFData|
|Simulation|Minimal 2D game/grid simulation|
|Version control|Git and GitHub|



Group 10  •  4 

LUMENSCRIPT STUDIO  |  SRS  |  Revision 3.0 

## **3. Specific Requirements — Core language and compilation** 

### **3.1 Functional requirements** 

Identifiers below are assigned for traceability in this revision. Requirements describe the supported baseline, not proposed language extensions. 

|ID|Requirement|
|---|---|
|FR-01|The system shall allow users to author and edit LumenScript source and<br>load built-in demonstration scripts.|
|FR-02|The system shall support saving scripts locally as specified in the original<br>baseline; final persistence behaviour shall be verified.|
|FR-03|The language shall support integer, string and Boolean literals, mutable let<br>and immutable const declarations, assignment, expressions, conditionals<br>and native method calls within the implemented grammar.|
|FR-04|The lexer shall generate typed tokens with source positions and expose<br>the token stream to the GUI.|
|FR-05|The parser shall construct an AST from valid tokens and report syntax<br>errors for invalid input.|
|FR-06|The semantic analyser shall check references, declarations, mutability,<br>types, operands, conditions and native call arguments. Fatal diagnostics<br>shall prevent code generation.|
|FR-07|The generator shall translate a valid AST to stack-based bytecode with<br>branch labels and event-handler entry information.|
|FR-08|The GUI shall present tokens, AST and ordered bytecode from the relevant<br>compilation result.|
|FR-09|The application shall expose stage-aware diagnostics including location,<br>message and explanatory information where available; failed stages shall<br>be distinguished from stages not reached.|
|FR-10|The GUI shall synchronize source, token, AST and bytecode highlighting<br>where corresponding source mappings exist.|
|FR-11|AST nodes shall be interactive, allowing users to inspect node details and<br>associated source information.|



Group 10  •  5 

LUMENSCRIPT STUDIO  |  SRS  |  Revision 3.0 

## **3. Specific Requirements — Execution and learning features** 

|ID|Requirement|
|---|---|
|FR-12|The VM shall execute generated instructions using an instruction pointer<br>and operand stack.|
|FR-13|The interface shall provide Step, Run, Pause and Reset controls, exposing<br>the current execution state and stack trace.|
|FR-14|Reset shall restore the execution and simulation baseline so<br>demonstrations can be repeated.|
|FR-15|Supported event handlers shall dispatch execution to their associated<br>bytecode entry points; key-press scripting shall be supported.|
|FR-16|Native properties and method calls shall connect execution to the<br>simulation, including player, enemy and dialogue/NPC behaviour.|
|FR-17|The application shall offer the Platformer Logic, Enemy AI and Dialogue<br>Tree demonstrations.|
|FR-18|The native API explorer shall expose browsable supported methods and<br>properties to users.|
|FR-19|The in-app language manual shall describe supported syntax and usage,<br>with examples consistent with the implemented language.|
|FR-20|Compilation statistics shall display LLOC, token count, AST node count,<br>executable bytecode instruction count and elapsed compilation time.|
|FR-21|Statistics shall show unavailable AST or bytecode counts as N/A when the<br>corresponding stage is not reached; available metrics and elapsed time<br>shall remain visible.|
|FR-22|Dialogue visualization shall show dialogue progression and the current<br>node/transition based on runtime state.|
|FR-23|Enemy AI visualization shall show current behaviour and state transitions<br>based on runtime state.|
|FR-24|Dialogue and AI visualization shall stay synchronized with execution<br>controls and reset.|



### **3.1.1 Statistics conventions** 

LLOC excludes whitespace-only and # comment-only lines. Token count includes EOF and other emitted tokens. AST count includes statement, expression and event-specification constructors, not a separate Program root. Bytecode count excludes LABEL. Time is elapsed monotonic milliseconds through forced pipeline evaluation, excluding separate metric counting and GUI rendering. 

Group 10  •  6 

LUMENSCRIPT STUDIO  |  SRS  |  Revision 3.0 

## **3. Specific Requirements — Quality and acceptance** 

### **3.2 Non-functional requirements** 

|ID|Requirement|
|---|---|
|NFR-01 Availability|The installed application shall operate locally without a persistent internet<br>connection during ordinary use.|
|NFR-02 Security|Scripts shall operate through the restricted instruction set and exposed<br>native API; arbitrary host filesystem/network access shall not be exposed<br>to scripts. This is a scope requirement, not a certified sandbox claim.|
|NFR-03 Reliability|Malformed scripts and runtime failures shall produce useful diagnostics<br>without allowing invalid compilation output to execute.|
|NFR-04 Portability|The Haskell/Threepenny design shall avoid unnecessary platform-specific<br>dependencies; supported OS/browser combinations shall be verified.|
|NFR-05 Maintainability|Compiler, VM, simulation and GUI concerns shall remain modular and<br>version controlled.|
|NFR-06 Usability|The interface shall clearly distinguish compilation stages, unavailable<br>results, execution modes and active runtime states.|
|NFR-07 Performance|Compilation and execution visualizations shall remain usable on ordinary<br>student computers for the intended demos; no unmeasured numeric<br>performance guarantee is specified.|



### **3.3 Acceptance coverage** 

Acceptance should establish that valid scripts compile and execute, invalid scripts stop at the appropriate stage, selection mappings are consistent, execution controls behave correctly, statistics match their defined counting rules, and all three demos display actual simulation effects. Failure cases must include syntax and semantic errors. Test results are maintained separately; completion of Tier S/A is reported by the project team, not independently certified here. 

### **3.4 Review boundaries** 

Confirm local save/load behaviour, precise grammar and API inventory, final dependency list, runtime error coverage and supported platforms against the release source. No assertion of cross-platform certification, security audit, test pass rate or Tier B delivery is made. 

Group 10  •  7 

LUMENSCRIPT STUDIO  |  SRS  |  Revision 3.0 

## **4. References** 

LumenScript Studio Project Team. GROUP 10 – SRS AND SDS, revision 2.1, 1 August 2026. 

LumenScript Studio Project Team. LumenScript Studio – S-Tier Sprint Plan (Week 14–15). 

LumenScript Studio Project Team. V2 Project Timeline (planning reference only). 

Project implementation discussions: compiler pipeline, compilation statistics, VM and GUI; completion statement, 1 December 2026. 

GHC documentation: https://www.haskell.org/ghc/ Threepenny-GUI: https://hackage.haskell.org/package/threepenny-gui deepseq: https://hackage.haskell.org/package/deepseq 

Group 10  •  8 

