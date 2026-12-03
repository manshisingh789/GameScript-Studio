LUMENSCRIPT STUDIO  |  SDS  |  Revision 3.0 

_GROUP 10  /  PROJECT DOCUMENTATION_ 

# Software Design Specification 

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

LUMENSCRIPT STUDIO  |  SDS  |  Revision 3.0 

## **Contents** 

1. Introduction 

2. System Architectural Design — Overview 

2. System Architectural Design — Compiler 

2. System Architectural Design — Runtime and simulation 

2. System Architectural Design — Educational interface 

3. Data Design 

4. User Interface Design 

5. Types of Tests and Traceability 

6. Appendices and References 

Basis: combined SRS/SDS revision 2.1; Week 14–15 sprint plan; project implementation discussions and team completion statement. Revision 3.0 is proposed, not an approval record. 

Group 10  •  2 

LUMENSCRIPT STUDIO  |  SDS  |  Revision 3.0 

## **1. Introduction** 

### **1.1 Purpose** 

This Software Design Specification describes the architecture of LumenScript Studio and the technical design supporting the accompanying SRS revision 3.0. It is intended for developers, testers and faculty evaluators as a reference for the completed educational compiler and VM. 

### **1.2 Scope** 

The design covers the Haskell compiler, stack-based VM, host simulation, Threepenny-GUI, and the eight Tier S/A features reported complete by the team. It distinguishes known source-level contracts from logical design descriptions where final module contents have not been inspected. 

### **1.3 Terms** 

AST: Abstract Syntax Tree; ADT: Algebraic Data Type; VM: Virtual Machine; IP: Instruction Pointer; GUI: Graphical User Interface; API: Application Programming Interface; DFD: Data Flow Diagram; LLOC: project-defined code-line metric; NFData: deep evaluation type class. 

Group 10  •  3 

LUMENSCRIPT STUDIO  |  SDS  |  Revision 3.0 

## **2. System Architectural Design — Overview** 

### **2.1 High-level design** 

The presentation layer handles editing, compilation requests, execution controls and visualization. The compiler/runtime layer transforms source into typed intermediate representations and executable bytecode, then executes it. The simulation layer supplies host properties and operations and maintains game state. The UI observes compiler/runtime results rather than implementing a second execution engine. 

|Layer|Inputs|Outputs|
|---|---|---|
|Presentation (Threepenny)|Source, selection, user controls|Compile/execute requests;<br>rendered views|
|Compiler (Haskell)|Source text|Tokens, AST, diagnostics,<br>compiled program, timing|
|VM (Haskell)|Compiled program,<br>event/control input, host<br>bindings|Stack/IP state, runtime effects<br>and traces|
|Simulation|Native calls and event input|Updated game state and<br>dialogue/AI observations|



### **2.1.1 Architectural flow** 

Editor → Lexer → Parser / AST → Semantic Analyser → Bytecode Generator → VM → Simulation. Tokens, AST, bytecode, diagnostics and runtime snapshots also feed the GUI. User execution controls feed the VM; simulation state feeds the visualizers. A failed compilation stage stops downstream compilation. This is a logical architecture, not a deployment diagram. 



<!-- Start of picture text -->
Presentation: Threepenny GUI<br>Editor | Diagnostics | Pipeline views | Controls<br>Source / compile Artifacts / diagnostics<br>Compiler core Controls Trace / state<br>Lexer → Parser → Semantic → Generator<br>Compiled program Simulation observations<br>Stack VM<br>Instruction pointer | Operand stack | Event dispatch<br>Host operations<br>Simulation<br>Player | Enemy Al | Dialogue<br><!-- End of picture text -->

### **2.1.2 Deployment and boundaries** 

Haskell modules communicate in process; Threepenny provides browser-based interaction with the local application. No database, remote application service or Electron wrapper is assumed. The language exposes a limited host API rather than the entire host environment. 

Group 10  •  4 

LUMENSCRIPT STUDIO  |  SDS  |  Revision 3.0 

## **2. System Architectural Design — Compiler** 

### **2.2 Component: compiler pipeline** 

Compiler.hs coordinates stages and supplies a PipelineStages result, allowing UI consumers to reuse one compilation instead of lexing or parsing again. The lexer produces tokens with line/column positions. The parser consumes tokens and returns either a ParseError or an AST with remaining tokens. Semantic analysis validates names, types, mutability and native calls. The generator emits a CompiledProgram containing instructions and handler labels. 

|Module / contract|Responsibility|
|---|---|
|Token.hs / Lexer|Position, TokenPayload, Token; lexical stream|
|AST.hs / ParserTypes.hs|Expr, Stmt, EventSpec, Program; ParseError and ParseResult|
|Semantic /<br>i|Semantic validation, diagnostic accumulation and severity|
|Semantic.ErrorLog||
|Bytecode.Generator /<br>i|Translate validated AST; typed Instr constructors|
|Bytecode.Instruction||
|Compiler.hs|compile, compileStages, compileStagesTimed; stage results|



### **2.2.1 Semantic checks and diagnostics** 

The checker accumulates diagnostics via SemanticM instead of stopping after the first semantic problem. SemanticError includes undefined references, duplicate declarations, type/arity mismatches, invalid operands/conditions/assignment targets and assignments to immutable variables. GenericWarning is distinguished from fatal errors. The presentation-level diagnostic design associates stage, location, message and explanation with the failure; exact final structured error type should be verified. 

### **2.2.2 Code generation** 

Literal expressions emit typed PUSH instructions. Variable reads/writes use LOAD_VAR / STORE_VAR; host property reads use LOAD. Unary and binary expressions emit UNOP and BINOP after operand generation. Conditions compile to JUMP_IF_FALSE and JUMP with LABEL targets. Native calls compile arguments followed by CALL with receiver, method and argument count. Bare expression results may be discarded with POP. Event handlers are represented by event specifications paired with entry labels. 

Group 10  •  5 

LUMENSCRIPT STUDIO  |  SDS  |  Revision 3.0 

## **2. System Architectural Design — Runtime and simulation** 

### **2.3 Component: virtual machine** 

The VM uses a stack-based execution model. It fetches the instruction at the instruction pointer, interprets the opcode, updates operand/variable state, performs any host operation and advances or redirects the instruction pointer. Labels resolve branch and handler entry targets. Runtime traces expose execution progress to the GUI. 

### **2.3.1 Execution control design** 

|Control|Design behaviour|
|---|---|
|Step|Advance one instruction when execution is ready and expose updated<br>state.|
|Run|Continue execution through the controlled execution loop.|
|Pause|Suspend continuous advancement while preserving current execution<br>state.|
|Reset|Restore initial execution/simulation state and refresh dependent views.|



### **2.3.2 Native calls and event dispatch** 

CompiledProgram stores cpInstrs and cpHandlers. findHandler uses lookup on EventSpec to obtain an entry label. The VM dispatches supported host operations to the simulation rather than compiling gamespecific logic as a separate language. Host state and runtime trace information are exposed to the GUI. Key-press events are confirmed in the supplied baseline; additional event support must be checked against the release. 

### **2.4 Component: simulation and state visualization** 

The minimal simulation represents player, enemy and dialogue/NPC behaviour. Dialogue and AI views consume actual runtime/simulation observations: dialogue node/progression and current enemy state/transitions. Their rendering is observational; the VM and simulation remain authoritative. 

Step/run/reset must update these views consistently. Exact graph extraction, node identifiers, transition records and final hook names are not independently verified. 

Group 10  •  6 

LUMENSCRIPT STUDIO  |  SDS  |  Revision 3.0 

## **2. System Architectural Design — Educational interface** 

### **2.5 Component: Threepenny-GUI** 

The event-driven GUI invokes compilation and execution functions through callbacks and refreshes the relevant panels using returned data. A source/representation selection is mapped to corresponding tokens, AST nodes and instructions when mappings exist. AST inspection exposes details of selected nodes. Diagnostics identify failed stages and source locations, with explanations where available. 

|Feature|Data dependency and design|
|---|---|
|Pipeline highlighting|Source positions and correspondence between tokens, AST and bytecode;<br>no inferred mapping for unrelated entries|
|Interactive AST|Parsed nodes and associated metadata|
|Error visualization|Compiler diagnostics and stage outcomes|
|Native API explorer|Supported host properties and method signatures; display consistent with<br>semantic/runtime contracts|
|Language manual|Documentation of supported grammar and native API usage|
|Execution trace|Current IP, stack and available runtime state|
|Dialogue / AI views|Simulation state and observed transitions|



### **2.6 Compilation statistics** 

Statistics.CompilationStats defines CompilationStats with logical-line and token counts, optional AST/bytecode counts, and elapsed milliseconds. GUI.CompilationStatsPanel renders these fields. Compiler.compileStagesTimed uses monotonic time around evaluation of pipeline results. NFData/deepseq forces nested results before the end timestamp, separating compilation-result evaluation from subsequent counts and UI updates. 

Count definitions: nonblank lines excluding # comment-only lines; all emitted tokens including EOF; recursive Stmt, Expr and EventSpec constructor counts; instructions excluding LABEL. A failed parse leaves AST/bytecode counts unavailable; a semantic failure retains AST count but no bytecode count. Timing includes forcing the returned compiler data, not merely obtaining its outer constructor. 

Group 10  •  7 

LUMENSCRIPT STUDIO  |  SDS  |  Revision 3.0 

## **3. Data Design** 

### **3.1 Internal data structures** 

No database or persistent data tier is used for compilation or execution. Data structures below are inmemory Haskell values; the VM is a runtime state holder, not a database. 

|Type / concept|Fields or representation|
|---|---|
|Position / Token|line, column; tokenType, tokenPosition|
|TokenPayload|Literal, identifier, punctuation, operator, keyword, newline/blank, EOF,<br>error constructors|
|Program / Stmt|[Stmt]; Decl, Assign, ExprStmt, If, OnEvent|
|Expr|LitInt, LitStr, LitBool, Var, Member, Unary, Binary, Call|
|EventSpec|KeyPress Ident or GenericEvent Ident [Ident]; constructor availability does<br>not establish runtime support|
|Mutability|Mutable / Immutable|
|ParseResult a|Either ParseError (a, [Token])|
|SemanticError|Typed diagnostic constructors with source positions and relevant context|
|Instr|Typed PUSH, LOAD, LOAD_VAR, STORE_VAR, BINOP, UNOP,<br>JUMP_IF_FALSE, JUMP, LABEL, CALL, POP|
|CompiledProgram|cpInstrs :: [Instr]; cpHandlers :: [(EventSpec, Label)]|
|PipelineStages|psTokens, psParse, psResult (observed baseline; final extensions to verify)|
|CompilationStats|statLogicalLines, statTokenCount, statASTNodes, statBytecodeCount,<br>statCompileTimeMs|
|Runtime / simulation<br>state|Conceptual IP, operand stack, variables, host state and transition<br>observations; final field names to verify|



### **3.2 Data flow** 

P1 Lexical analysis produces token buffer; P2 Parsing produces AST; P3 Semantic analysis resolves declarations and checks types, producing diagnostics or validated AST; P4 Code generation produces instructions and handler table; P5 Execution and simulation produces runtime state and observable effects. Intermediate values feed GUI views. Semantic sub-processes include scope/reference resolution, type checking, declaration/assignment verification and diagnostic aggregation. These stores are logical inmemory structures. 

Group 10  •  8 

LUMENSCRIPT STUDIO  |  SDS  |  Revision 3.0 



<!-- Start of picture text -->
Source script<br>P1 Lexical analysis<br>Tokens<br>P2 Parsing<br>AST<br>P3 Semantic analysis<br>Validated AST Tokens / errors<br>P4 Bytecode generation AST / errors<br>Instructions + handlers Diagnostics<br>P5 Execution / simulation Bytecode<br>Trace / game state<br>GUI views / diagnostics<br><!-- End of picture text -->

Group 10  •  9 

LUMENSCRIPT STUDIO  |  SDS  |  Revision 3.0 

## **4. User Interface Design** 

|Panel / control|Function|
|---|---|
|Editor and demo<br>selector|Author or load a script; request compilation|
|Token viewer|Inspect tokens and source correspondence|
|AST viewer|Navigate and select AST nodes; inspect details|
|Bytecode viewer|Inspect ordered instructions and corresponding source/AST where<br>available|
|Diagnostic / stage view|Show stage outcomes, errors, location and explanations|
|Execution controls and<br>stack trace|Step / Run / Pause / Reset; inspect instruction pointer and stack|
|Simulation viewer|Observe game-state changes|
|Native API explorer|Browse host methods and properties|
|Language manual|Read language reference in the application|
|Statistics panel|Display compilation metrics and N/A for unavailable stages|
|Dialogue and enemy AI<br>visualization|Observe progression, active state and transitions|



### **4.1 Interaction sequence** 

Select demo or enter source → Compile → display stage artifacts and diagnostics → if successful, enable execution → Step or Run → refresh trace and simulation views → Pause or Reset as needed. Clicking intermediate representations updates corresponding selection displays without executing code. 

### **4.2 Consistency rules** 

The same compilation result must supply all compiler views. Old downstream artifacts should not be presented as results of a failed new compilation. Runtime-derived displays must reflect actual execution state, not an independently computed game outcome. Exact layout, styling and screenshots are not specified without the final application. 

Group 10  •  10 

LUMENSCRIPT STUDIO  |  SDS  |  Revision 3.0 

## **5. Types of Tests and Traceability** 

### **5.1 Verification strategy** 

Unit tests cover tokens, AST parsing, semantic checks, instruction generation, VM operations and statistics counters. Integration tests cover stage interfaces, host dispatch, visualization mappings and reset. System tests exercise all three demos and error cases through the GUI. Regression tests verify existing behaviour after changes. Stress tests should use longer supported scripts and nested conditions, not unsupported loops. Acceptance tests establish educational and functional suitability. 

|SRS requirements|Design / verification target|
|---|---|
|FR-01–03|Editor, grammar and persistence checks|
|FR-04–08|Lexer, parser, semantic analyser, generator and intermediate views|
|FR-09–11|Diagnostics, synchronized selection and AST inspection|
|FR-12–17|VM, execution control, event dispatch and three demo scenarios|
|FR-18–19|API explorer and language manual consistency|
|FR-20–21|Statistics counters, timing boundaries and failure-stage availability|
|FR-22–24|Dialogue/AI transition display and reset synchronization|
|NFR-01–07|Local operation, restricted API, error handling, portability, modularity,<br>usability and responsiveness|



### **5.2 Evidence status** 

This is a design and verification mapping, not a test report. No test count, pass rate, benchmark or acceptance approval is asserted. The team should cross-check final error handling, runtime failure paths and statistics failure cases in its separate test documentation. 

Group 10  •  11 

LUMENSCRIPT STUDIO  |  SDS  |  Revision 3.0 

## **6. Appendices and References** 

### **6.1 Demo scenarios** 

Platformer Logic: demonstrates event-driven native movement, compilation artifacts and VM stepping. Enemy AI: demonstrates conditional branching and observed behaviour/state transitions. Dialogue Tree: demonstrates conditional dialogue calls and dialogue progression. These descriptions retain the original demo intent; exact final script text has not been verified. 

### **6.2 Future enhancements** 

User-defined functions and richer type checking, additional engine APIs, control-flow graphs, trace export, and optional Tier B usability improvements remain outside the confirmed baseline unless separately documented. 

### **6.3 Implementation reconciliation** 

The previous specification listed alternative GUIs and potential persistence mechanisms; this revision identifies Threepenny-GUI and avoids asserting unverified formats or technologies. The sprint plan provides functional scope, not proof of final filenames. The latest repository was not inspected; verify final module names, source-to-bytecode mapping implementation, diagnostics contracts, parser dependency usage, host API inventory, state graph representation and error handling against the release source. 

### **7. References** 

LumenScript Studio Project Team. GROUP 10 – SRS AND SDS, revision 2.1, 1 August 2026. 

LumenScript Studio Project Team. S-Tier Sprint Plan (Week 14–15) and V2 Project Timeline (planning reference). 

Project implementation discussions and source excerpts: Token.hs, AST.hs, ParserTypes.hs, Semantic/ErrorLog.hs, Bytecode/Instruction.hs, VM/EventTrigger.hs, Compiler.hs, Statistics/CompilationStats.hs and GUI integration. 

GHC: https://www.haskell.org/ghc/ Threepenny-GUI: https://hackage.haskell.org/package/threepenny-gui deepseq: https://hackage.haskell.org/package/deepseq 

Group 10  •  12 

