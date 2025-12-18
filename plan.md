# Plan for Hera Parameter Linter

This plan outlines the steps to create a static analysis tool for Hera workflows to detect parameter usage errors.

## Phase 1: Python Code Parsing and AST Generation

The first step is to read and parse the input Python file to build an Abstract Syntax Tree (AST).

- [ ] **Modify `Main.hs`**: Update the `main` function in [`app/Main.hs`](app/Main.hs) to read the Python file path from the command-line arguments.
- [ ] **Implement Python Parser**: In [`src/Lib.hs`](src/Lib.hs), create a function that takes a file path, reads the Python script, and uses the `language-python` library to parse it into an AST.

## Phase 2: Building the Control Flow Graph (CFG)

With the AST, we'll construct a Control Flow Graph (CFG) to represent the execution flow of the script. This is the DAG you mentioned, which resembles basic blocks.

- [ ] **Define Graph Structure**: Define the types for the graph nodes and edges. Nodes will represent steps or statements, and will contain metadata about Hera parameters (inputs and outputs).
- [ ] **AST to CFG Conversion**: Implement the logic to traverse the Python AST and convert it into our CFG. This will involve identifying Hera-specific constructs and representing them in the graph. Conditionals and loops will require special handling to create the correct graph structure.

## Phase 3: Souffle Analysis

This phase involves defining the static analysis rules in Souffle and running the analysis.

- [ ] **Souffle Schema**: Define the input relations (facts) that will be fed to Souffle. This will include facts about steps, their parameters (inputs/outputs), and the control flow connections between them.
- [ ] **Datalog Rules**: Write the Datalog rules to detect the error conditions. The core rule will be to find any instance where a parameter is *used* in a step but not *defined* in any preceding step in the execution path. For loops and conditionals, we'll emit warnings instead of errors.
- [ ] **Integrate Souffle**: Use the `souffle-haskell` library to run the Souffle analysis on the facts generated from the CFG.

## Phase 4: Reporting

The final step is to process the results from Souffle and present them to the user.

- [ ] **Process Souffle Output**: Read the output relations from Souffle which will contain the detected errors and warnings.
- [ ] **Generate User-Friendly Messages**: For each error or warning, generate a clear message indicating the problematic parameter, the step where the issue occurred, and the location in the source file.

## Phase 5: Implementation and Testing

At this stage, we'll switch to "Code" mode to implement the plan.

- [ ] **Switch to Code Mode**: Request a switch to `code` mode to begin implementing the above steps.
