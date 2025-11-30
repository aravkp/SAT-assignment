# SAT Solver

A complete SAT solver implementation in OCaml that solves Boolean satisfiability problems using the DPLL algorithm with conflict-driven clause learning (CDCL).

## Overview

This solver takes a Boolean formula in Conjunctive Normal Form (CNF) as input and determines whether there exists an assignment of truth values to variables that makes the formula true. The implementation uses:

- **DPLL Algorithm**: A backtracking search algorithm for SAT solving
- **Unit Propagation**: Automatically assigns values to variables when clauses become unit clauses
- **Conflict-Driven Clause Learning (CDCL)**: Learns new clauses from conflicts to avoid redundant search paths
- **Non-Chronological Backtracking**: Backtracks to decision levels that caused conflicts

## Algorithm Description

The solver works in the following stages:

1. **Parsing**: Reads DIMACS CNF format files to extract variables and clauses
2. **Initial Unit Propagation**: Propagates unit clauses before starting the search
3. **Search Loop**:
   - **Branching**: Selects an unassigned variable and assigns it a truth value
   - **Unit Propagation**: Propagates implications from the current assignment
   - **Conflict Detection**: Checks if any clause becomes unsatisfied
   - **Conflict Analysis**: If a conflict occurs, analyzes it to learn a new clause and determine backtrack level
   - **Backtracking**: Backtracks to the appropriate decision level
4. **Solution Output**: Writes the satisfying assignment (if found) or reports UNSAT

## Compilation

```bash
ocamlc -o main sat_solver.ml
```


## Usage

```bash
./main <input_file> <output_file>
```

### Arguments

- `input_file`: Path to a DIMACS CNF format file
- `output_file`: Path where the solution will be written

### Input Format

The input file must be in DIMACS CNF format:
- Lines starting with `c` are comments
- Line starting with `p cnf` specifies the problem: `p cnf <num_variables> <num_clauses>`
- Subsequent lines contain clauses: space-separated literals (positive for variable, negative for negation) ending with `0`

### Output Format

- If satisfiable: `SAT` followed by a satisfying assignment (literals ending with `0`)
- If unsatisfiable: `UNSAT`

## Example

Given a test file `test.cnf`:
```
c Example: (x1 OR x2) AND (NOT x1 OR x3) AND (NOT x2 OR NOT x3)
p cnf 3 3
1 2 0
-1 3 0
-2 -3 0
```

Run:
```bash
./main test.cnf result.txt
```

The solver will output:
```
Solving SAT instance with 3 variables and 3 clauses...
Solved in 0.0000 seconds
SAT - Solution found!
```

And `result.txt` will contain:
```
SAT
1 -2 3 0
```

## File Structure

- `sat_solver.ml`: Complete implementation containing parser, solver, and main entry point
- `tests/input/`: Test input files in DIMACS CNF format
- `tests/output/`: Expected output files

## Implementation Details

- **Parser Section**: Handles DIMACS CNF file parsing and solution writing
- **Solver Section**: Implements the core DPLL algorithm with CDCL
- **Main Section**: Command-line interface and execution flow

