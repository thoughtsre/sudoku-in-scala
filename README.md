> **This repo has been migrated to [GitHub](https://github.com/thoughtsre/sudoku-in-scala).**

# Sudoku in Scala

This is an interest project to develop a Sudoku generator and solver.

The key algorithm used is backtracking.

There are 3 main objects.
1. `Grid`
    - This is the main data object that defines the Sudoku grid
    - Contains methods to interact with the grid such as to check whether a number is valid for a cell and to set a cell to a number
    - Valid numbers are 0 to 9. 0 means the cell is empty.

2. `Generator`
    - Generates valid Sudoku puzzles
    - Valid Sudoku puzzles are those that only have one solution
    - The generator starts by removing one cell at a time. Each time, the `Solver` tries to solve the puzzle to ensure only 1 solution can be found before removing another cell.
    - You can specify the minimum number of clues that you want in a puzzle. 
    - But you are not guaranteed to arrive at a puzzle that has than number of clues as it is not guaranteed that the seed puzzle will have unique solutions all the way from the start to the minimum number of clues.

3. `Solver`
    - Solves a Sudoku puzzle
    - Has 3 modes:
      - `SolveOne`: Stop when one solution is found
      - `SolveAtLeastOne`: Stop when more than one solution is found
      - `SolveAll`: Attempt to find all possible solutions up to a maximum number of tries
