import Array.*
import scala.annotation.tailrec
import scala.util.Random

object Sudoku {
    private val gridWidth = 9
    private val gridSize = 81
    private val blockWidth = 3

    private type Row = Int
    private type Col = Int
    private type Number = Int
    private type CellAction = Option[(Row, Col, Number)]
    private type GridStateAction = (Grid, CellAction)
    private type GridTrajectory = Vector[GridStateAction]

    case class Cell(row: Int, col: Int, number: Int = 0, options: Vector[Int] = Vector.empty[Int])

    given OrderCellByOptions: Ordering[Cell] with {
        override def compare(lCell: Cell, rCell: Cell): Int = lCell.options.length.compare(rCell.options.length)
    }

    case class Coordinate(row: Int, col: Int)

    case class Grid(data: Vector[Cell]) {
        def isComplete: Boolean = data.forall(cell => cell.number != 0)
        def isEmpty: Boolean = data.forall(cell => cell.number == 0)
        def emptyCells: Vector[Cell] = data.filter(cell => cell.number == 0)
        def nonEmpytCells: Vector[Cell] = data.filter(cell => cell.number != 0)
        def emptyCellCoords: Vector[Coordinate] = emptyCells.map(c => getCoord(c))
        def hasCellsWithNoOptions: Boolean = !emptyCells.forall(c => c.options.nonEmpty)
        def allCellsNoOptions: Boolean = data.forall(c => c.options.isEmpty)
        def solvable: Boolean = (!isEmpty) && (emptyCells.length <= (gridSize - 17))
        override def toString: String = data.map(c => c.number).mkString
        def fromString(s: String): Either[Throwable, Grid] = {

            val pat = s"[0-9]{$gridSize}".r

            if (pat.matches(s)) then {
                Right(Grid(Grid.initEmptyCell.zip(s).map((c, i) => Cell(c.row, c.col, Integer.parseInt(i.toString)))))
            } else {
                Left(RuntimeException(s"A string of length 81 filled with digits is needed!"))
            }
        }
        def display(): Unit = data.grouped(gridWidth)
            .zipWithIndex
            .foreach((row, i) => {
                println(row.map(_.number).grouped(blockWidth).map(cells => cells.mkString).mkString(" | "))
                if (((i+1) % 3) == 0) {
                    println("-" * gridWidth + "------")
                }
            })

        def get(row: Int, col: Int): Cell = data((row * gridWidth) + col)
        def getCoord(cell: Cell): Coordinate = Coordinate(cell.row, cell.col)
        def getRow(row: Int): Vector[Cell] = data.slice(row * gridWidth, (row + 1) * gridWidth)
        def getCol(col: Int): Vector[Cell] = (0 until gridWidth).map(row => data((row * gridWidth) + col)).toVector
        def getBlock(row: Int, col: Int): Vector[Cell] = {
            val blockRowStart: Int = (row / blockWidth) * blockWidth
            val blockRowEnd: Int = blockRowStart + blockWidth
            val blockColStart: Int = (col / blockWidth) * blockWidth
            val blockColEnd: Int = blockColStart + blockWidth

            for {
                r <- (blockRowStart until blockRowEnd).toVector
                c <- (blockColStart until blockColEnd).toVector
            } yield get(r, c)

        }

        def isValid: Boolean = data.forall(c => isValidCellValue(c.row, c.col)(c.number))
        def isValidCellValue(row: Int, col: Int)(trialValue: Int): Boolean = {

            (getRow(row).filter(c => c.col != col).forall(c => c.number != trialValue)) &&
                (getCol(col).filter(c => c.row != row).forall(c => c.number != trialValue)) &&
                (getBlock(row, col).filter(c => (c.row != row) && (c.col != col)).forall(c => c.number != trialValue))

        }

        def getCellOptions(row: Int, col: Int): Vector[Int] = {
            val rowOptions = getRow(row).filter(c => (c.col != col) && (c.number != 0)).map(c => c.number).toSet
            val colOptions = getCol(col).filter(c => (c.row != row) && (c.number != 0)).map(c => c.number).toSet
            val blockOptions = getBlock(row, col).filter(c => (c.row != row) && (c.col != col) && (c.number != 0)).map(c => c.number).toSet

            ((1 until (gridWidth + 1)).toSet -- (rowOptions ++ colOptions ++ blockOptions)).toVector
        }

        def set(row: Int, col: Int, number: Int): Either[Throwable, Grid] = {
            if isValidCellValue(row, col)(number) then {
                val c = get(row, col)
                Right(Grid(data.updated((row * gridWidth) + col, Cell(row, col, number, options = c.options))))
            } else {
                Left(RuntimeException("Invalid number"))
            }
        }

        def setToZero(row: Int, col: Int, options: Vector[Int] = Vector.empty[Int]) = Grid(data.updated((row * gridWidth) + col, Cell(row, col, 0, options = options)))

        def setCellOptions(row: Int, col: Int, options: Vector[Int]): Grid = {
            val c = data((row * gridWidth) + col)
            Grid(data.updated((row * gridWidth) + col, Cell(row, col, c.number, options=options)))
        }

        def setAllCellOptions(): Grid = {
            emptyCells.foldLeft(this)((g, c) => g.setCellOptions(c.row, c.col, g.getCellOptions(c.row, c.col)))
        }

    }

    object Grid {

        def initEmptyCell: Vector[Cell] = (0 until gridWidth)
            .flatMap(r => (0 until gridWidth)
                .map(c => Cell(row = r, col = c))).toVector

        def placeGridData(data: Vector[Cell]): Vector[Cell] = {

            val gridDataStart: Vector[Cell] = initEmptyCell

            @tailrec
            def updateCells(dataVec: Vector[Cell], gridData: Vector[Cell]): Vector[Cell] = {
                if (dataVec.isEmpty) then {
                    gridData
                } else {
                    val updateElem = dataVec.head
                    val updateCellIndex = (updateElem.row * gridWidth) + updateElem.col
                    updateCells(dataVec.tail, gridData.updated(updateCellIndex, updateElem))
                }
            }

            updateCells(data, gridDataStart)
        }

        def empty: Grid = Grid(placeGridData(Vector.empty[Cell])).setAllCellOptions()
    }

    val backTrack: GridTrajectory => GridTrajectory = states => {
        val (curState, history): (GridStateAction, GridTrajectory) = (states.head, states.tail)

        curState(1) match {
            case None => history
            case Some(a) => {
                val (curRow, curCol, curAction): (Int, Int, Int) = a
                val cellChanged: Cell = curState(0).get(curRow, curCol)
                val newOptions: Vector[Col] = cellChanged.options.filter(i => i != curAction)
                val (prevGrid, prevAction): (Grid, CellAction) = history.head
                val prevGridUpdated: Grid = prevGrid.setCellOptions(curRow, curCol, newOptions)

                history.updated(0, (prevGridUpdated, prevAction))
            }
        }
    }

    val addNewNumber: (Grid, Random, Boolean) => Either[Throwable, (Grid, (Int, Int, Int))] = (g, rng, sortCells) => {
        val cellToFill = if (sortCells) {
            g.emptyCells.min
        } else {
            g.emptyCells.head
        }
        val rowToFill = cellToFill.row
        val colToFill = cellToFill.col
        val numberToFill = rng.shuffle(cellToFill.options).head

        g.set(rowToFill, colToFill, numberToFill) match {
            case Right(newGrid) => Right((newGrid.setAllCellOptions(), (rowToFill, colToFill, numberToFill)))
            case Left(err) => Left(err)
        }
    }

    case class Generator(seed: Int = 1234, maxIter: Int = 500) {

        val rng: Random = Random(seed)

        def createFullGrid(states: GridTrajectory = Vector((Grid.empty, None))): Option[Grid] = {
            @tailrec
            def go(states: GridTrajectory, curIter: Int): Option[Grid] = {

                if (states.isEmpty) {
                    None
                } else if (states.head(0).isComplete){
                    Some(states.head(0))
                } else if (curIter >= maxIter) {
                    println("MaxIter exceeded")
                    None
                } else {
                    val curGrid: Grid = states.head(0)
                    val newIter = curIter + 1

                    if (curGrid.hasCellsWithNoOptions) {
                        go(backTrack(states), newIter)
                    } else {
                        addNewNumber(curGrid, rng, false) match {
                            case Left(err) => {
                                println(err.getMessage)
                                None
                            }
                            case Right((newGrid, action)) => {
                                go((newGrid, Some(action)) +: states, newIter)
                            }
                        }
                    }
                }
            }

            go(states=Vector((Grid.empty, None)), curIter=0)
        }

        def removeCells(grid: Grid, nClues: Int): Grid = rng.shuffle(grid.data)
            .take(gridSize - nClues)
            .foldLeft(grid)((g, c) => g.setToZero(c.row, c.col, options=c.options))

        def createPuzzle(minClues: Int, maxIter: Int = 1000): Either[Throwable, (Grid, Map[Int, Grid])] = {

            val solver = Solver(seed=rng.nextInt, 5000)
            val grid = createFullGrid().get

            def go(grid: Grid,
                   curIter: Int,
                   curClues: Int,
                   minClues: Int,
                   solver: Solver,
                   triedCells: Vector[Cell] = Vector.empty[Cell],
                   puzzles: Map[Int, Grid] = Map.empty[Int, Grid]): Map[Int, Grid] = {
                println(s"Solving for $curClues")
                if (((curClues + 1) == minClues) || (curIter >= maxIter)) {
                    puzzles
                } else {
                    val availableCells = grid.nonEmpytCells.filter(c => !triedCells.contains(c))

                    if (availableCells.nonEmpty) {
                        println(availableCells)
                        val cellChoice = rng.nextInt(availableCells.length)
                        println(cellChoice)
                        val cellToRemove = availableCells(cellChoice)
                        val newGrid = grid.setToZero(
                            cellToRemove.row,
                            cellToRemove.col,
                            options = cellToRemove.options
                        )
                        val solutions = solver.solve(newGrid, SolverMode.SolveAtLeastOne)

                        if (solutions.length > 1) {
                            go(grid, curIter + 1, curClues, minClues, solver, triedCells :+ cellToRemove, puzzles)
                        } else {
                            go(newGrid, curIter + 1, curClues - 1, minClues, solver, triedCells :+ cellToRemove, puzzles + (curClues -> newGrid))
                        }
                    } else {
                        puzzles
                    }
                }
            }

            if (minClues < 17) {
                Left(RuntimeException("Number of clues cannot be less than 17"))
            } else {
                Right((grid, go(grid, 0, 80, minClues, solver)))
            }
        }

    }

    enum SolverMode {
        case SolveAll
        case SolveOne
        case SolveAtLeastOne
    }

    case class Solver(seed: Int = 1234, maxIter: Int = 1000) {

        val rng = Random(seed)

        def solve(puzzle: Grid, solverMode: SolverMode): Vector[Grid] = {

            @tailrec
            def go(states: GridTrajectory, curIter: Int, results: Vector[Grid] = Vector.empty[Grid]): Vector[Grid] = {
                if (states.isEmpty) then {
                    results
                } else if (curIter >= maxIter) {
                    println("MaxIter exceeded")
                    println(s"Number of states in trajectory: ${states.length}")
                    println(results)
                    results
                } else if (states.head(0).isComplete) {
                    val newResults: Vector[Grid] = states.head(0) +: results
                    solverMode match {
                        case SolverMode.SolveOne => newResults
                        case SolverMode.SolveAtLeastOne => {
                            if (results.length > 1) {
                                newResults
                            } else {
                                go(backTrack(states), curIter + 1, newResults)
                            }
                        }
                        case SolverMode.SolveAll => {
                            if (states.head(0).allCellsNoOptions) {
                                println(states.length)
                                newResults
                            } else {
                                go(backTrack(states), curIter + 1, newResults)
                            }
                        }
                    }
                } else {
                    val curGrid: Grid = states.head(0)
                    val newIter = curIter + 1

                    if (curGrid.hasCellsWithNoOptions) {
                        go(backTrack(states), newIter, results)
                    } else {
                        addNewNumber(curGrid, rng, true) match {
                            case Left(err) => {
                                println(err.getMessage)
                                results
                            }
                            case Right((newGrid, action)) => {
                                go((newGrid, Some(action)) +: states, newIter, results)
                            }
                        }
                    }
                }
            }

            go(Vector((puzzle, None)), 0)

        }
    }
}

@main def main(): Unit =

    import Sudoku._

    val rng = Random()

    val gen = Generator(seed=rng.nextInt, maxIter=1000)
//    val gt = gen.createFullGrid()
//
//    gt match {
//        case Some(g) => {
//            g.display()
//            println(g.toString)
//        }
//        case None => println("No grid.")
//    }
//
//    val g = gt.get
//    val ans = g.toString

//    val puzzle = gen.removeCells(g, 19)
//
//    puzzle.display()
//
//    val solved = Solver(maxIter=5000).solve(puzzle, SolverMode.SolveAtLeastOne)
//
//    println(solved)
//
//    println(solved(0).toString == ans)
//    println(solved.length)

    val puzzles = gen.createPuzzle(17)

    puzzles match {
        case Right(ans, p) => {
            println(p.keys.toList.sorted)
            println(p.keys.min)
            ans.display()
            println()
            p(80).display()
            println()
            p(40).display()
        }
        case Left(e) => println("nothing")
    }

//    solved.get(0).data.zipWithIndex.foreach((c, i) => println(s"i: ${c.options}"))






