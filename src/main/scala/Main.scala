import math.random
import Array.*
import scala.annotation.tailrec
import scala.util.Random

object Sudoku {
    val gridWidth = 9
    val gridSize = 81
    val blockWidth = 3

    case class Cell(row: Int, col: Int, number: Int = 0, options: Vector[Int] = Vector.empty[Int])

    case class Coordinate(row: Int, col: Int)

    case class Grid(data: Vector[Cell]) {
        def isComplete: Boolean = data.forall(cell => cell.number != 0)
        def isEmpty: Boolean = data.forall(cell => cell.number == 0)
        def emptyCells: Vector[Cell] = data.filter(cell => cell.number == 0)
        def emptyCellCoords: Vector[Coordinate] = emptyCells.map(c => getCoord(c))
        def solvable: Boolean = (!isEmpty) && (emptyCells.length <= (gridSize - 17))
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

        def isValid: Boolean = data.forall(c => isValidCellValue(c.row, c.col)(c.number))

        def set(row: Int, col: Int, number: Int): Either[Throwable, Grid] = {
            if isValidCellValue(row, col)(number) then {
                Right(Grid(data.updated((row * gridWidth) + col, Cell(row, col, number))))
            } else {
                Left(RuntimeException("Invalid number"))
            }
        }

    }

    object Grid {
        def empty: Grid = Grid(placeGridData(Vector.empty[Cell]))
    }

    val emptyCells: Vector[Cell] = (0 until gridWidth)
        .flatMap(r => (0 until gridWidth)
            .map(c => Cell(row = r, col = c))).toVector

    def placeGridData(data: Vector[Cell]): Vector[Cell] = {
        val gridDataStart = emptyCells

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

    case class Solver(seed: Int) {

        val rng = Random(seed)

    }

    case class Generator(seed: Int) {
        val rng = Random(seed)

        def create: Either[String, Grid] = {

            def go(grid: Grid, curIter: Int, maxIter: Int = 100000): Either[String, Grid] = {
                if grid.isComplete then {
                    Right(grid)
                } else if (grid.isEmpty) {
                    val firstRow = rng.shuffle((1 until (gridWidth + 1)))
                        .zipWithIndex.map((n, i) => Cell(0, i, n))
                        .toVector

                    go(Grid(placeGridData(firstRow)), curIter)

                } else if (curIter >= maxIter) {
                    Left(s"Max iteration reached! Number of empty cells: ${grid.emptyCells.length}.")
                } else {
                    val curCell: Cell = rng.shuffle(grid.emptyCells).head
                    val curOption = rng.shuffle(grid.getCellOptions(curCell.row, curCell.col)).headOption

                    curOption match {
                        case None => go(grid, curIter + 1)
                        case Some(n) => grid.set(curCell.row, curCell.col, n) match {
                            case Left(_) => go(grid, curIter + 1)
                            case Right(newGrid) => go(newGrid, curIter + 1)
                        }
                    }

                }
            }

            go(Grid.empty, 0)
        }
    }
}

@main def main(): Unit =

    import Sudoku._

    val g = Grid(placeGridData(Vector(Cell(0,0,1), Cell(1,1,1), Cell(2,2,2))))

    g.display()

    println(g.isComplete)

    println(g.getRow(1).map(c => c.number).mkString)
    println(g.getCol(0).map(c => c.number).mkString)

    g.getBlock(1,1).grouped(3).foreach(r => println(r.map(_.number).mkString))

    println(g.getBlock(1,1))
    println(g.getBlock(1,1).filter(c => (c.row != 1) && (c.col != 1)).contains(Cell(1,1,1)))

    println(g.isValidCellValue(1,1)(1))

    print(g.isValid)

    val gen = Generator(1234)

    val grid = gen.create match {
        case Right(g) => g.display()
        case Left(s) => println(s)
    }



