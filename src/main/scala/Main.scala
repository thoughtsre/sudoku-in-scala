import math.random
import Array.*
import scala.annotation.tailrec

enum CellValue {
    case ZERO
    case ONE
    case TWO
    case THREE
    case FOUR
    case FIVE
    case SIX
    case SEVEN
    case EIGHT
    case NINE
}

case class CellData(row: Int, col: Int, value: Int)

case class Cell(value: Int = 0, row: Int, col: Int, options: List[Int] = List.empty[Int])

case class Grid() {
    private type GridType = Array[Array[Cell]]

    val width: Int = 9
    val blockWidth: Int = math.sqrt(width.toDouble).toInt
    val size: Int = width * width
    val values: GridType = tabulate[Cell](width, width)((r, c) => Cell(row=r, col=c))

    def isComplete: Boolean = values.forall(row => row.forall(cell => cell.value != 0))
    def isEmpty: Boolean = values.forall(row => row.forall(cell => cell.value == 0))
    def emptyCells: Array[Cell] = values.flatMap(row => row.filter(_.value == 0))
    def solvable: Boolean = (!isEmpty) && (emptyCells.length <= (size - 17))
    def print(): Unit = values.foreach(row => println(row.map(_.value).mkString(" | ")))
    def getCellData: List[CellData] = {
        values.flatMap(row => row.filter(_.value != 0).map(c => CellData(c.row, c.col, c.value))).toList
    }
    def getRow(row: Int): Array[Cell] = values(row)
    def getCol(col: Int): Array[Cell] = values.map(row => row(col))
    def getBlock(row: Int, col: Int): Array[Cell] = {
        val blockRowStart = row / 3
        val blockColStart = col / 3

        values.slice(blockRowStart * 3, (blockRowStart + 1) * 3)
            .flatMap(row => row.slice(blockColStart * 3, (blockColStart + 1) * 3))
    }
    def isValidCellValue(row: Int, col: Int)(trialValue: Int): Boolean = {

        val trialCell = Cell(trialValue, row, col)
        val trialBlockRow = (row % 3)
        val trialBlockCol = (col % 3)
        val trialBlockIdx = trialBlockRow * 3 + trialBlockCol

        (!getRow(row).zipWithIndex.filter((c, i) => i != row).map((c, i) => c).contains(trialCell)) &&
            (!getCol(col).zipWithIndex.filter((c, i) => i != col).map((c, i) => c).contains(trialCell)) &&
            (!getBlock(row, col).zipWithIndex.filter((c, i) => i != trialBlockIdx).map((c, i) => c).contains(trialCell))

    }
    def set(row: Int, col: Int, value: Int): Either[Throwable, Unit] = {
        if isValidCellValue(row, col)(value) then {
            val curOptions = values(row)(col).options
            values(row)(col) = Cell(value, row, col, options = curOptions)

            Right(())

        } else {
            Left(RuntimeException("Invalid value"))
        }
    }

    def valid: Boolean = getCellData.forall(c => isValidCellValue(c.row, c.col)(c.value))
}

@tailrec
def initializeGrid(grid: Grid, data: List[CellData]): Grid = {
    data match {
        case h::t => {
            grid.values(h.row)(h.col) = Cell(value=h.value, row=h.row, col=h.col)
            initializeGrid(grid, t)
        }
        case Nil => grid
    }
}

//def generateGrid(grid: Grid): Grid = {
//
//    def go(grid: Grid, iter: Int, maxIter: Int = 500): Grid = {
//        if ((!grid.isComplete) && (iter < maxIter)) then {
//
//        } else {
//            grid
//        }
//    }
//
//}

@main def main(): Unit =
    val g3 = initializeGrid(Grid(), List(CellData(1,1,2), CellData(2,2,3)))

    println(g3.blockWidth)
    println(g3.solvable)
    g3.print()

    println(g3.getCellData)

    println(g3.getRow(0).mkString(","))
    println(g3.getCol(2).mkString(","))
    println(g3.getCol(2).contains(Cell(0, 0, 3)))
    println(g3.getCol(2).contains(Cell(0, 0, 2)))
    g3.set(3,3,6)
    g3.print()
    println(g3.valid)

    println(3%3)
//    for (row <- g3.values) {
//        println(row.map(_.value).mkString(" | "))
//    }

