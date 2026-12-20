package munit

import munit.internal.console.Printers

class Clues(val values: List[Clue[?]]) {
  override def toString(): String = Printers.print(this)
}
