package net.metrosystems.base.util.reporting

import scala.collection.mutable.ListBuffer
/*
 * Container for several cells
 * cells can be added as per one or as a list of cells
 * the xml output generetes a full row tag including the contained cells xml
 */
class Row {
	val cells = new ListBuffer[Cell]
	
	def addCell(cell:Cell){cells.append(cell)}
	def addCells(cellList: List[Cell]){cells.appendAll(cellList)}
	def getColumnCount()= cells.length
	def xml = {
	  var xmlString = "<Row>"
	  for (c <- cells){
	    xmlString += c.xml
	  }
	  xmlString += "</Row>"
	  xmlString
	}
}