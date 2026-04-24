package net.metrosystems.base.util.reporting

import java.util.Date
/*
 * Parameters:
 * 	content -> Content to be shown in a cell
 * 	dataType -> determined automatically , needs only to be inputed if you want a specific one which is noch the obvious data type
 *	styleId -> The style which should be applied listed in the reports head part
 *	index -> The cell id, if you want to put the cell into a specific location
 *	merge across -> Combine several cells into one big cell 
 *			way to input: current cell + x where x is inputed as option
 *			so to combine to cells you need to input Some(1)
 *	filterablecell -> only if header and footer contain filter information and this cell is part of the filter
 *
 */
class Cell(	content: Any, 
			dataType: Option[String] = None,
  			styleID: Option[String] = None, 
  			index: Option[Int] = None, 
  			mergeAcross: Option[Int] = None,
  			filterableCell: Boolean = false) {
  val data = (dataType.map(f=> determineDataByTypeString(f, content)).getOrElse(determineDataByContent(content))).xml.trim()

  def determineDataByTypeString(str: String, content: Any): Data =
    str.toUpperCase() match {
      case "STRING" => new StringData(content.toString())
      case "DATE" => new DateTimeData(content.toString())
      case "NUMBER" => new NumberData(content.toString())
      case "BOOLEAN" => new BooleanData(content.toString())
   	}

   def determineDataByContent(content: Any): Data =
    content match {
      case s: String => new StringData(content.toString())
      case d: Date => new DateTimeData(d.toString())     
      case i: Int => new NumberData(i)
      case f: Float => new NumberData(f)
      case d: Double => new NumberData(d)
      case b: Boolean => new BooleanData(b.toString)
      case _ => new StringData("")
   }

  val ss_StyleID = styleID.map(f => """ss:StyleID="XX" """.replace("XX", f)).getOrElse("")
  val ss_Index = index.map(i => """ss:Index="XX" """.replace("XX", i.toString)).getOrElse("")
  val ss_MergeAcross = mergeAcross.map(i => """ss:MergeAcross="XX" """.replace("XX", i.toString)).getOrElse("")
  val filterable = if(filterableCell) {"""<Named Cell ss:Name="_FilterDatabase"/>"""} else {""} 
  
  // output of the regular cell xml syntax which is expected by excel
  def xml = {
    var xmlString = "<Cell"
    if(mergeAcross != None) xmlString += " " + ss_MergeAcross
    if(styleID != None) xmlString += " " + ss_StyleID
    xmlString += ">"
    xmlString += data + " "
    if(filterableCell) xmlString += filterable
    xmlString += "</Cell>\n"
    xmlString
  }
//  val xml = "<Cell $ss_MergeAcross $ss_StyleID $ss_StyleID >$data $filterable</Cell>"
}

//<!-- Data Classes -->

abstract class Data {
      val content: String
      val dataType: String
      def xml = """<Data ss:Type="DATATYPE">CONTENT</Data>""".replace("DATATYPE", dataType).replace("CONTENT",content)
}

class StringData(val content: String) extends Data {
  val dataType="String"
}

class NumberData(val content: String) extends Data {
      val dataType="Number"
        
      def this(contNumb: Int) = this(contNumb.toString())
      def this(contNumb: Float) = this(contNumb.toString())
      def this(contNumb: Double) = this(contNumb.toString())

}

class DateTimeData(val content: String) extends Data {
      val dataType="DateTime"

}

class BooleanData(val content: String) extends Data {
  
  def this(bolval: Boolean) =this(bolval.toString)
  val dataType="Boolean"

}

 


  