package net.metrosystems.ufm.supplierassignment.entity
import scala.collection.mutable.ListBuffer
import net.metrosystems.base.util.UFMLogger.log

case class ArtExchangeFilterEntity (var sgNo : Option[Int]
    								, var artNo : Option[String]
    								, var varNo : Option[Int]
    								, var articleDescription : Option[String]) {

  /**
   * get the article numbers as a list as Strings
   * If Option artNo is None then return an empty list 
   */
  
  def getArticleNumberList () : List[String] = {
		  if (artNo.isDefined && artNo.get.contains("%")) List() // we cannot translate a part of a number to a full number therefore returning null 
		  else if (artNo.isDefined) {
		    // the number is defined and it does not contain a % so it either is a pure number or it is a number with > >= < =< = in front of it
		    // or there are several numbers separated by ; 
		    // so just remove all > < = and call the split method on it
		    var tempArtNo = artNo.get.replace(">","")
		    tempArtNo.replace("<","")
		    tempArtNo.replace("=","")
		    artNo.get.split(";").toList 
		  } else List() // it was not defined therefore return an empty list
  }
  
  /**
   * get article numbers as a list as Integers
   * If Option artNo is None then return an empty list
   */
  def getArticleNumberListAsInt : List[Int] = {
    val result : ListBuffer[Int] = ListBuffer()
    getArticleNumberList().foreach(s => result.append(s.toInt))
    result.toList
  }
  
  def setArticleNumber (intList : List[Int]) = {
    artNo = Option(intList.addString(new StringBuilder(),";").toString())
  }
  override def toString () : String = "ArtExchangeFilterEntity - SGNo:"+sgNo+" / artNo:"+artNo+" / VarNo: "+varNo+" articleDescription: "+articleDescription 
}