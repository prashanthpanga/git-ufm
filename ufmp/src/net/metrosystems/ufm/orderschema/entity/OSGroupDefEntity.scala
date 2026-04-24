package net.metrosystems.ufm.orderschema.entity

import java.util.Date
import scala.annotation.serializable
import scala.collection.mutable.ListBuffer
import net.metrosystems.base.persistence.Persistable
import net.metrosystems.base.util.StateChange
import net.metrosystems.base.util.StateChangeType
import net.metrosystems.ufm.common.util.ValidFromTo
import net.metrosystems.ufm.orderschema.osdefinition.entity.OsDetailsArticleEntity
import net.metrosystems.base.web.RootAppConstants

@serializable
case class OSGroupDefEntity(var _id: Option[Int] = None,
  var _groupID: Option[Int] = None,
  var _groupName: String = "",
  var _comment: String = "",
  var NoholidayShift: Boolean=false,
  var _validFrom: Date = null,
  var _validTill: Date = null,
  var grpStores: ListBuffer[OSStoreEntity] = new ListBuffer(),
  var _groupType:String = "") extends Persistable[OSGroupDefEntity]
  with ValidFromTo
  with StateChange {
  var rowId = 0
  val tablename = "ZB_BEST_SCHEMA_XD"
  val isNew = false
  var _disComment = ""
  var osGlue = new OSGlue()
    
  lazy val _osStores   = if(_id == None) new ListBuffer[OSStoreEntity]()          else osGlue.getOSStores(_id.get)  
  lazy val _osArticles = if(_id == None) new ListBuffer[OsDetailsArticleEntity]() else osGlue.getOSArticles(_id.get, _validFrom)
  
  /* To get the no of assigned articles to this definition */
  var assignedArtCount = if(_id == None) None else osGlue.getNoOfAssignedArticles(_id.get)
  
  def reloadOsStores():Unit = {
    _osStores.clear()
    _osStores.appendAll(osGlue.getOSStores(_id.get.toInt))
  }
  
  def reloadOsArticles():Unit = {
    _osArticles.clear()
    _osArticles.appendAll(osGlue.getOSArticles(_id.get, _validFrom))
  }
  
  def canExport() = if(_osStores.size > 0 && _osArticles.size > 0) true else false

  var _disId = ""
  def disID = {
    _id match {
      case Some(i: Int) => i.toString
      case _ => ""
    }
  }

  def groupID = _groupID
  def groupID_=(l: Option[Int]): Unit = {
    if (_groupID == None) setChangeType(StateChangeType.ADD)
    else setChangeType(StateChangeType.UPDATE) // should NEVER happen!!!    
    _groupID = l
  }

  def comment = _comment
  def comment_=(s: String): Unit = {
    setChangeType(StateChangeType.UPDATE)
    if (s == null) _comment = ""
    else _comment = s
  }

  def validFrom = _validFrom
  def validFrom_=(d: Date): Unit = {
//    setChangeType(StateChangeType.UPDATE)
    _validFrom = d
  }

  def validTill = _validTill
  def validTill_=(d: Date): Unit = {
//    setChangeType(StateChangeType.UPDATE)
    _validTill = d
  }
  
  def osStores = _osStores
  def osStores_=(lb: ListBuffer[OSStoreEntity]): Unit = {  
    _osStores.clear()
    _osStores.appendAll(lb)
  }
  
  def osArticles = _osArticles
  def osArticles_=(lb: ListBuffer[OsDetailsArticleEntity]): Unit = {  
    _osArticles.clear()
    _osArticles.appendAll(lb)
  }
  
  /**
   * To know whether any new chaild is added.
   */
  def isChaildAdded(): Boolean = {
    var isAdded = false
    for (chaild <- grpStores) {
      if (chaild.getChangeType == StateChangeType.ADD) {
        isAdded = true
      }
    }
    isAdded
  }

  /**
   * To know whether any new chaild is added.
   */
  def isChaildDeleted(): Boolean = {
    var isDeleted = false
    for (chaild <- grpStores) {
      if (chaild.getChangeType == StateChangeType.DELETE) {
        isDeleted = true
      }
    }
    isDeleted
  }  
  
  
  def groupName = _groupName
  def groupName_=(s: String): Unit = {
    setChangeType(StateChangeType.UPDATE)
    if (s == null) _groupName = ""
    else _groupName = s
  }
  
  def groupType = _groupType
  def groupType_=(s: String): Unit = {
    setChangeType(StateChangeType.UPDATE)
    if (s == null) _groupType = ""
    else _groupType = s 
  }

  def getDBGroupType: String = {
    var result = ""
    result = groupType match {
      case null | "" => ""
      case RootAppConstants.ISLAND_TYP_UI => RootAppConstants.STATUS_ILAND
      case _ => ""
    }
    result
  }
  
  def isIslandGroup:Boolean = {
    var result = getDBGroupType match {
      case RootAppConstants.ISLAND_TYP_UI | RootAppConstants.STATUS_ILAND => true
      case _ => false
    }
    result
  }
  
  def toCSV(indent: Int):String={
    var s = ""
    for(i <- 0 until indent) s+= ";"
     s+=disID + ";"
    _groupID match {
      case Some(i: Int) => s += i.toString
      case _ => ""
    }
     s += ";" + _groupName + ";" + comment + ";" + validFrom + ";" + validTill  + "\n+++;+++;+++"
     osStores.foreach(e => s += "\n" + e.toCSV(indent + 1))
     s+=  "+++;+++;+++\n"
     osArticles.foreach(e => s += "\n" + e.toCSV(indent +1))
    s
  }
}//end of OSGroupDefEntity