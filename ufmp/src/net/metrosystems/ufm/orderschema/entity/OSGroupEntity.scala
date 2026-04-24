package net.metrosystems.ufm.orderschema.entity

import scala.annotation.serializable
import scala.collection.mutable.ListBuffer
import net.metrosystems.base.persistence.Persistable
import net.metrosystems.base.util.{StateChange, StateChangeType}
import net.metrosystems.base.util.DateUtil

@serializable
case class OSGroupEntity(var _id: Option[Int] = None, var _name: String, var _puar_id: Option[Int]) extends Persistable[OSGroupEntity] with StateChange {
  val tablename = "ZB_BEST_SCHEMA_GRP_XD"      
  val isNew = false  
  var osGlue = new OSGlue()
  lazy val _lbDefs = osGlue.loadOSDefs(this.disID)
  var puar:Int = _
  var selectedDefID:Option[Int] = None
 // var rowId = 0 
  
  var _disId = ""
  def disID = {
    _id match {
      case Some(i: Int) => i.toString
      case _ => ""
    }
  }
  
  def name =  _name
  def name_=(s: String): Unit = {
    setChangeType(StateChangeType.UPDATE)
	_name = s
  }
  
  def puar_id = _puar_id
  def puar_id_=(i: Option[Int]): Unit = {		
    _puar_id = i
  }
  
  def lbDefs = _lbDefs
  def lbDefs_=(lb: ListBuffer[OSGroupDefEntity]): Unit = {  
    _lbDefs.clear()
    _lbDefs.appendAll(lb)
  }
  
  /**
   * To get the selected OSGroupDefEntity 
   */
  def getSelectedDef(): Option[OSGroupDefEntity] = {
    var selDef: Option[OSGroupDefEntity] = None
    if (lbDefs.size > 0) {
      if (selectedDefID == None) selDef = Some(lbDefs(0))
      else {
        val selDefLi = lbDefs.filter(_._id.get == selectedDefID.get)
        if (selDefLi.size > 0) selDef = Some(selDefLi(0))
      }
    }//end of existence check.
    selDef
  }//end of getSelectedDef
  
  
  def isValidRangeDef():Boolean = {
    var result = false
    val selDefOpt = getSelectedDef
    selDefOpt match {
      case None => /* DO nothing */
      case _ =>  { 
        val selDef = selDefOpt.get
        val defValidFrom = selDef.validFrom
        val defValidTill = if(selDef.validTill == null) DateUtil.infiniteUtilDate else selDef.validTill
        result = (defValidTill.compareTo(DateUtil.today) > 0)
      } 
    }
    result 
  }//end of isFutureDef
  
  def toCSV(indent:Int):String={
    var s = ""
    for(i <- 0 until indent) s+= ";"
    s+=disID + ";" + _name + ";" + puar + "\n"
    getSelectedDef.foreach(e => s += "\n" + e.toCSV(indent+1) )
    s
  }
}//end of OSGroupEntity