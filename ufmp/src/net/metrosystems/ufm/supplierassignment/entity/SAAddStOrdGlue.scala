package net.metrosystems.ufm.supplierassignment.entity

import net.metrosystems.base.persistence.DBGlue
import net.metrosystems.base.util.UFMLogger.log
import java.sql.ResultSet
import scala.collection.mutable.ListBuffer

@serializable
class SAAddStOrdGlue(selArtEnty: SADCEntity) extends DBGlue[SAAddStOrdRsltEntity] {
	log.debug("call SA Suplr Srch Glue")

  def defaultMapping = (rs: ResultSet) => SAAddStOrdRsltEntity(rs.getInt("artNo"),
    rs.getDate("art_bez"), rs.getString(""))

  def load(id: Int) = _load("", List(id)).head
  def save(entitiy: SAAddStOrdRsltEntity) = {}
  def update(entity: SAAddStOrdRsltEntity) = {}
  def loadAll = _load("", Nil)
  
  var utilGlue:Option[SAUtilGlue] = None
  
  def getStOrdList():ListBuffer[SAAddStOrdRsltEntity] = {
    val rsltEnty = ListBuffer[SAAddStOrdRsltEntity]()
    
    rsltEnty
  }
  
}