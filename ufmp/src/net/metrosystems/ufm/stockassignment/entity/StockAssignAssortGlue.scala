package net.metrosystems.ufm.stockassignment.entity

import java.sql.ResultSet
import java.sql.SQLException

import scala.annotation.serializable
import scala.collection.mutable.ListBuffer

import net.metrosystems.base.persistence.DBGlue
import net.metrosystems.base.web.RootApp
import net.metrosystems.ufm.common.masterdata.AssortmentEntity
//import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.util.UFMLogger
import StockAssignAssortGlue.log 

object StockAssignAssortGlue {
	val log = UFMLogger.namedLog(classOf[StockAssignAssortGlue].getCanonicalName())	
}

@serializable
class StockAssignAssortGlue extends DBGlue[AssortmentEntity]  {
	def defaultMapping = (rs: ResultSet) => new AssortmentEntity(rs.getInt("PROJEKT_XD_ID"),rs.getString("ASSORT_NAME"), rs.getInt("PUAR"), rs.getInt("ASSORT_TYPE"))
	def load(id: Int) = _load("SELECT distinct PROJEKT_XD_ID, ASSORT_NAME, PUAR, ASSORT_TYPE FROM ZB_ASSORTMENT_FILTER_VIEW WHERE PROJEKT_XD_ID=?", List(id)).head
	def loadAll() =  _load("SELECT distinct PROJEKT_XD_ID,  ASSORT_NAME, PUAR, ASSORT_TYPE FROM ZB_ASSORTMENT_FILTER_VIEW WHERE ASSORT_TYPE = 2", Nil)
	def getAllAssortments() = _load(allAssortmetQry, Nil)
	
	def save() = {}
	def save(entitiy: AssortmentEntity) = {}
  def update(entity: AssortmentEntity) = {}
    
  def getAssortmentEntity(prjid: Int): ListBuffer[AssortmentEntity] = {
		var asstEntyLb: ListBuffer[AssortmentEntity] = new ListBuffer()
		val con = RootApp.datasource.getConnection()				
		try {
			/* To fetch the projekt details */
			val projektDetailsFetchQuery = "SELECT distinct PROJEKT_XD_ID, ASSORT_NAME, PUAR, ASSORT_TYPE FROM ZB_ASSORTMENT_FILTER_VIEW WHERE PROJEKT_XD_ID=?"
			val pstmt = con.prepareStatement(projektDetailsFetchQuery)
			pstmt.setInt(1, prjid)
			val rs = pstmt.executeQuery()			
			while (rs.next()) {
				var prjID = rs.getInt("PROJEKT_XD_ID")
				var asstName = rs.getString("ASSORT_NAME")
				var puar = rs.getInt("PUAR")
				var asstType = rs.getInt("ASSORT_TYPE")
				asstEntyLb+=(new AssortmentEntity(prjID,asstName,puar,asstType))
			}//end of while
			
			if(rs != null) rs.close()
		} catch {
			case sqlE:SQLException => { 
				log.error("Getting assortment failed for the parms[ projekt ID:" + prjid + "]" ,sqlE) 				
				throw sqlE
			}
			case e: Throwable => {
				log.error("Getting assortment failed for the parms[ projekt ID:" + prjid + "]" ,e) 				
				throw e
			}
		} finally {			
			if (con != null) con.close()
		}//end of try		
		return asstEntyLb
	}//end of getAssortmentEntity  
  
  
  def getIsAssortmentPushThroughAndWsExport(prjid: Int): (Boolean,Boolean) = {
	val con = RootApp.datasource.getConnection()	
		var isPush_ThroughAndWS_Exp = (false,false)
		try {
			/* To fetch the projekt details */
				val pstmt = con.prepareStatement("SELECT push_through,WS_EXPORT FROM ZB_PROJEKTE_XD WHERE PROJEKT_XD_ID=?")
			pstmt.setInt(1, prjid)
			val rs = pstmt.executeQuery()			
			while (rs.next()) {
				 isPush_ThroughAndWS_Exp = (rs.getBoolean("push_through"),rs.getBoolean("WS_EXPORT"))
				
			}//end of while
			
			if(rs != null) rs.close()
		} catch {
			case sqlE:SQLException => { 
				log.error("Getting getIsAssortmentPushThrough" + prjid + "]" ,sqlE) 				
				throw sqlE
			}
			case e: Throwable => {
				log.error("Getting getIsAssortmentPushThrough" + prjid + "]" ,e) 				
				throw e
			}
		} finally {			
			if (con != null) con.close()
		}//end of try		
		isPush_ThroughAndWS_Exp
	}//end of getIsAssortmentPushThrough 
  
  val allAssortmetQry = """ 
select PROJEKT_XD_ID, projekt_name ASSORT_NAME, eksg PUAR, kz_sortiment_typ ASSORT_TYPE from zb_projekte_xd a, zb_eksg_xd b  
where kz_sortiment_typ=2 and a.status <> 'CLO'and a.eksg_xd_id=b.eksg_xd_id"""
}



