package net.metrosystems.ufm.generalparameter.entity

import java.sql.ResultSet

import scala.annotation.serializable
import scala.collection.mutable.ListBuffer

import net.metrosystems.base.persistence.DBGlue
import net.metrosystems.base.util.StateChangeType
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.RootApp

/** 
 * PAXDSupplierTabPanel related Glue class
 */
@serializable
class PAXDSupplierTabGlue extends DBGlue[PAXDSupplierEntity] {
	
	def defaultMapping = (rs: ResultSet) => PAXDSupplierEntity(Some(rs.getInt("LIEF_NR")), Some(rs.getString("MATCH_NAME")))
 	def load(id: Int) = loadAll.head
 	
 	/**
 	 * To load all PAXD suppliers
 	 */
  def loadAll() = {
		try {
		    var result = _load("select lifno.LIEF_NR, lifname.MATCH_NAME from ZB_T_PAXD_LIEFERANTEN_XD lifno, LI_LIEFERANT lifname where lifno.lief_nr = lifname.lief_nr ", Nil)
			
		    /* Get the newly added paxd suppliers, and add to the existing list if they are not already exists */
			val newPaxdSupp = _load("select lifno.LIEF_NR, lifname.MATCH_NAME from zb_t_neue_paxd_lieferanten_xd lifno, LI_LIEFERANT lifname where lifno.lief_nr = lifname.lief_nr ", Nil)			
			val existPaxdSuppNos = result.map(_.supplierNo)
			newPaxdSupp.foreach(newEle => if(!existPaxdSuppNos.contains(newEle.supplierNo)) {
			  newEle.setAsNew
			  result = result.+:(newEle)
			})			
			result = result.sortWith((a, b) => (a.supplierNo < b.supplierNo))
			result
		} catch {
			case sqlE: Exception => {
				log.error("Load all PAXD Supplier is failed:" ,sqlE)
				throw sqlE
			}
			case e: Exception => {
				log.error("Load all PAXD Supplier is failed:" ,e)
				throw e
			}	
		}
	}//end of loadAll
	
	/**
 	 * To save the given PAXD supplier
 	 */
  def save(entity: PAXDSupplierEntity) = {
  	try {
  		//_save("insert into ZB_T_PAXD_LIEFERANTEN_XD (LIEF_NR)  values ( ? )", List(entity.supplierNo))
  	  _save("insert into zb_t_neue_paxd_lieferanten_xd (LIEF_NR)  values ( ? )", List(entity.supplierNo))
  	} catch {
			case sqlE: Exception => {
				log.error("Save PAXD Supplier is failed: for supplier[" + entity.supplierNo  + "]" ,sqlE)
				throw sqlE
			}
			case e: Exception => {
				log.error("Save PAXD Supplier is failed: for supplier[" + entity.supplierNo  + "]" ,e)
				throw e
			}	
		}
  }//end of save
  def update(entity: PAXDSupplierEntity) = {}
		
	/**
	 * To validate the given supplier
	 * @return true - If supplier is valid otherwise false.
	 */
	def isValidSupplier(paxdSupp: PAXDSupplierEntity): Boolean = {
		var isValid = false		
		var query: String = ""	
			
	  try {	  	
			log.info(" Requested for validation supplier No:" + paxdSupp.supplierNo + " amd Name:" + paxdSupp.supplierName )				
			if(paxdSupp.supplierNo != 0 && !paxdSupp.supplierName.equals("")) {
				query = "select LIEF_NR, MATCH_NAME from LI_LIEFERANT where LIEF_NR = ? and MATCH_NAME = ? "
				if(_load(query, List(paxdSupp.supplierNo, paxdSupp.supplierName)).size > 0) isValid = true								
			} else if(paxdSupp.supplierNo != 0 && paxdSupp.supplierName.equals("") ) {
				query = "select LIEF_NR, MATCH_NAME from LI_LIEFERANT where LIEF_NR = ? "
				if(_load(query, List(paxdSupp.supplierNo)).size > 0) isValid = true
			} else if(paxdSupp.supplierNo == 0 && !paxdSupp.supplierName.equals("") ) {
				query = "select LIEF_NR, MATCH_NAME from LI_LIEFERANT where MATCH_NAME = ? "
				if(_load(query, List(paxdSupp.supplierName)).size > 0) isValid = true
			} else {
				log.error("Not a valid parameter to validate the supplier")
			}
		} catch {
			case sqlE: Exception => {
				log.error("Validation of suppler is failed:" ,sqlE)
				throw sqlE
			}
			case e: Exception => {
				log.error("Validation of suppler is failed:" ,e)
				throw e
			}	
		} finally {
			log.info(" Sataus of supplier validation:" + isValid )
		}//end of try
		
		isValid	
	}//end of load
	
	/**
	 * To delete the supplier using the given supplier number 
	 */
	def deleteSupplier(suppNo: Int): Boolean = {
		var isDeleted: Boolean = false
		val con = RootApp.datasource.getConnection()				
		try {
		    /* Delete new paxd supplier from zb_t_neue_paxd_lieferanten_xd first*/
			deleteNewSupplier(suppNo)
			
			val stmnt = con.prepareStatement("Delete from ZB_T_PAXD_LIEFERANTEN_XD where LIEF_NR = ? ")
			stmnt.setInt(1, suppNo)
			stmnt.executeUpdate()			
			isDeleted = true
		} catch {
			case sqlE: Exception => {
				log.error("Delete from ZB_T_PAXD_LIEFERANTEN_XD where LIEF_NR = " + suppNo) 
				log.error("Delete suppler is failed:" ,sqlE)
				throw sqlE
			}
			case e: Exception => {
				log.error("Delete from ZB_T_PAXD_LIEFERANTEN_XD where LIEF_NR = " + suppNo)
				log.error("Delete suppler is failed:" ,e)
				throw e
			}			
		} finally {
			if (con != null) con.close()
		}//end of try//end of try
		
		isDeleted				
	}//end of deleteSupplier
	
	/**
	 * To delete the supplier using the given supplier number 
	 */
	def deleteNewSupplier(suppNo: Int): Boolean = {
		var isDeleted: Boolean = false
		val con = RootApp.datasource.getConnection()				
		try {
			val stmnt = con.prepareStatement("Delete from zb_t_neue_paxd_lieferanten_xd where LIEF_NR = ? ")
			stmnt.setInt(1, suppNo)
			stmnt.executeUpdate()			
			isDeleted = true
		} catch {
			case sqlE: Exception => {
				log.error("Delete from ZB_T_PAXD_LIEFERANTEN_XD where LIEF_NR = " + suppNo) 
				log.error("Delete suppler is failed:" ,sqlE)
				throw sqlE
			}
			case e: Exception => {
				log.error("Delete from ZB_T_PAXD_LIEFERANTEN_XD where LIEF_NR = " + suppNo)
				log.error("Delete suppler is failed:" ,e)
				throw e
			}			
		} finally {
			if (con != null) con.close()
		}//end of try//end of try
		
		isDeleted				
	}//end of deleteSupplier
	
	/**
	 * To Add/Delete the given list of PAXD supplier given state change type 
	 */	
  def doSync(liPaxdSup: ListBuffer[PAXDSupplierEntity], liDelIDs: ListBuffer[Int]):StringBuffer = {
		var sb = new StringBuffer
				
		try {
			for(paxdSupID <- liDelIDs) {
				deleteSupplier(paxdSupID)
			}//end of del operation
						
			for(paxdSup <- liPaxdSup) {			
			  val changeType:StateChangeType.Value = paxdSup.getChangeType			
			  
			  /* do sync parent/puar entity */ 
			  changeType match {
					case StateChangeType.DELETE => { /* Delete operation is already done */ }				
					case StateChangeType.UPDATE => { /* No need to take of this operation */ }				
					case StateChangeType.ADD => {	save(paxdSup) }				
					case _ => {
						log.debug("Nothing to do any sync operation with this change type:" + changeType)
					}
				}//end of match case		  		  		 
			}//end of parent loop		
		} catch {			
			case e:Exception => {
				log.error("Data sync operation for PAXD supplier is failed:" ,e)
				throw e
			}
		} finally {			
			//do finally operations
		}//end of try
				
  	sb
  }//end of doSave
}//end of SteeringParamTabGlue