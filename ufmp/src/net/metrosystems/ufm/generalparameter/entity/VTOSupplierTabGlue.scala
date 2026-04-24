package net.metrosystems.ufm.generalparameter.entity

import net.metrosystems.base.util.DateUtil
import java.sql.ResultSet
import scala.annotation.serializable
import scala.collection.mutable.ListBuffer
import net.metrosystems.base.persistence.DBGlue
import net.metrosystems.base.util.StateChangeType
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.RootApp
import akka.actor.RootActorPath
import net.metrosystems.base.web.RootAppConstants
import java.util.Date
import java.sql.Connection
import java.sql.PreparedStatement


/** 
 * PAXDSupplierTabPanel related Glue class
 */
@serializable
class VTOSupplierTabGlue(loggedInUserId: String) extends DBGlue[VTOSupplierEntity] {
  
  def defaultMapping = (rs: ResultSet) => {
  val entity =  VTOSupplierEntity(Some(rs.getInt("LIEF_NR")),
                      Some(rs.getString("MATCH_NAME")),
                      Some(rs.getString("SUPP_TYPE")),
                      Some(""))
                      if(rs.getInt("WS_KZ") == 1) entity.webserviceCheck = true else entity.webserviceCheck = false                     
   entity
  }
  def load(id: Int) = loadAll.head
  
  /**
   * To load all VTO suppliers
   */
  def loadAll() = {
   
    try {
        var result = _load("select lifno.LIEF_NR, lifname.MATCH_NAME,lifno.SUPP_TYPE ,lifno.FILE_IDENTIFIER, lifno.WS_KZ from zb_supplier lifno, LI_LIEFERANT lifname where 1=1  and    lifno.lief_nr = lifname.lief_nr ", Nil)
      result = result.sortWith((a, b) => (a.supplierNo < b.supplierNo))

      result
    } catch {
      case sqlE: Exception => {
        log.error("Load all VTO Supplier is failed:" ,sqlE)
        throw sqlE
      }
      case e: Exception => {
        log.error("Load all VTO Supplier is failed:" ,e)
        throw e
      } 
    }
  } //end of loadAll  
  
  
  /*Load all supplier list */
  def getSupplierList(suppNo:Int,suppName:String,TradeType:String) = {
     var supList = ListBuffer[VTOSuppResultEntity]()
    try {
      val qry ="select supp.LIEF_NR, supp.MATCH_NAME, 'VTO' as SUPP_TYPE, 0 as ws_kz from LI_LIEFERANT supp  where 1=1 "  +getSuppSerchQry(suppNo,suppName) 
      var result = _load(qry, Nil)
      result = result.sortWith((a, b) => (a.supplierNo < b.supplierNo))
    result.foreach( ele =>{
        supList.append(VTOSuppResultEntity(ele.supplierNo,ele.supplierName))
      } )
      
      supList
    } catch {
      case sqlE: Exception => {
        log.error("Load all  Supplier is failed:" ,sqlE)
        throw sqlE
      }
      case e: Exception => {
        log.error("Load all  Supplier is failed:" ,e)
        throw e
      }
    }

  }
  
    def getSuppSerchQry(suppNo:Int,suppName:String)  = {
    var qry = if (suppNo.toInt != 0) getArtSuppQryHeadWhereClause(suppNo) 
               else getArtSuppNameQryHeadWhereClause(suppName)
        qry            
  } // end getArtSuppSerchQry 
def getArtSuppQryHeadWhereClause(suppNo: Int) = { " and to_number(supp.LIEF_NR) in (" + suppNo + ") " }
def getArtSuppNameQryHeadWhereClause(suppName:String) = { " and supp.match_name LIKE '" + suppName + "'" }  
  
  
  /**
   * To save the given VTO supplier
   */
  def save(entity: VTOSupplierEntity) = {
    try {
      _save("insert into zb_supplier (lief_nr,supp_type,erst_pers_nr,erst_dat,aend_pers_nr,letz_aend_dat,FILE_IDENTIFIER,ws_kz)  values ( ?,?,?,?,?,?,?,?)", List(entity.supplierNo,entity.tradingOffice,loggedInUserId,DateUtil.utilDateToSqlTimestamp(new Date()),loggedInUserId,DateUtil.utilDateToSqlTimestamp(new Date()),entity.fileidentifier,if(entity.webserviceCheck == true)1 else 0))
    } catch {
      case sqlE: Exception => {
        log.error("Save VTO Supplier is failed: for supplier[" + entity.supplierNo  + "]" ,sqlE)
        throw sqlE
      }
      case e: Exception => {
        log.error("Save VTO Supplier is failed: for supplier[" + entity.supplierNo  + "]" ,e)
        throw e
      } 
    }  
  }//end of save
 
    
  /**
   * To validate the given supplier
   * @return true - If supplier is valid otherwise false.
   */
  def isValidSupplier(paxdSupp: VTOSupplierEntity): Boolean = {
    var isValid = false   
    var query: String = ""  
      
    try {     
      log.info(" Requested for validation supplier No:" + paxdSupp.supplierNo + " amd Name:" + paxdSupp.supplierName )        
      if(paxdSupp.supplierNo != 0 && !paxdSupp.supplierName.equals("")) {
        query = "select LIEF_NR, MATCH_NAME,'VTO' as SUPP_TYPE, 0 as ws_kz from LI_LIEFERANT where LIEF_NR = ? and MATCH_NAME = ? "
        if(_load(query, List(paxdSupp.supplierNo, paxdSupp.supplierName)).size > 0) isValid = true                
      } else if(paxdSupp.supplierNo != 0 && paxdSupp.supplierName.equals("") ) {
        query = "select LIEF_NR, MATCH_NAME,'VTO' as SUPP_TYPE, 0 as ws_kz from LI_LIEFERANT where LIEF_NR = ? "
        if(_load(query, List(paxdSupp.supplierNo)).size > 0) isValid = true
      } else if(paxdSupp.supplierNo == 0 && !paxdSupp.supplierName.equals("") ) {
        query = "select LIEF_NR, MATCH_NAME,'VTO' as SUPP_TYPE, 0 as ws_kz from LI_LIEFERANT where MATCH_NAME = ? "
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
  
   // check for the logistic supplier.Logistic supplier not allowed as a commercial supplier 
  def isLogisticSupplier(paxdSupp: VTOSupplierEntity): Boolean = {
    var isValid = false   
    var query: String = ""  
      
    try {     
      log.info(" Requested for validation of Logistic  supplier No:" + paxdSupp.supplierNo + " amd Name:" + paxdSupp.supplierName +"and TradingType:" +paxdSupp.tradingOffice)        
      if(paxdSupp.supplierNo != 0 ) {
        query = "select LIEF_NR, lager_name  as  MATCH_NAME ,'VTO' as SUPP_TYPE from zb_laeger where LIEF_NR = ? "
        if(_load(query, List(paxdSupp.supplierNo)).size > 0) isValid = true
      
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
  def deleteSupplier(suppNo: Int,con:Connection): Boolean = {
    var isDeleted: Boolean = false
    try {
      val stmnt = con.prepareStatement("Delete from zb_supplier where 1=1   and  LIEF_NR = ? " )
      stmnt.setInt(1, suppNo)
      stmnt.executeUpdate()     
      isDeleted = true
    } catch {
      case sqlE: Exception => {
        log.error("Delete from zb_supplier where 1=1  and  LIEF_NR = " + suppNo) 
        log.error("Delete suppler is failed:" ,sqlE)
        throw sqlE
      }
      case e: Exception => {
        log.error("Delete from zb_supplier where 1=1 and   supp_type =  '" +RootAppConstants.VTO_SUPP_TYPE +"' and  LIEF_NR = " + suppNo)
        log.error("Delete suppler is failed:" ,e)
        throw e
      }     
    } finally {
    }//end of try//end of try
    
    isDeleted       
  }//end of deleteSupplier
  
  /* if supplier order delivery day is expired then return true. else return false
   * if retrun true supplier will be deleted as a VTO supplier 
   * 
   * */
  def isSuppOrdExpired(suppNo: Int,con:Connection ): Boolean = {
    var isOrdExpired: Boolean = true
    var rs: java.sql.ResultSet = null
    var pStmt:java.sql.PreparedStatement=null
    try {
      pStmt = con.prepareStatement("select count(*)  as cnt from zb_bestellung where 1=1 and liefer_dat>=trunc(sysdate) and bestell_typ in ('" + RootAppConstants.STOC_TYP + "','" + RootAppConstants.DSD_TYP + "','" + RootAppConstants.BBSU_TYP + "','" + RootAppConstants.RUSU_TYP + "' )   and bestell_status in (  '" + RootAppConstants.STATUS_EXP + "' , '" + RootAppConstants.UPDATE_MODE_DAT + "'  )  and lief_nr =  ? " )
      pStmt.setInt(1, suppNo)
      rs = pStmt.executeQuery() 
      while (rs.next()) {     
        if (rs.getInt("cnt") > 0 )  isOrdExpired = false  
        }//end of while      
    } catch {
      case sqlE: Exception => {
        log.error("isSuppOrdExpired() failed:" ,sqlE)
        throw sqlE
      }
      case e: Exception => {
        log.error("isSuppOrdExpired() failed:" ,e)
        throw e
      }     
    } finally {
      if (rs != null) rs.close()
      if (pStmt != null) pStmt.close()
    }//end of try//end of try
    
    isOrdExpired       
  }//end of isSuppOrdExpired
  
  
  
  /**
   * To Add/Delete the given list of VTO supplier given state change type 
   */ 
  def doSync(liVTOSup: ListBuffer[VTOSupplierEntity], liDelIDs: ListBuffer[Int]):StringBuffer = {
    var sb = new StringBuffer
    val con = RootApp.datasource.getConnection() 
    try {
      
      for(vtoSupID <- liDelIDs) {
        var isOrdExpired= isSuppOrdExpired(vtoSupID,con)
        if(isOrdExpired) deleteSupplier(vtoSupID,con) else sb.append(vtoSupID+";")
        
      }//end of del operation
            
      for(vtoSup <- liVTOSup) {     
        val changeType:StateChangeType.Value = vtoSup.getChangeType      
        
        /* do sync parent/puar entity */ 
        changeType match {
          case StateChangeType.DELETE => { /* Delete operation is already done */ }       
          case StateChangeType.UPDATE => { /*No update method*/ }        
          case StateChangeType.ADD => { save(vtoSup) }       
          case _ => {
            log.debug("Nothing to do any sync operation with this change type:" + changeType)
          }
        }//end of match case                 
      }//end of parent loop   
    } catch {     
      case e:Exception => {
        log.error("Data sync operation for VTO supplier is failed:" ,e)
        throw e
      }
    } finally {     
      if (con != null) con.close()
    }//end of try
        
    sb
  }//end of doSave
  
}//end of SteeringParamTabGlue