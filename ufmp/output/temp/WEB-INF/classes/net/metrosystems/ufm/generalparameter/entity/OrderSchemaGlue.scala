package net.metrosystems.ufm.generalparameter.entity

import java.sql.{CallableStatement, Connection, PreparedStatement, ResultSet, SQLException}
import java.text.SimpleDateFormat
import java.util.Date

import scala.annotation.serializable
import scala.collection.mutable.ListBuffer

import net.metrosystems.base.persistence.DBGlue
import net.metrosystems.base.util.DateUtil
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.RootApp

@serializable
class OrderSchemaGlue extends DBGlue[OrderSchemaEntity] {
	def defaultMapping = (rs: ResultSet) => OrderSchemaEntity (rs.getLong("ID"), rs.getDate("VALIDFROM"), rs.getDate("VALIDTO"))
	
	val OS_EXPORT_CHANGING_TYPE_NEW       = Long.box(1l)
  val OS_EXPORT_CHANGING_TYPE_EDIT      = Long.box(2l)
  val OS_EXPORT_CHANGING_TYPE_TERMINATE = Long.box(3l)
	
	
	def load(id: Int) = loadAll.head
 	
 	/**
 	 * To load all OrderSchemes
 	 */
  def loadAll() = {
		try {
		  _load("select BEST_SCHEMA_XD_ID as ID, GUELTIG_AB as VALIDFROM, GUELTIG_BIS as VALIDTO from ZB_BEST_SCHEMA_XD where gueltig_bis > TRUNC(SYSDATE)", Nil)
		} catch {
			case sqlE: Exception => {
				log.error("Load all OrderSchema is failed:" ,sqlE)
				throw sqlE
			}
			case e: Exception => {
				log.error("Load all OrderSchema is failed:" ,e)
				throw e
			}	
		}
	}//end of loadAll
	
	/**
 	 * To save the given PAXD supplier
 	 */
  def save(entity: OrderSchemaEntity) = {}
  def update(entity: OrderSchemaEntity) = {}
  
  /**
	 * To do the order schema export,
	 * Note: Triggered from StreeringPramTabPanel
	 */
	def doOrderSchemeExport(): Boolean = {
		var result = false
		/* Get the connection to maintain it in a single transaction */
		val con = RootApp.datasource.getConnection()
		con.setAutoCommit(false)
		try {
			/* To load all order schemas */
			val liOS = loadAll() //List(getTempOSEntity) //
			val now = new Date();
			for (os <- liOS) {
				val osArtSLIDs    = loadValues(os.id, sbOsArtSLIDs, con)
				val osLTConfigIDs = loadValues(os.id, sbOsLtConfigIds, con)

				if (os.validFrom != null && (os.validFrom.before(now) || DateUtil.isSameDay(os.validFrom, now))) {
					exportOrderScheme(os.id, os.validFrom, os.validTo, OS_EXPORT_CHANGING_TYPE_TERMINATE, osArtSLIDs, osLTConfigIDs, null, con);
					exportOrderScheme(os.id, DateUtil.getNextDayDate(), os.validTo, OS_EXPORT_CHANGING_TYPE_NEW, osArtSLIDs, osLTConfigIDs, null, con);
				} else {
					exportOrderScheme(os.id, os.validFrom, os.validTo, OS_EXPORT_CHANGING_TYPE_EDIT, osArtSLIDs, osLTConfigIDs, null, con);
				}
			}//end of order scheme list
			
		
			result = true
		} catch {
			case sqlE:SQLException => {
				result = false
				log.error("OrderSchemeExport failed:" ,sqlE)
				con.rollback()
				throw sqlE
			}
			case e: Throwable => {
				result = false
				log.error("OrderSchemeExport is failed:" ,e)
				con.rollback()
				throw e
			}
		} finally {
			log.info("OrderSchemeExport  status:" + result)			
			if (con != null) con.close()
			
		}//end of try
		result
	}//end of doOrderSchemeExport
  
  
  /**
	 * To load all all the Required Values for a given OrderSchema ID and a query.
	 * The query which is used for this method either it will be "sbOsArtSLIDs" or "sbOsLtConfigIds" 
	 */
	def loadValues(osID: Long , query: String, con: Connection): ListBuffer[Long] = {
		var liResult: ListBuffer[Long] = new ListBuffer()				
		try {			
			val pstmnt = con.prepareStatement(query)			
			pstmnt.setLong(1, osID)
			val rs = pstmnt.executeQuery()
			while (rs.next()) {
				liResult.append(rs.getLong("REQ_VALUE"))
			}//end of while			
			if(rs != null) rs.close()			
		} catch {
			case sqlE:SQLException => { 
				log.error("Load values failed for query" + query ,sqlE) 
				throw sqlE
			}
			case e:Exception => {
				log.error("Load values failed for query" + query ,e)
				throw e
			}						
		} finally {			
			/* Do finally operations if any */
		}//end of try
		
		liResult				
	} //end of loadOrderReportsParam

  /**
   * To save the cutoff times for a given PuarchaseAreaEntity
   */
  def saveTempParams(paramID: Long, liTempParam: ListBuffer[Long], con: Connection): Boolean = {
    var result = false
    try {
      if (liTempParam == null || liTempParam.size <= 0) result = true
      else {
        val pstmt = con.prepareStatement("INSERT INTO ZB_T_TEMP_PARAMETER (TEMP_PARAMETER_ID, PARAMETER_ID, INT_PARAM_1) VALUES (?, " + paramID + " , ? )")
        for (tempParam <- liTempParam) {
          pstmt.setLong(1, getNextSequenceValue(tempParamIDQuery, con))
          pstmt.setLong(2, tempParam)
          pstmt.execute()
        } //end of for.			

        result = true
      }
    } catch {
      case sqlE: SQLException => {
        log.error("saveTempParams is failed:" ,sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("saveTempParams is failed:" ,e)
        throw e
      }
    } finally {
      log.info("In OrderSchema export saveTempParams status:" + result)
    } //end of try

    result
  }//end of saveCuttOffTimes
  
  /**
   * To get the new ID of ZB_T_TEMP_PARAMETER table to insert a new record 
   * It will fetch from the sequence HBU_SEQ01
   */
  def getNextSequenceValue(query: String, con: Connection): Long = {
    var seq: Long  = -1;
		var  pstmt: PreparedStatement = null;

		try {
			if (con != null) {
				pstmt = con.prepareStatement (query)
				var rs = pstmt.executeQuery()
				if (rs.next()) seq = rs.getLong("req_seq")
			}
		} catch {
			case sqlE:SQLException => { 
				log.error("GetTempTableSequence is failed:" ,sqlE) 
				throw sqlE
			}
			case e: Throwable => {
				log.error("GetTempTableSequence is failed:" ,e)  
				throw e
			}						
		} finally {
			log.debug("getTempTableSequence ID:" + seq)			 
			if (pstmt != null) pstmt.close()
		}//end of try
		
		seq  	    	
  }//end of getTempTableSequence
	
		
   /**
	  * To do order schema export while saving the steering parameters. 
	  */
   def exportOrderScheme(osID: Long,  validFrom: Date, validTo: Date, changingType: Long,  osArtSLIDs: ListBuffer[Long], 
			osLTConfigIDs: ListBuffer[Long],  stHierNumber: Option[Long], con: Connection): Unit = {
  	 
  	  log.info("For order schema ID:" + osID + " validFrom:" + validFrom + " validTo:" + validTo + "changingType" + changingType)
  	  log.info("			  ART        Order Schema Article Sales line IDs:" + osArtSLIDs)
  	  log.info("			  CT         Order Schema LeadTime config IDs:"    + osLTConfigIDs)
  	  
  	 
      try {        
        val paramIDOSArtSLs = getNextSequenceValue(paramIDQuery, con)
        log.info("The fetched parameter ID for OS Article saleslines:" + paramIDOSArtSLs)
        saveTempParams(paramIDOSArtSLs, osArtSLIDs, con)
    
        
        val paramIDOSLTConfigIDs = getNextSequenceValue(paramIDQuery, con)
        log.info("The fetched parameter ID for OS Leadtime config IDs:" + paramIDOSLTConfigIDs)
        saveTempParams(paramIDOSLTConfigIDs, osLTConfigIDs, con)
        
        /* commit the connection to make the parameters available for 
         * procedure ZB150K01.export_152_orderscheme */
        
        var stmt:CallableStatement  = con.prepareCall("{? = call ZB150K01.export_152_orderscheme(?,?,?,?,?,?,?)}")

        /* Result */
        stmt.registerOutParameter(1, java.sql.Types.VARCHAR)
      
        /* project id */        
        stmt.setLong(2, osID);
        
       
        /* start of order scheme or null */
        if (validFrom != null) {
        	stmt.setDate(3, new java.sql.Date(validFrom.getTime()))
        } else {
        	stmt.setDate(3, null);
        }
       
        /* end of order scheme, or null */
        if (validTo != null) {
        	stmt.setDate(4, new java.sql.Date(validTo.getTime()));
        } else {
        	stmt.setDate(4, null);
        }
        
        /* Order scheme changing type (new or edit or terminate or delete) */        
        stmt.setLong(5, changingType)
        
        
        /* temporaryParameterID for order scheme-article-sales lines */
        stmt.setLong(6, paramIDOSArtSLs);
        
        /* temporaryParameterID for order scheme-leadtime-configs */
  	  	stmt.setLong(7, paramIDOSLTConfigIDs);
  	  	
  	  	/* parameter to export the data for only the given storeHierarchyNumber */  	  	
  	  	stmt.setLong(8, -1);
  	  	
        stmt.execute();
        
        // get result
        var res = stmt.getString(1);  
        
        // result is not null, an exception occurred
        if (res != null) {
        	throw new Exception("OrderSchema export has failed with procedure(ZB150K01.export_152_orderscheme):" + res);
        }
     } catch {    	 
    	 case e: Exception => throw e;
     }
   }//end of exportOrderscheme	
  	
  /* Query to get All OrderScheme article saleslineIDs for a given OrderSchema */
  var sbOsArtSLIDs ="""
SELECT osasl.BEST_SCHEMA_ART_VL_XD_ID as REQ_VALUE FROM ZB_BEST_SCHEMA_ART_VL_XD osasl, ZB_BEST_SCHEMA_ARTIKEL_XD osa, ZB_BEST_SCHEMA_XD os
    where osasl.BEST_SCHEMA_ARTIKEL_XD_ID = osa.BEST_SCHEMA_ARTIKEL_XD_ID 
      and osasl.BEST_SCHEMA_GRP_VL_XD_ID = os.BEST_SCHEMA_GRP_XD_ID 
      and os.BEST_SCHEMA_XD_ID = ? 
"""
  
  /* Query to get All OrderScheme LeadtimeConfigIDs for a given OrderScheme */
  var sbOsLtConfigIds ="""
SELECT oshlw.BEST_SCHEMA_HIER_LIEF_WO_XD_ID as REQ_VALUE FROM ZB_BEST_SCHEMA_HIER_LIEF_WO_XD oshlw, ZB_BEST_SCHEMA_XD os
    where oshlw.BEST_SCHEMA_XD_ID = os.BEST_SCHEMA_XD_ID
    and os.BEST_SCHEMA_XD_ID = ?  
"""	
  
  /* Query to get the TEMP_PARAMETER_ID of ZB_T_TEMP_PARAMETER table*/	
  var tempParamIDQuery = "select HBU_SEQ01.nextVal as req_seq from dual" 	
  	
  /* Query to get the PARAMETER_ID of ZB_T_TEMP_PARAMETER table*/	
  var paramIDQuery = "SELECT HBV_SEQ01.NEXTVAL as req_seq FROM dual"
 
  	
  /**
   * This method is for testing, remove it later
   */	
  def getTempOSEntity:OrderSchemaEntity = {  	
  	var sdf = new SimpleDateFormat("yyyy-MM-dd"); 
  	var d1 = sdf.parse("2010-12-10"); 
  	var d2 = sdf.parse("2949-01-01");
  	
  	var ose = new OrderSchemaEntity(1112, d1, d2)
  	ose  	
  }  
}//end of SteeringParamTabGlue

