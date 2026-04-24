package net.metrosystems.ufm.stockassignment.entity

import java.sql.Connection
import java.sql.ResultSet
import java.sql.SQLException
import scala.annotation.serializable
import net.metrosystems.base.persistence.DBGlue
import java.util.Date
import net.metrosystems.base.util.DateUtil
import java.sql.PreparedStatement
import net.metrosystems.base.web.RootApp
import scala.collection.mutable.ListBuffer
import java.sql.Timestamp
import net.metrosystems.base.util.DateUtil.{getLogTime, getLogDuration}
import net.metrosystems.base.util.UFMLogger
import StockAssignExportGlue.log
import java.sql.CallableStatement
import net.metrosystems.base.web.RootAppConstants
import net.metrosystems.ufm.supplierassignment.entity.SAExportEntity
import net.metrosystems.ufm.common.webservice.OBU.OBUProjEntity

object StockAssignExportGlue {
	val log = UFMLogger.namedLog(classOf[StockAssignExportGlue].getCanonicalName())	
}

@serializable 
class StockAssignExportGlue() extends DBGlue[StockAssignExportEntity] {

  def defaultMapping = (rs: ResultSet) => new StockAssignExportEntity(rs.getInt("PROJECT_XD_ID")
		  															, rs.getInt("EXP_TYP")
		  															, rs.getDate("BESTELL_DAT")
		  															, rs.getDate("LIEFER_DAT")
		  															, rs.getInt("VL_HIER_LFD")
		  															, rs.getInt("STATUS")
		  															, rs.getInt("EKSG")
		  															, rs.getInt("LIEF_NR")
		  															, rs.getInt("LAGER_LIEF_NR")
  																	 )
  def loadAll() = _load("",Nil)
  def load(id: Int) = _load("", List(id)).head  
  def save() = {}
  def save(entitiy: StockAssignExportEntity) = {}
  def update(entity: StockAssignExportEntity) = {}	
  
  
  /**
   * To insert the data into ZB_T_EXPORT_STEUERUNG_XD, 
   * as a first part of stock distribution export, 
   * after that the second will be triggered as per the scheduled DB job    
   */
  def doExport(filter: StockAssignSelectedEntity,ordType:String=null): Boolean = {
        log.info("Start: STAS Export"); val startTime = getLogTime
		var isSuccess = false
		val con = RootApp.datasource.getConnection()
		val pstmt   = con.prepareStatement(insertExpQuery)
		val pstmtUpd   = con.prepareStatement(updateExpQuery)
		val ordDate = DateUtil.toSqlDate(filter.orderDay)
		val delDate = DateUtil.toSqlDate(DateUtil.getDate(filter.deliveryDaySID))
		val sqlTimeStamp = new Timestamp(new Date().getTime())
		try {			
			/* To maintain the export operation as a single transaction */ 
			con.setAutoCommit(false)
			
			//Get the hier lfd vl
			val vlHierLfd = RootApp.vl_HierLfd //getHierLfdVl(filter.projektID, con)
			
			//Get the list of DC, supplier and cutoff
			val liDCLKZ = getDcLkz(filter.orderDay, DateUtil.getDate(filter.deliveryDaySID), filter.cutOffTime.toInt, filter.projektID, filter.selDC, con,ordType)
			
			liDCLKZ.foreach(ele => {
				val llnr = ele(0) 	// LAGER_LIEF_NR
				val lnr = ele(1)  	// LIEF_NR
				val ezlkz = ele(2) 	//ERSTE_ZWEITE_LIEF_KZ
        val isMDLSExpDone = chkExpStatus(ordDate,filter.deliveryDaySID,filter.cutOffTime,filter.projektID,llnr.toString,12)
        if(!isMDLSExpDone){
				log.debug("llnr:"+llnr+" lnr:"+lnr+" ezlkz:"+ezlkz)
				/* Assign the values and insert a record for MDLS export */	
				pstmt.setInt(1, 12)							//EXP_TYP 12 for MDLS
				pstmt.setInt(2, filter.projektID)			// PROJECT_XD_ID
				pstmt.setDate(3, ordDate) 					//BESTELL_DAT
				pstmt.setDate(4, delDate) 					// LIEFER_DAT
				pstmt.setInt (5, vlHierLfd)   				//VL_HIER_LFD
				pstmt.setInt (6, ezlkz)						//ERSTE_ZWEITE_LIEF_KZ									
				pstmt.setInt (7, 1) 						// STATUS
				pstmt.setString(8, filter.loggedInUserID) 	//ERST_PERS_NR	
				pstmt.setTimestamp(9, sqlTimeStamp)				//ERST_DAT
				pstmt.setString(10, filter.loggedInUserID)	//AEND_PERS_NR
				pstmt.setTimestamp(11, sqlTimeStamp)				//LETZ_AEND_DAT
				pstmt.setInt (12, filter.puar) 				// EKSG
				pstmt.setInt (13, lnr) 						// LIEF_NR
				pstmt.setInt (14, llnr) 					// LAGER_LIEF_NR
				
				isSuccess = pstmt.execute()
        }
				val isStoreExpDone = chkExpStatus(ordDate,filter.deliveryDaySID,filter.cutOffTime,filter.projektID,llnr.toString,13)
        if(!isStoreExpDone){
				/* Assign the values and insert a record for Store export */					
				pstmt.setInt(1, 13)							//EXP_TYP 13 for Store
				pstmt.setInt(2, filter.projektID)			// PROJECT_XD_ID
				pstmt.setDate(3, ordDate) 					//BESTELL_DAT
				pstmt.setDate(4, delDate) 					// LIEFER_DAT
				pstmt.setInt (5, vlHierLfd)   				//VL_HIER_LFD
				pstmt.setInt (6, ezlkz)						//ERSTE_ZWEITE_LIEF_KZ	
				pstmt.setInt (7, 6) 						// STATUS
				pstmt.setString(8, filter.loggedInUserID) 	//ERST_PERS_NR	
				pstmt.setTimestamp(9, sqlTimeStamp)				//ERST_DAT
				pstmt.setString(10, filter.loggedInUserID)	//AEND_PERS_NR
				pstmt.setTimestamp(11, sqlTimeStamp)				//LETZ_AEND_DAT
				pstmt.setInt (12, filter.puar) 				// EKSG
				pstmt.setInt (13, lnr) 						// LIEF_NR
				pstmt.setInt (14, llnr) 					// LAGER_LIEF_NR
				
				isSuccess = pstmt.execute()	
        }
				
				/*Update the status in the table zb_bkz_vertielung after the export*/
				pstmtUpd.setString(1, "EPR")  					//STATUS_EXPORT_MDLS
				pstmtUpd.setString(2, "EPR")  					//STATUS_EXPORT_STORE
				pstmtUpd.setString(3, filter.loggedInUserID) 	//AEND_PERS_NR
				pstmtUpd.setTimestamp(4, sqlTimeStamp) 			//LETZ_AEND_DAT
				pstmtUpd.setDate(5, ordDate) 					//bestell_dat
				pstmtUpd.setDate(6, delDate) 					// LIEFER_DAT
        if(ordType==null)pstmtUpd.setString(7, "STAS") // Stock Distribution the value is STAS
        else pstmtUpd.setString(7, ordType)
				
				pstmtUpd.setInt (8, llnr) 						// LAGER_LIEF_NR
				pstmtUpd.setInt (9, filter.cutOffTime.toInt)	// LAGER_LIEF_NR
				//IM20718794 added validity check for project and project article
				/*pstmtUpd.setDate(10, ordDate) 					//bestell_dat to check project validity
				pstmtUpd.setDate(11, ordDate) 					//bestell_dat to check project article validity
*/				
			pstmtUpd.setInt (10, filter.projektID) 			// PROJEKT_XD_ID
				
				pstmtUpd.executeUpdate()
				
			} ) //end for each element in the list liDCLKZ
			
			/* Commit the total transaction */
			con.commit()
			log.info("End: STAS Export" + getLogDuration(startTime))
			isSuccess = true
		} catch {
			case sqlE:SQLException => { 
				isSuccess = false
				log.error("Export to steering table  failed :"+ filter.projektID + " Query:" + insertExpQuery ,sqlE) 
				log.error("Export to steering table  failed :"+ filter.projektID + " Query:" + updateExpQuery ,sqlE) 
				con.rollback()
				throw sqlE
			}
			case e: Throwable => {
				isSuccess = false
				log.error("Export to steering table  failed :"+ filter.projektID + " Query:" + insertExpQuery ,e)
				log.error("Export to steering table  failed :"+ filter.projektID + " Query:" + updateExpQuery ,e) 
				con.rollback()
				throw e
			}						
		} finally {
		  if(pstmt != null)pstmt.close()
		  if(pstmtUpd != null)pstmtUpd.close()
		  if(con != null)con.close()
			log.debug("Export to steering table ZB_T_EXPORT_STEUERUNG_XD: status:" + isSuccess)
		}//end of try
		
		isSuccess  	    	
  }//end of exportToSteeringTbl  
  
  
  /**
   * To insert the data into ZB_T_EXPORT_STEUERUNG for third step of OBU service
   *  For project del date cutoff after all article and store combinations are in EPR  we will place only store record in  ZB_T_EXPORT_STEUERUNG
   */
 def doExportForOBUService(filter: OBUProjEntity,ordType:String=null): Boolean = {
        log.info("Start: OBU STAS Export"); val startTime = getLogTime
		var isSuccess = false
		val con = RootApp.datasource.getConnection()
		val pstmt   = con.prepareStatement(insertExpQuery)		
		val ordDate = DateUtil.toSqlDate(filter.ordDate)
		val delDate = DateUtil.toSqlDate(filter.delDate)
		val sqlTimeStamp = new Timestamp(new Date().getTime())
		try {			
			/* To maintain the export operation as a single transaction  */
			con.setAutoCommit(false)		
			
			//Get the hier lfd vl
			val vlHierLfd = RootApp.vl_HierLfd //getHierLfdVl(filter.projektID, con)
			
			//Get the list of DC, supplier and cutoff
			val liDCLKZ = getDcLkz(filter.ordDate, delDate, filter.cutOff,filter.proId.toInt, "", con,ordType)
			
			liDCLKZ.foreach(ele => {
				val llnr = ele(0) 	// LAGER_LIEF_NR
				val lnr = ele(1)  	// LIEF_NR
				val ezlkz = ele(2) 	//ERSTE_ZWEITE_LIEF_KZ
        
				val isStoreExpDone = chkExpStatus(ordDate,filter.delDate.toString(),filter.cutOff.toString(),filter.proId.toInt,llnr.toString,13,true,filter.delDate)
        if(!isStoreExpDone){
				/* Assign the values and insert a record for Store export */					
				pstmt.setInt(1, 13)							//EXP_TYP 13 for Store
				pstmt.setInt(2, filter.proId.toInt)			// PROJECT_XD_ID
				pstmt.setDate(3, ordDate) 					//BESTELL_DAT
				pstmt.setDate(4, delDate) 					// LIEFER_DAT
				pstmt.setInt (5, vlHierLfd)   				//VL_HIER_LFD
				pstmt.setInt (6, ezlkz)						//ERSTE_ZWEITE_LIEF_KZ	
				pstmt.setInt (7, 6) 						// STATUS
				pstmt.setString(8, "OBUSERVICE") 	//ERST_PERS_NR	
				pstmt.setTimestamp(9, sqlTimeStamp)				//ERST_DAT
				pstmt.setString(10, "OBUSERVICE")	//AEND_PERS_NR
				pstmt.setTimestamp(11, sqlTimeStamp)				//LETZ_AEND_DAT
				pstmt.setInt (12, filter.puar) 				// EKSG
				pstmt.setInt (13, lnr) 						// LIEF_NR
				pstmt.setInt (14, llnr) 					// LAGER_LIEF_NR
				
				isSuccess = pstmt.execute()	
        }
			}) //end for each element in the list liDCLKZ
			
			/* Commit the total transaction */
			con.commit()
			log.info("End: OBU STAS Export" + getLogDuration(startTime))
			isSuccess = true
		} catch {
			case sqlE:SQLException => { 
				isSuccess = false
				log.error("OBU Export to steering table  failed :"+ filter.proId + " Query:" + insertExpQuery ,sqlE) 
				log.error("OBU Export to steering table  failed :"+ filter.proId + " Query:" + updateExpQuery ,sqlE) 
				con.rollback()
				throw sqlE
			}
			case e: Throwable => {
				isSuccess = false
				log.error("OBU Export to steering table  failed :"+ filter.proId + " Query:" + insertExpQuery ,e)
				log.error("OBU Export to steering table  failed :"+ filter.proId + " Query:" + updateExpQuery ,e) 
				con.rollback()
				throw e
			}						
		} finally {
		  if(pstmt != null)pstmt.close()
		  if(con != null)con.close()
			log.info("OBU Export to steering table: status:" + isSuccess + "for project id" +filter.proId+ " del date "+ delDate + "Cutoff"+ filter.cutOff)
		}//end of try
		
		isSuccess  	    	
  }//end of exportToSteeringTbl  
    
  /* To get the Intra day  Queries*/
   
val intraDeldayQuery = """
  SELECT distinct s.bestell_typ as ord_typ,s.projekt_xd_id, sa.PROJEKTARTIKEL_XD_ID, pro.IBC_KZ,s.lief_nr as suppNo,s.eksg_xd_id,
       s.bestell_dat,s.liefer_dat, o.bestell_typ as dist_typ, sa.tid, sa.tid_lief,sa.art_nr, sa.var, sa.gebi_nr,
       NVL (soll_menge_1 + soll_menge_2 + soll_menge_3 + soll_menge_4, 0) soll_menge,
       NVL (akt_menge_1 + akt_menge_2 + akt_menge_3 + akt_menge_4, 0) akt_menge,
       sa.status_export_store,sa.status_export_mdls, sa.markt_bestell_nr_1,sa.markt_bestell_pos_1,s.lager_lief_nr
      FROM zb_bestellung s, zb_bkz_verteilung sa,zb_bestellung o, zb_projektartikel_xd pro,zb_eksg_xd eksg
     WHERE s.tid = sa.tid and o.tid = sa.tid_lief
    and pro.PROJEKTARTIKEL_XD_ID=sa.PROJEKTARTIKEL_XD_ID
    and eksg.eksg_xd_id=s.eksg_xd_id
    and sa.status_export_mdls  NOT in ('EXP','EPR')
   and sa.status_export_store  NOT in ('EXP','EPR')
   and eksg.eksg=? -- eksg
   and s.bestell_typ='STAS'
   and o.bestell_typ='STOC'
   and s.bestell_dat =trunc(?)-- order date
   and s.liefer_dat=trunc(?) -- deldate
   and s.projekt_xd_id=? -- projId
   and akt_menge_1>0
   """

  def getIntrDayEntities4STAS(filterEty: StockAssignSelectedEntity): ListBuffer[SAExportEntity] = {
    var con: Connection = null
    var pstmt: PreparedStatement = null
    var rs: ResultSet = null
    var stasArtlist = new ListBuffer[SAExportEntity]()
    try {
      con = RootApp.datasource.getConnection()
      log.debug(intraDeldayQuery + "Query for IntraDay Entities")
      pstmt = con.prepareStatement(intraDeldayQuery)
      pstmt.setInt(1, filterEty.puar)
      pstmt.setDate(2, DateUtil.toSqlDate(filterEty.orderDay))
      pstmt.setDate(3, DateUtil.toSqlDate(filterEty.deliveryDaySID))
      pstmt.setInt(4, filterEty.projektID)
      rs = pstmt.executeQuery()
      while (rs.next()) {
        stasArtlist += (new SAExportEntity(rs.getString("ord_typ"),
          rs.getString("dist_typ"),
          rs.getInt("art_nr"),
          rs.getInt("var"),
          rs.getInt("gebi_nr"),
          rs.getInt("lager_lief_nr"), 0, rs.getString("status_export_store"),
          rs.getString("status_export_mdls"),
          rs.getInt("suppNo"),
          rs.getFloat("soll_menge"),
          rs.getFloat("akt_menge"),
          rs.getInt("PROJEKTARTIKEL_XD_ID"), rs.getInt("suppNo"),
          rs.getLong("tid"),
          rs.getLong("tid_lief"),
          rs.getInt("projekt_xd_id"), //
          if (rs.getInt("IBC_KZ") == 1) true else false,
          rs.getDate("bestell_dat"),
          rs.getDate("liefer_dat")))
      }

    } catch {
      case sqlE: SQLException => {
        log.error("getIntrDayEntities4STAS failed due to ")
        throw sqlE
      }
      case e: Throwable => {
        log.error("getIntrDayEntities4STAS failed")
        throw e
      }
    } finally {
      log.debug("getIntrDayEntities4STAS finally block")
      if (rs != null) rs.close()
      if (pstmt != null) pstmt.close()
      if (con != null) con.close()
    }
    stasArtlist
  }
  
 
   /**
   * deallow_unexp_stk_ibc to table
   */
  def deallow_unexp_stk_ibc(orderDay:java.util.Date,delDate:java.util.Date,proArtId:Int,dcNo:Int) = {
    var cStmt: CallableStatement = null
     val con = RootApp.datasource.getConnection()     
     try{
    cStmt = con.prepareCall("{call zb150k01.deallow_unexp_stk_ibc(?,?,?,?)}")
    cStmt.setDate(1, DateUtil.toSqlDate(orderDay))
    cStmt.setDate(2, DateUtil.toSqlDate(delDate))
    cStmt.setInt(3, proArtId)
    cStmt.setInt(4, dcNo)
    cStmt.execute()
     }
    catch {
      case sqlE: SQLException => {
        throw sqlE
      }
      case e: Exception => {
        throw e
      }
    } finally {
      if (cStmt != null) cStmt.close()
      if (con != null) con.close()
    } //end of finally
  }
  
  
   /**
   * To insert the data into ZB_T_EXPORT_STEUERUNG_XD, 
   * as a first part of stock distribution export, 
   * after that the second will be triggered as per the scheduled DB job    
   */
  def doExportPreOrder(filter: StockAssignSelectedEntity,ordType:String=null): Boolean = {
        log.info("Start: STAS Export"); val startTime = getLogTime
    var isSuccess = false
    val con = RootApp.datasource.getConnection()
    val pstmt   = con.prepareStatement(insertExpQuery)
    val pstmtUpd   = con.prepareStatement(updateExpQuery)
    val ordDate = DateUtil.toSqlDate(filter.orderDay)
    val delDate = DateUtil.toSqlDate(DateUtil.getDate(filter.deliveryDaySID))
    val sqlTimeStamp = new Timestamp(new Date().getTime())
    try {     
      /* To maintain the export operation as a single transaction */ 
      con.setAutoCommit(false)
      
      //Get the hier lfd vl
      val vlHierLfd = RootApp.vl_HierLfd //getHierLfdVl(filter.projektID, con)
      
      //Get the list of DC, supplier and cutoff
      val liDCLKZ = getDcLkz(filter.orderDay, DateUtil.getDate(filter.deliveryDaySID), filter.cutOffTime.toInt, filter.projektID, filter.selDC, con,ordType)
      
      liDCLKZ.foreach(ele => {
        val llnr = ele(0)   // LAGER_LIEF_NR
        val lnr = ele(1)    // LIEF_NR
        val ezlkz = ele(2)  //ERSTE_ZWEITE_LIEF_KZ
        
         /*Update the status in the table zb_bkz_vertielung after the export*/
        pstmtUpd.setString(1, "EPR")            //STATUS_EXPORT_MDLS
        pstmtUpd.setString(2, "EPR")            //STATUS_EXPORT_STORE
        pstmtUpd.setString(3, filter.loggedInUserID)  //AEND_PERS_NR
        pstmtUpd.setTimestamp(4, sqlTimeStamp)      //LETZ_AEND_DAT
        pstmtUpd.setDate(5, ordDate)          //bestell_dat
        pstmtUpd.setDate(6, delDate)          // LIEFER_DAT
        pstmtUpd.setString(7, ordType)
        
        pstmtUpd.setInt (8, llnr)             // LAGER_LIEF_NR
        pstmtUpd.setInt (9, filter.cutOffTime.toInt)  // LAGER_LIEF_NR
        //IM20718794 added validity check for project and project article
        pstmtUpd.setDate(10, ordDate)           //bestell_dat to check project validity
        pstmtUpd.setDate(11, ordDate)           //bestell_dat to check project article validity
        pstmtUpd.setInt (12, filter.projektID)      // PROJEKT_XD_ID
        
        pstmtUpd.executeUpdate()
        
        val isStoreExpDone = chkExpStatus(ordDate,filter.deliveryDaySID,filter.cutOffTime,filter.projektID,llnr.toString,13)
        if(!isStoreExpDone){
        /* Assign the values and insert a record for Store export */          
        pstmt.setInt(1, 11)             //EXP_TYP 13 for Store
        pstmt.setInt(2, 0)     // PROJECT_XD_ID
        pstmt.setDate(3, ordDate)           //BESTELL_DAT
        pstmt.setDate(4, delDate)           // LIEFER_DAT
        pstmt.setInt (5, vlHierLfd)           //VL_HIER_LFD
        pstmt.setInt (6, 0)           //ERSTE_ZWEITE_LIEF_KZ  
        pstmt.setInt (7, 1)             // STATUS
        pstmt.setString(8, filter.loggedInUserID)   //ERST_PERS_NR  
        pstmt.setTimestamp(9, sqlTimeStamp)       //ERST_DAT
        pstmt.setString(10, filter.loggedInUserID)  //AEND_PERS_NR
        pstmt.setTimestamp(11, sqlTimeStamp)        //LETZ_AEND_DAT
        pstmt.setInt (12, filter.puar)        // EKSG
        pstmt.setInt (13, lnr)            // LIEF_NR
        pstmt.setInt (14, llnr)           // LAGER_LIEF_NR
        
        isSuccess = pstmt.execute() 
        }
      } ) //end for each element in the list liDCLKZ
      
      /* mdls Export */
      exportPredOrders(con)
      
      /* Commit the total transaction */
      con.commit()
      log.info("End: STAS Export" + getLogDuration(startTime))
      isSuccess = true
    } catch {
      case sqlE:SQLException => { 
        isSuccess = false
        log.error("Export to steering table  failed :"+ filter.projektID + " Query:" + insertExpQuery ,sqlE) 
        log.error("Export to steering table  failed :"+ filter.projektID + " Query:" + updateExpQuery ,sqlE) 
        con.rollback()
        throw sqlE
      }
      case e: Throwable => {
        isSuccess = false
        log.error("Export to steering table  failed :"+ filter.projektID + " Query:" + insertExpQuery ,e)
        log.error("Export to steering table  failed :"+ filter.projektID + " Query:" + updateExpQuery ,e) 
        con.rollback()
        throw e
      }           
    } finally {
      if(pstmt != null)pstmt.close()
      if(pstmtUpd != null)pstmtUpd.close()
      if(con != null)con.close()
      log.debug("Export to steering table ZB_T_EXPORT_STEUERUNG_XD: status:" + isSuccess)
    }//end of try
    
    isSuccess         
  }//end of exportToSteeringTbl   
  
     /**
   * Performs export functionality
   */
  def exportPredOrders(con: Connection): String = {
    var stmt: CallableStatement = null

    /** Get the In Memory Article Information */
    try {
      log.debug("Start exportPredOrders ...")

      stmt = con.prepareCall("{? = call ZB150K01.export_105_rush_pred(?,?)}")
      log.debug(" exportPredOrders: procedure  { ? = call ZB150K01.export_105_rush_pred(?,?)} ")
      log.debug("Export a PRED order with Order day : " + DateUtil.toSqlDate())
      //set out parameters
      stmt.registerOutParameter(1, java.sql.Types.VARCHAR)
      //set Input parameters
      stmt.setString(2, RootAppConstants.PRED_TYP)
      stmt.setDate(3, DateUtil.toSqlDate())
      // Execute the procedure call 
      stmt.execute();

      val msg = stmt.getString(1)
      msg
    } catch {
      case sqlE: SQLException => {
        throw sqlE
      }
      case e: Exception => {
        throw e
      }
    } finally {
      if (stmt != null) stmt.close()
    } //end of finally
  } //end of exportPredOrders
  
  
  
  
//  /*
//   * To get the HIER_LFD_VL
//   */
//	def getHierLfdVl(prjID: Int, con: Connection): Int = {
//		log.info("Project_XD_ID:" + prjID )
//		var intHierLfd: Int = 0
//	
//		try {
//			val stmt = con.prepareStatement(selctHierLfdVlQuery.toString())
//
//			/* set the input values */
//			stmt.setInt(1, prjID)
//
//			/* Execute the Query */
//			val rs = stmt.executeQuery()	
//
//			while (rs.next()) {							
//			    intHierLfd = rs.getInt("HIER_LFD")
//			}//end of while
//			
//			if (rs != null) rs.close()
//			if (stmt != null) stmt.close()
//		} catch {
//			case e: Exception => log.error("" ,e)
//		} finally {
//			log.debug("Hier_Lfd_vl:"+ intHierLfd)
//		}
//		intHierLfd
//	}//end of getHierLfdVl	 
	
  /*
   * To get the HIER_LFD_VL
   */
	def getDcLkz(ordDat: Date, delDat: Date, cutOffTime: Int, projectId:Int, selDC: String, con: Connection,ordType:String=null): List[List[Int]] = {
		log.debug("bestell_date:" + ordDat + "liefer_dat:"+delDat)
		
		var result = new ListBuffer[List[Int]]()
		try {
			//val pstmt = con.prepareStatement(selctDCLKZQuery.toString())  //selctDCLKZQuery_sel_dc
			
		    val pstmt = (selDC != null && selDC.nonEmpty) match { case true => con.prepareStatement(selctDCLKZQuery + selctDCLKZQuery_sel_dc)      
                                                                  case _    => con.prepareStatement(selctDCLKZQuery) }
			
			/* set the input values */
			pstmt.setDate(1, DateUtil.toSqlDate(ordDat))
			pstmt.setDate(2, DateUtil.toSqlDate(delDat))
			if(ordType==null)pstmt.setString(3, "STAS") // Stock Distribution the value is STAS
      else pstmt.setString(3, ordType)
			pstmt.setInt(4, cutOffTime) // Stock Distribution the value is STAS
			pstmt.setInt(5, projectId) // Stock Distribution the value is STAS
			
			/* Set the specific parameter for DC */
            (selDC != null && selDC.nonEmpty) match { case true => pstmt.setString(6, selDC); case _ => /* Do nothing */ }

			/* Execute the Query */
			val rs = pstmt.executeQuery()	

			while (rs.next()) {	
			    val llnr = rs.getInt("llnr")
			    val lnr = rs.getInt("lnr")
			    val ezlkz = rs.getInt("ezlkz")
			    val proj = rs.getInt("proj")
			    val li = llnr::lnr::ezlkz::proj::Nil
			    result.append(li)
			    log.debug(" list of lkz: "+result)
			}//end of while
			
			if (rs != null) rs.close()
			if (pstmt != null) pstmt.close()
		} catch {
			case e: Exception => log.error("" ,e)
		} finally {
			log.info("For a selected project:" + projectId + " and for a selected DC:" + selDC + " RESULT Exported DCs:["+ result + "]")
		}
		result.toList
	} //end of getHierLfdVl	 

  /* To get the exported status for that order date and delivery date and project 
  	 * Based on the status, export button is either enabled or disabled.
  	 */
  def chkExpStatus_old(orderDay: java.util.Date, delDaySID: String, cutoffTime: String, projId: Int, selDC: String): Boolean = {
		val con = RootApp.datasource.getConnection()
    val pstmt = (selDC != null && selDC.nonEmpty) match {
      case true => con.prepareStatement(checkExpStatusQueryForDC)
      case _ => con.prepareStatement(checkExpStatusQuery)
    }
		var isExported: Boolean = false
		try {
		  pstmt.setDate(1, DateUtil.toSqlDate(orderDay))
		  pstmt.setDate(2, DateUtil.toSqlDate(DateUtil.getDate(delDaySID)))
		  pstmt.setString(3, "STAS")
		  pstmt.setInt(4, cutoffTime.toInt)
		  //IM20718794 added validity check for project and project article
		  pstmt.setDate(5, DateUtil.toSqlDate(orderDay))
		  pstmt.setDate(6, DateUtil.toSqlDate(orderDay))
		  pstmt.setInt(7, projId)

      /* Set the specific parameter for DC */
      (selDC != null && selDC.nonEmpty) match { case true => pstmt.setString(8, selDC); case _ => /* Do nothing */ }

      /* Execute the Query */
      val rs = pstmt.executeQuery()

      while (rs.next()) {
        val cnt = rs.getInt("cnt")
        if (cnt > 0) isExported = true
      } //end of while

    } catch {
      case e: Exception =>
        log.error("Error occured during export status check: " ,e)
    } finally {
      if (pstmt != null) pstmt.close()
      if (con != null) con.close()
    }

    log.info("DC and is exported:" + selDC + " : " + isExported)

    isExported
  }// end of chkExpStatus
		  
  /* To get the exported status for that order date and delivery date and project 
   * Based on the status, export button is either enabled or disabled.
   */
  def chkExpStatus(orderDay: java.util.Date, delDaySID: String, cutoffTime: String, projId: Int, selDC: String,exportType:Int=0, obuService:Boolean =false,delDate:Date=null): Boolean = {
    val con = RootApp.datasource.getConnection()
    val pstmt = (selDC != null && selDC.nonEmpty) match {
      case true => con.prepareStatement(checkExpStatusQryForDC)
      case _    => con.prepareStatement(checkExpStatusQry)
    }
    var isExported: Boolean = false
    try {
      if(exportType ==0){
       pstmt.setInt (1, 12)  //12 -MDLS check 13- Store check      
      pstmt.setInt (2, 13)  //Store check
      }else {
      pstmt.setInt (1, exportType)  //12 -MDLS check 13- Store check
      pstmt.setInt (2, 0)  //Store check
      }
      pstmt.setDate(3, DateUtil.toSqlDate(orderDay))
     if(obuService) pstmt.setDate(4, DateUtil.toSqlDate(delDate))
     else pstmt.setDate(4, DateUtil.toSqlDate(DateUtil.getDate(delDaySID)))
      pstmt.setInt (5, cutoffTime.toInt)
      pstmt.setInt (6, projId)
      pstmt.setInt (7, RootApp.vl_HierLfd)
      
      /* Set the specific parameter for DC */
      (selDC != null && selDC.nonEmpty) match { case true => pstmt.setString(8, selDC); case _ => /* Do nothing */ }

		  	/* Execute the Query */
      val rs = pstmt.executeQuery()

      while (rs.next()) {
			    val cnt = rs.getInt("cnt")
        if (cnt > 0) isExported = true
      } //end of while

		} catch {
      case e: Exception =>
        log.error("Error occured during export status check: " ,e)
		} finally {
		  if (pstmt != null) pstmt.close()
		  if (con != null) con.close()
    }

    log.info("DC and is exported:" + selDC + " : " + isExported)

		  isExported
	}// end of chkExpStatus
  
  /** Operation to updateGREForStocOrds in push through export process  */

  def updateGREForStocOrds(stocOrds: ListBuffer[Long]): Int = {
    var result = 0
    val con = RootApp.datasource.getConnection()
    var pstmtHead :PreparedStatement =null
    var pstmtChild :PreparedStatement =null
    var stocNumbers = new StringBuffer
    stocOrds.foreach(ele => {
        stocNumbers.append(ele)
        stocNumbers.append(",")
      })
      stocNumbers = stocNumbers.deleteCharAt(stocNumbers.length() - 1)
    try {
       pstmtHead = con.prepareStatement("""update ZB_BESTELLUNG set BESTELL_STATUS= 'EXP' where BESTELL_NR in ("""+ stocNumbers +""" )""")
       pstmtChild = con.prepareStatement("""update ZB_LIEF_BESTELLUNG set ARTIKEL_STATUS='GRE' where BESTELL_NR in (""" + stocNumbers + """)""")
      pstmtHead.executeUpdate()
      pstmtChild.executeUpdate()

    } catch {
      case sqlE: SQLException => {
        log.error("updateEXPForStocOrds is failed for SA articles", sqlE)
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("updateEXPForStocOrds is failed for SA articles", e)
        result = -1
        throw e
      }
    } finally {
      if (pstmtHead != null) pstmtHead.close()
      if (pstmtChild != null) pstmtChild.close()
      if (con != null) con.close()
    } //end of finally
    result
  } //end of updateGREForStocOrds
  
  /*Insert query -- inserting stock distribution data into table 'ZB_T_EXPORT_STEUERUNG_XD'*/  
  var insertExpQuery = """
	  insert into ZB_T_EXPORT_STEUERUNG_XD(T_EXPORT_STEUERUNG_XD_ID, 	-- NUMBER(19,0) NOT NULL ENABLE,
    					  	EXP_TYP,                  		-- NUMBER(2,0) NOT NULL ENABLE,
    					  	PROJECT_XD_ID,            		-- NUMBER(19,0) NOT NULL ENABLE,
    					  	BESTELL_DAT, 					-- DATE NOT NULL ENABLE,
    						LIEFER_DAT, 					-- DATE NOT NULL ENABLE,
    						VL_HIER_LFD,          			-- NUMBER(7,0) NOT NULL ENABLE,
    						ERSTE_ZWEITE_LIEF_KZ,		  	-- NUMBER(1,0) NOT NULL ENABLE,
    						MARKT_HIER_LFD,       			-- NUMBER(7,0),
    						STATUS,		                	-- NUMBER(1,0) NOT NULL ENABLE,
    						ERST_PERS_NR,		          	-- VARCHAR2(12 CHAR) NOT NULL ENABLE,
    						ERST_DAT,						-- DATE NOT NULL ENABLE,
    						AEND_PERS_NR,					-- VARCHAR2(12 CHAR) NOT NULL ENABLE,
    						LETZ_AEND_DAT,					-- DATE NOT NULL ENABLE,
    						EKSG,						    -- NUMBER(3,0) DEFAULT 0 NOT NULL ENABLE,
    						LIEF_NR,						-- NUMBER(5,0) DEFAULT 0 NOT NULL ENABLE,
    						LAGER_LIEF_NR,					-- NUMBER(5,0) DEFAULT 0 NOT NULL ENABLE,
    						EXP_NR					        -- NUMBER(10,0),                                                               
    			) values(HB6_SEQ01.nextval
	  					,?						--12/13 Store/MDLS		1
	  					,?						-- PROJECT_XD_ID		2
	  					,?						-- BESTELL_DAT			3
	  					,?						-- LIEFER_DAT			4
	  					,?						-- VL_HIER_LFD			5
	  					,?						-- ERSTE_ZWEITE_LIEF_KZ	6
	  					,null					-- MARKT_HIER_LFD		
	  					,? 						-- STATUS  (1)			7
	  					,?						-- ERST_PERS_NR			8
	  					,?						-- ERST_DAT				9
	  					,?						-- AEND_PERS_NR			10
	  					,?						-- LETZ_AEND_DAT		11
	  					,?						-- EKSG					12
	  					,?						-- LIEF_NR				13
	  					,?						-- LAGER_LIEF_NR		14
	  					,null					-- EXP_NR				
    					)         
	  """

  /* Query to update the export status as EPR for store and mdls 
   * fields in zb_bkz_verteilung,
   * IM20718794 added validity check for project and project article
   */	
  
  /*UFM-632 added status_export_store='NEW' and status_export_mdls='NEW'*/
  /* umf 718 removed project and projart checks */
  var updateExpQuery = """ 
	  update ZB_BKZ_VERTEILUNG zbv set STATUS_EXPORT_STORE = ? , STATUS_EXPORT_MDLS = ? , AEND_PERS_NR = ? , LETZ_AEND_DAT = ? 
	  where zbv.tid in (select zb.tid from zb_bestellung zb--, zb_projekte_xd zpx, zb_projektartikel_xd zpart
	  					where zb.tid = zbv.tid
	  					and zb.bestell_dat = ?
	  					and zb.liefer_dat = ?
	  					and zb.bestell_typ = ?
	  					and zb.lager_lief_nr = ?
  						and zb.erste_zweite_lief_kz = ?  						
	  					--and zpart.art_nr = zbv.art_nr
	  					--and zpart.var    = zbv.var
	  					--and zpart.gebi_nr = zbv.gebi_nr
	  					--and zpart.PROJEKT_XD_ID = zpx.PROJEKT_XD_ID
    					--and zpart.projektartikel_xd_id=zbv.projektartikel_xd_id
              --			and trunc(?) between zpart.gueltig_ab and zpart.gueltig_bis
  						--and trunc(?) between zpx.zeitr_von and zpx.zeitr_bis
	  					and zb.projekt_xd_id = ?  					
	  					) and (zbv.akt_menge_1 > 0 or zbv.akt_menge_2 > 0 or zbv.akt_menge_3 > 0 or zbv.akt_menge_4 > 0)
	  					and zbv.status_export_store='NEW' and zbv.status_export_mdls='NEW'
	  """    
 
    /*
     * Use RootApp.vl_HierLfd 
     * 
     * Query to get the hier_lfd_vl
    var selctHierLfdVlQuery = """
    		select zbvl.HIER_LFD from zb_vl zbvl, zb_projekte_vl_xd zbpv
    		where zbvl.vl_id = zbpv.vl_id
    		and zbpv.projekt_xd_id = ?
    	"""*/
      
    /*
     * Query to get the  ERSTE_ZWEITE_LIEF_KZ 
     */
    var selctDCLKZQuery_old = """
    	select distinct zb.lager_lief_nr llnr, zb.lief_nr lnr, zb.erste_zweite_lief_kz ezlkz
    	from zb_bestellung zb
    	where zb.bestell_dat = ?
    	and zb.liefer_dat = ?
    	and zb.bestell_typ = ?
    	and zb.erste_zweite_lief_kz = ?
    	"""
      
     var selctDCLKZQuery = """
    	select distinct zb.lager_lief_nr llnr, zb.lief_nr lnr, zb.erste_zweite_lief_kz ezlkz, zpv.PROJEKT_XD_ID proj
                from zb_bestellung zb,zb_projekte_vl_xd zpv
                where trunc(zb.bestell_dat) = trunc( ? )
                and trunc(zb.liefer_dat) = trunc( ? )
                and zb.bestell_typ = ?
                and zb.erste_zweite_lief_kz = ?
      and zb.projekt_vl_xd_id = zpv.projekt_vl_xd_id
      and zpv.PROJEKT_XD_ID = ?
    	""" 
      
      
    /*
     * Query to get the  ERSTE_ZWEITE_LIEF_KZ 
     */
    var selctDCLKZQuery_sel_dc = """ and zb.lager_lief_nr = ? """  
      
    /*
     * Query to get the  export status  
     * IM20718794 added validity check for project and project article
     */
    var checkExpStatusQuery ="""
	  select 1 as cnt from dual where exists (
      select null from  ZB_BKZ_VERTEILUNG zbv, zb_bestellung zb,zb_projekte_xd zpx, zb_projektartikel_xd zpart
	  where zb.tid = zbv.tid
	  and zb.bestell_dat = ?
	  and zb.liefer_dat = ?
	  and zb.bestell_typ = ?
      and zb.erste_zweite_lief_kz = ?
	  and zpart.art_nr = zbv.art_nr
	  and zpart.var    = zbv.var
	  and zpart.gebi_nr = zbv.gebi_nr
	  and zpart.PROJEKT_XD_ID = zpx.PROJEKT_XD_ID 
      and zpart.projektartikel_xd_id=zbv.projektartikel_xd_id
      and trunc(?) between zpart.gueltig_ab and zpart.gueltig_bis
      and trunc(?) between zpx.zeitr_von and zpx.zeitr_bis
	  and zpx.projekt_xd_id = ?
      and (zbv.STATUS_EXPORT_STORE in ('EPR','EXP') or zbv.STATUS_EXPORT_MDLS in ('EPR','EXP'))
	  and (zbv.akt_menge_1 > 0 or zbv.akt_menge_2 > 0 or zbv.akt_menge_3 > 0 or zbv.akt_menge_4 > 0)  
      )
    """      
      
     /*
     * Query to get the  export status for a particular DC  
     */
    var checkExpStatusQueryForDC ="""
	  select 1 as cnt from dual where exists (
      select null from  ZB_BKZ_VERTEILUNG zbv, zb_bestellung zb,zb_projekte_xd zpx, zb_projektartikel_xd zpart
	  where zb.tid = zbv.tid
	  and zb.bestell_dat = ?
	  and zb.liefer_dat = ?
	  and zb.bestell_typ = ?
      and zb.erste_zweite_lief_kz = ?
	  and zpart.art_nr = zbv.art_nr
	  and zpart.var    = zbv.var
	  and zpart.gebi_nr = zbv.gebi_nr
	  and zpart.PROJEKT_XD_ID = zpx.PROJEKT_XD_ID 
      and zpart.projektartikel_xd_id=zbv.projektartikel_xd_id
      and trunc(?) between zpart.gueltig_ab and zpart.gueltig_bis
      and trunc(?) between zpx.zeitr_von and zpx.zeitr_bis
	  and zpx.projekt_xd_id = ?
      and zb.lager_lief_nr = ?
      and (zbv.STATUS_EXPORT_STORE in ('EPR','EXP') or zbv.STATUS_EXPORT_MDLS in ('EPR','EXP'))
	  and (zbv.akt_menge_1 > 0 or zbv.akt_menge_2 > 0 or zbv.akt_menge_3 > 0 or zbv.akt_menge_4 > 0)  
      )
    """      
      
    var checkExpStatusQry = """ 
    select 1 as cnt from dual where exists (
      select null from  zb_t_export_steuerung_xd
	     where exp_typ in (?, ?) 
	           and trunc(bestell_dat) = trunc( ? )
	           and trunc(liefer_dat)  = trunc( ? )	  
               and ERSTE_ZWEITE_LIEF_KZ  = ?
               and PROJECT_XD_ID = ?
               and vl_hier_lfd = ?   
      )  
    """  
    
   var checkExpStatusQryForDC = """ 
    select 1 as cnt from dual where exists (
      select null from  zb_t_export_steuerung_xd
	     where exp_typ in (?, ?) 
	           and trunc(bestell_dat) = trunc( ? )
	           and trunc(liefer_dat)  = trunc( ? )	  
               and ERSTE_ZWEITE_LIEF_KZ  = ?
               and PROJECT_XD_ID = ?
               and vl_hier_lfd = ?
               and lager_lief_nr = ?    
      )  
    """
      
}//end of class StockAssignExportGlue

