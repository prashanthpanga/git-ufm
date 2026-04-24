package net.metrosystems.ufm.stockorder.entity

import java.sql.{Connection, PreparedStatement, ResultSet, SQLException}
import java.util.Date
import scala.annotation.serializable
import scala.collection.mutable.{HashMap, ListBuffer}
import scala.util.control.Breaks.{break, breakable}
import net.metrosystems.base.persistence.DBGlue
import net.metrosystems.base.util.DateUtil
//import net.metrosystems.base.util.UFMLogger.log
import java.sql.Types
import java.sql.CallableStatement
import net.metrosystems.ufm.common.util.MRPUtils
import net.metrosystems.base.util.DateUtil
import java.math.BigDecimal
import net.metrosystems.base.util.DateUtil.toSqlDate
import net.metrosystems.base.web.RootApp
import net.metrosystems.base.util.UFMLogger
import StkOrdInsUpdGlue.log

object StkOrdInsUpdGlue {
  val log = UFMLogger.namedLog(classOf[StkOrdInsUpdGlue].getCanonicalName()) 
}

@serializable 
class StkOrdInsUpdGlue extends DBGlue[StkOrdArticleEntity]{
 def defaultMapping = (rs: ResultSet) => new StkOrdArticleEntity(rs.getInt("artNr")
	  															, rs.getInt("varNr")
	  															, rs.getInt("gebiNr")
	  															, 0 //rs.getInt("sortGrp")
	  															, rs.getInt("subSysNr")
                              								    ,rs.getString("")
	  															, 0 //rs.getInt("cbb")
	  															, null //rs.getString("artDesc")
	  															, null //rs.getString("sortText")
																, null
	  															, null //rs.getString("sizeText")
	  															, true //rs.getBoolean("isKg")
	  															, rs.getInt("projektId")
	  															, rs.getString("assortName")
															 )
  def loadAll() = _load("",Nil)
  def load(id: Int) = _load("", List(id)).head  
  def save() = {}
  def save(entitiy: StkOrdArticleEntity) = {}
  def update(entity: StkOrdArticleEntity) = {}   
  val dateFormat = DateUtil.dateFormat
  
  /**
   * To insert header record into ZB_BESTELLUNG table and call the method to insert into child table ZB_LIEF_BESTELLUNG. 
   */
  def insertHeaderTabRecord(hmGroupedArt: HashMap[String, ListBuffer[StkOrdArticleEntity]],filter:StkOrdSelectedFilterEntity,con: Connection): Int = { 
    var result = 0
  	var insertQuery: String = ""
  	var insertOrdRecQuery = ""
  	var pstmt:PreparedStatement = null
  	var tidPstmt:PreparedStatement = null
  	var ordNrPstmt:PreparedStatement = null
  	var inserOrdPstmt:PreparedStatement = null
  	var ordNrTidPstmt:PreparedStatement = null
  	
  	var TID 	      = 0L
  	var ordNr         = 0L
    var oldOrdNr 	  = 0L
    var oldTid 		  = 0L
		try {	
      
  
 
			/* Get the required insert query to insert records in zb_bestellung */
		    insertQuery = getInsertHeaderTabQuery
			 pstmt   = con.prepareStatement(insertQuery)
			
			/*
			 * To get the parent tid
			 */
			 tidPstmt  = con.prepareStatement(newTIDQuery)
				
			/*
			 * To get the parent tid
			 */
			 ordNrPstmt  = con.prepareStatement(newOrdNrQuery)
			
			
			/* Get the required insert query to insert records in zb_lief_bestellung 
			 * This table contains the article info , bestell_menge and price info
			 * */
			
			insertOrdRecQuery   = getInsertZLBTabQuery	
			inserOrdPstmt   = con.prepareStatement(insertOrdRecQuery)			
			
			/*
			 * To get the parent tid
			 */
			ordNrTidPstmt  = con.prepareStatement(OrdNrTidQuery)

			log.debug(" getInsertHeaderTabQuery:"+insertQuery)
			log.debug(" newTIDQuery:"+newTIDQuery)
			log.debug(" newOrdNrQuery:"+newOrdNrQuery)
			log.debug(" getInsertZLBTabQuery:"+insertOrdRecQuery)
			
			/*
			 * Check for the given delDay already orders exists.If orders existed send back msg back with result
			 * No further execution will be done .
			 * 
			 *  @todo: In future this need to be enabled 
			 */
			
			/*			
			val checkValue = checkExistsOrds (hmGroupedArt,filter,con)
			
			checkValue match { 
		      case -1 =>  return checkValue 
		      case 0 =>  log.debug("No orders available for the given delivery day....")//do nothing
		      case _ =>   return checkValue 
		      
		    }//end of match
			
			 */
		    
			/*
			 * loop through each prepared insert article list and insert header record and corresponding child record.
			 */
      var keysSet = Set[String]()
      var keys = hmGroupedArt.keys
      keys.foreach(key => {
        var delKey = key.split("#")
        keysSet.+=(delKey(2))
      })  
      var delDaySrtdSet = keysSet.toSeq.sortWith((del, del2) => (DateUtil.getDate(del).before(DateUtil.getDate(del2))))
      delDaySrtdSet.foreach(delDay => {
			
			hmGroupedArt.foreach(ele => {
			  var key = ele._1
			  if(key.contains(delDay)){  
			  /*
			   * Parsing the key to insert record into zb_bestellung table.
			   * Key format Example: 56931#42200#12.05.2012#1000000089
			   */
  		      val arryKey  =  key.split("#")
			  
			  /*
			   * Get the existing order number from the article  for the KEY if any
			   */
		      breakable{	  
			    ele._2.foreach(eleArt => { 
			      
			    	  if ( eleArt.ordNumber != 0   ) {  
			    	     oldOrdNr = eleArt.ordNumber
			    	     oldTid   = eleArt.tid
			    	     log.debug("breakable oldOrdNr: "+oldOrdNr+" breakable oldTid: "+oldTid + " article Nr: "+eleArt.artNr)
			    	     break
			    	    }
			      })
			  }

			   /*
			   * check for the already exists orders in the DB.If exists get the ordNr and TID and save in the child table.
			   */
 		      if (oldOrdNr == 0 ) { 
			      val liordNrTid = getOrdNrAndTid (arryKey,con,ordNrTidPstmt )
				  if(liordNrTid.size >= 2) { oldOrdNr = liordNrTid(0); oldTid  = liordNrTid(1) 
				  
				   log.debug("getOrdNrAndTid OrdNr: "+oldOrdNr+" getOrdNrAndTid Tid: "+oldTid )
				  
				  }
			      
	 		    }
 		      log.debug("existing oldOrdNr: "+oldOrdNr+" Existing oldTid:"+oldTid + " article Nr: ")
  		      if (arryKey.size > 0 ) {
  		         if (oldOrdNr != 0 ) { 
	  		    	 ordNr = oldOrdNr
	  		    	 TID   = oldTid
	  		    	 /*
	  		    	  * Re-initialize the oldodrNr and old tid "0" as iteration start againe
	  		    	  */
	  		    	 oldOrdNr = 0
	  		    	 oldTid   = 0
	  		    	 
	  		     }else {
	     		     /*
		  		      * Get the TID from the sequence TID_SEQ 
		  		      */
	  		    	  TID =   getTid (tidPstmt, con)	  		       
	  		       
	  	      	 	 /*
			  		  * Get the Order Number  from the sequence  
			  		  */
	  		    	  ordNr = getOrdNr (ordNrPstmt, con)  	 	      
	  		    	  log.debug("parentTID "+TID)
		  		      log.debug("Order Number"+ordNr)
	
		  		      /* Assign the values and insert a record for each  header table */
		  		      pstmt.setLong(1, TID) 			  // ZB.TID
		  		      pstmt.setLong(2, ordNr) 			  // ZB.BESTELL_NR  		      
		  		      pstmt.setDate(3,DateUtil.toSqlDate(DateUtil.getDate(arryKey(2))) )  // ZB.LIEFER_DAT
		  		      pstmt.setInt( 4, arryKey(0).toInt) 			  // ZB.LIEF_NR
		  		      pstmt.setInt (5, arryKey(1).toInt)			  // ZB.LAGER_LIEF_NR
		  		      pstmt.setLong (6, arryKey(3).toLong)             //zb_bestellung.projekt_xd_id	  		      
		  		      pstmt.setInt (7, getProjectVlXdId(arryKey(3).toInt,con))             //zb_bestellung.projekt_vl_xd_id
		  		      /* To set the maintenance fields */
		  		      pstmt.setString(8, filter.loggedInUserID)
		  		      pstmt.setTimestamp  (9, DateUtil.utilDateToSqlTimestamp(new Date()))
		  		      pstmt.setString(10, filter.loggedInUserID)
		  		      pstmt.setTimestamp  (11, DateUtil.utilDateToSqlTimestamp(new Date()))
		  		      pstmt.setInt(12, filter.puarId) 
		  		      /* To execute the query to insert a record*/
		  		     val blnHeadResult =  pstmt.execute()
		  		     if(blnHeadResult)log.debug("header redord successfully inserted ...") 
	  		      }// end of checking the ordNR existence
  		      }   // end of arryKey
            /* to set the MRP, VAT & GST for INDIA */
           if(RootApp.considerMRP)
            new MRPUtils().setSTKORDMRPBUBPVATGST4ArtList(ele._2, arryKey(0).toInt, arryKey(1).toInt, DateUtil.getDate(arryKey(2)), false, con)
          
  		      /*
		       * Insert record into the zb_lief_bestellung table.
		       */
  		      val result =  insertArtOrdRecord(TID,ordNr,ele._2,filter,con,inserOrdPstmt)
  		      if (result == 0) log.debug("Chiled  redord successfully inserted ...")
		  }}) // end of  hmGroupedArt loop
		 })
		  } catch {
			case sqlE:SQLException => { 
				log.error("Insert operation is failed: for article: Query:"  ,sqlE)
				result = -1  
				throw sqlE
			}
			case e: Throwable => {
				log.error("Insert operation is failed: for article: Query:"  ,e)
				result = -1 
				throw e
			}						
		} finally {
				/* do finally operations */
		    	if (pstmt != null) pstmt.close()
			  	if (tidPstmt != null) tidPstmt.close()
			  	if (ordNrPstmt != null) ordNrPstmt.close()
			  	if (inserOrdPstmt != null) inserOrdPstmt.close()
			  	if (ordNrTidPstmt != null) ordNrTidPstmt.close()
		}//end of try
	result  			
  }//end of insertHeaderTabRecord 

  /**
   * To get the ordNr and  Tid    for the existing orders key
   */ 	
	def getOrdNrAndTid( key:Array[String],con: Connection,pstmt:PreparedStatement):  ListBuffer[Long] = {		
	  var liResult = new ListBuffer[Long]()
  	  var TID 	      = 0L
  	  var ordNr       = 0L
		try {
		   
		   /*
			* Parsing the key to insert record into zb_bestellung table.
			* Key format Example: 56931#42200#12.05.2012#1000000089
			*/
		    if (key.size > 0 ) {
		      			pstmt.setInt(1, key(0).toInt)									  // lief_nr
		      			pstmt.setInt(2, key(1).toInt)  									  //lager_lief_nr
		      			pstmt.setDate(3,DateUtil.toSqlDate(DateUtil.getDate(key(2))) )    //liefer_dat
		      			pstmt.setLong(4, key(3).toLong) 								  //projekt_xd_id
		      			val rs = pstmt.executeQuery()
		      		   while (rs.next()) {
		      			   ordNr = rs.getLong("ordNr")
		      			   TID = rs.getLong("tid")
		      		    }//end of while			
		      			if(rs != null) rs.close()
		    		 } // end of  key.size
		    		  liResult.append(ordNr)
		    		  liResult.append(TID)
		} catch {
			case e: Exception => log.error("" ,e)
			throw e
		}
	liResult
 }//end of getOrdNrAndTid
  
 /**
  * Check for already existing orders  for the given deldays which are not part of the filter cretirea
  * @todo : If required need to enable this method. 
  */
  def checkExistsOrds( hmGroupedArt: HashMap[String, ListBuffer[StkOrdArticleEntity]],filter:StkOrdSelectedFilterEntity,con: Connection): Int = {  	  	
  	var result  = 0  
  	var orderExists = false
		try {						
			val prstIns = con.prepareStatement("insert into ZB_TEMP_ORD_CHECK (lief_nr,lager_lief_nr,projekt_xd_id,liefer_dat) values( ?,?,? )")
			hmGroupedArt.foreach(ele=> { 
			  
			 /*
			  * Parsing the key to insert record into zb_bestellung table.
			  * Key format Example: 56931#42200#12.05.2012#1000000089
  		      */
  		      val arryKey  =  ele._1.split("#")
  		      if (arryKey.size > 0 ) {
  		    	  if(  ( DateUtil.getDate(arryKey(2)).before(filter.DelDayFrom) )
			    	|| ( DateUtil.getDate(arryKey(2)).after(filter.DelDayFrom) ) ) {
  		    		  	orderExists = true
  		    		  	log.debug("check for the date which is not in filter cretirea: ")
  		    		   	prstIns.setInt(1, arryKey(0).toInt)
  		    		   	prstIns.setInt(2, arryKey(1).toInt)
  		    		   	prstIns.setLong(3, arryKey(3).toLong)
						prstIns.setDate(4,DateUtil.toSqlDate(DateUtil.getDate(arryKey(2))) )  // ZB.LIEFER_DAT
						prstIns.addBatch()
  		    	  }
   		       }// end of arryKey.size
			})// end of foreach 

	 	   /*
			* only if atleast one delday  exists out of the given filter criteria this will be executed
			*/
			if (orderExists) {
			    prstIns.executeBatch()  // insert  lief_nr,lager_lief_nr,liefer_dat into  temp table ZB_TEMP_ORD_CHECK
				val pstmt  = con.prepareStatement(sqlTocheckExistsOrd.toString())
				log.debug(" sqlTocheckExistsOrd: "+sqlTocheckExistsOrd.toString())
				val rs = pstmt.executeQuery()
				while (rs.next()) {
					result = rs.getInt("cnt")
				}//end of while			
				if(rs != null) rs.close()
			}// end of  orderExists check
		 } catch {			
			case sqlE:SQLException => { 
				log.error("checkExistsOrds() failed :" ,sqlE)
				result = -1 
				throw sqlE
			}
			case e: Throwable => {
				log.error("checkExistsOrds() failed:" ,e)
				result = -1 
				throw e
			}			
		} finally {
		}//end of try
	result
  }//end of checkExistsOrds
  
 /**
  * Generate TID  for the table ZB_BESTELLUNG
  */
  def getTid(pstmt:PreparedStatement, con: Connection ): Long = {
        var seq: Long  = -1;
		try {
			if (con != null) {
				var rs = pstmt.executeQuery()
				if (rs.next()) seq = rs.getLong("tid")
			    if (rs != null) rs.close() 	 	
			}
		} catch {
			case sqlE:SQLException => { 
				log.error("getTid is failed:" ,sqlE) 
				throw sqlE
			}
			case e: Throwable => {
				log.error("getTid is failed:" ,e)  
				throw e
			}						
		} finally {
		}//end of try
	seq  	    	
  }//end of getTid
  
 /**
  * Generate new order number  
  */
  def getOrdNr(pstmt:PreparedStatement, con: Connection ): Long = {
        var seq: Long  = -1;
		try {
			if (con != null) {
				var rs = pstmt.executeQuery()
				if (rs.next()) seq = rs.getLong("ordNr")
			    if (rs != null) rs.close() 	 	
			}
		} catch {
			case sqlE:SQLException => { 
				log.error("getOrdNr is failed:" ,sqlE) 
				throw sqlE
			}
			case e: Throwable => {
				log.error("getOrdNr is failed:" ,e)  
				throw e
			}						
		} finally {
		}//end of try
	seq  	    	
  }//end of getOrdNr
  
 /**
  * To get the sales line id by giving project ID
  */
  def getProjectVlXdId(projXdId: Int,con:Connection): Int = {  	  	
  	var result:Int = -1  
		try {						
			val pstmt  = con.prepareStatement(sqlToFetchProjVlXdId)
			pstmt.setInt(1, projXdId)
			val rs = pstmt.executeQuery()
			while (rs.next()) {
				result = rs.getInt("PROJEKT_VL_XD_ID")
			}//end of while			
			if(rs != null) rs.close()
		} catch {			
			case sqlE:SQLException => { 
				log.error("Getting the project vl xd id failed for ga given proj xd id:" ,sqlE)
				throw sqlE
			}
			case e: Throwable => {
				log.error("Getting the project vl xd id failed for ga given proj xd id:" ,e)
				throw e
			}			
		} finally {
		}//end of try
	result
  }//end of Project Id
  
  
 /**
  * Insert a ordered article  record  into ZB_LIEF_BESTELLUNG  
  */
  def insertArtOrdRecord(parentTID: Long, ordId: Long, lbArtEnt: ListBuffer[StkOrdArticleEntity],filter:StkOrdSelectedFilterEntity,con: Connection, pstmt:PreparedStatement ): Int = {
  	var result = 0  	
  	var insertQuery: String = ""
  	var isRecExistQuery: String = """
						select count(*) as cnt  from zb_lief_bestellung zlb
						where  zlb.tid        = ? 
						and    zlb.bestell_nr = ?
						and    zlb.art_nr     = ?
						and    zlb.var        = ?
						and    zlb.gebi_nr    = ?

  			""" 
  	var isRecPstmt:PreparedStatement  = null  	  
  	var  updPstmt:PreparedStatement  = null
		try {

		  isRecPstmt  =con.prepareStatement(isRecExistQuery)
		  /*
 		   * Looping each article and inserting into zb_lief_bestellung table
		   */
		   lbArtEnt.foreach(artEle => {
			   
		        /*
		         * check if record exist for the tid,ordNr,art,var and gebi combination in zb_lief_bestellung
		         * if exists update the existing record else insert the new record.
		         */
		        val blnRecExists =   isRecExists (parentTID,ordId,artEle,con,isRecPstmt)
		        
		        if (blnRecExists) {
		          
		          val updPstmt   = con.prepareStatement(updateQuery)
		          				  /*
				   * Updating the order qty and price
				   */
				   updPstmt.setFloat(1,artEle.ordQty)              // quantity update 
				   if (artEle.ordPrice == 0f ) updPstmt.setNull(2, Types.NUMERIC) 
                   else  updPstmt.setDouble(2,(artEle.ordPrice).toDouble) // price update
				   
				   /* To set the maintenance fields */				   
				   updPstmt.setString(3,filter.loggedInUserID)
				   updPstmt.setTimestamp(4,DateUtil.utilDateToSqlTimestamp(new Date()))
				   
				  /*
				   * where Clause 
				   */
				   updPstmt.setInt(5,artEle.artNr)
				   updPstmt.setInt(6,artEle.varNr)
				   updPstmt.setInt(7,artEle.gebiNr)
				   updPstmt.setLong(8,parentTID)
				   
				  /* To execute the query to update a record*/
			  	   val result= updPstmt.executeUpdate()
		          
		        }else {  
		     
		       /*
			    * If article is not added then only add the article for the same group of assorment,supp,dc,delday   
			    */
			     pstmt.setLong(1,parentTID)
			     pstmt.setLong(2,ordId)
			     pstmt.setInt(3,artEle.artNr)
			     pstmt.setInt(4,artEle.varNr)
			     pstmt.setInt(5,artEle.gebiNr)
			     pstmt.setInt(6,artEle.subSysNr)
			     pstmt.setFloat(7,artEle.ordQty)  // bestell_menge
			     if (artEle.ordPrice == 0f ) pstmt.setObject(8, null) 
                 else   pstmt.setDouble(8,(artEle.ordPrice).toDouble) // price

 		          /* To set the maintenance fields */
	  		      pstmt.setString(9, filter.loggedInUserID)
	  		      pstmt.setTimestamp(10, DateUtil.utilDateToSqlTimestamp(new Date()))
	  		      pstmt.setString(11, filter.loggedInUserID)
	  		      pstmt.setTimestamp(12, DateUtil.utilDateToSqlTimestamp(new Date()))
	  		      pstmt.setInt(13, artEle.projektartikelId)
              pstmt.setFloat(14, artEle.mrp)
              pstmt.setFloat(15, artEle.vat)
              pstmt.setInt(16, artEle.EK_MWST)
              pstmt.setString(17, artEle.hsn)
	  		      pstmt.setFloat(18, artEle.cGST)
              pstmt.setFloat(19, artEle.sGST)
              pstmt.setFloat(20, artEle.iGST)
              pstmt.setFloat(21, artEle.cess)
	  		      pstmt.addBatch()  
		        }   
		   })  // end of lbArtEnt
		  
		  pstmt.executeBatch()
		} catch {
			case sqlE:SQLException => { 
				log.error("insertArtOrdRecord/Update is failed for TID:"+ parentTID + " and Article:  ",sqlE)
				result = -1 
				throw sqlE
			}
			case e: Throwable => {
				log.error("insertArtOrdRecord/Update is failed for TID:"+ parentTID + " and Article: "  ,e)
				result = -1 
				throw e
			}						
		} finally {
		  
		  if (isRecPstmt != null) isRecPstmt.close()
		  if (updPstmt   != null) updPstmt.close()
			
		}//end of try
	result  	    	
  }//end of insertArtOrdRecord   

  
  
 /*
  * check if record exist for the tid,ordNr,art,var and gebi combination in zb_lief_bestellung
  */
  def isRecExists(parentTID: Long, ordId: Long, art:StkOrdArticleEntity,  con: Connection ,pstmt:PreparedStatement): Boolean = {
        var result  = false;
		try {
			if (con != null) {
			  
			   pstmt.setLong(1,parentTID)
			   pstmt.setLong(2,ordId)
			   pstmt.setInt(3,art.artNr)
			   pstmt.setInt(4,art.varNr)
			   pstmt.setInt(5,art.gebiNr)
			   
				var rs  = pstmt.executeQuery()
				
				while (rs.next()) {	
					val	cnt = rs.getInt("cnt")	
				    if(cnt > 0) result = true
				}//end of while	
			    if (rs != null) rs.close() 	 	
			}
		} catch {
			case sqlE:SQLException => { 
				log.error("isRecExists is failed:" ,sqlE) 
				throw sqlE
			}
			case e: Throwable => {
				log.error("isRecExists is failed:" ,e)  
				throw e
			}						
		} finally {
		}//end of try
	result  	    	
  }//end of isRecExists
  
  
 /**
  * To update price and  quantity for the given articles. 
  */
  def UpdateChildRecords(hmGroupedArt: HashMap[String, ListBuffer[StkOrdArticleEntity]],filter:StkOrdSelectedFilterEntity,con: Connection): Int = { 
    var result = 0
		try {		
			/* update query  */
			val updPstmt   = con.prepareStatement(updateQuery)
			log.debug(" updQuery:"+updateQuery)
			
		   /*
			* loop through each prepared insert article list and insert header record and corresponding child record.
			*/
			hmGroupedArt.foreach(ele => { 
				   log.debug("update Key "+ele._1)
				   ele._2.foreach( updArt => {
				   log.debug(" ordQty:"+updArt.ordQty+" ordPrice:"+updArt.ordPrice+" artNr:"+updArt.artNr+" varNr:"+updArt.varNr+" gebiNr:"+updArt.gebiNr+" tid:"+updArt.tid)
				    
				  /*
				   * Updating the order qty and price
				   */
				   updPstmt.setFloat(1,updArt.ordQty)              // quantity update
				   if (updArt.ordPrice == 0f ) updPstmt.setNull(2, Types.NUMERIC) 
				   else  updPstmt.setDouble(2,(updArt.ordPrice).toDouble) //price update
				   
				   
				   /* To set the maintenance fields */				   
				   updPstmt.setString(3,filter.loggedInUserID)
				   updPstmt.setTimestamp(4,DateUtil.utilDateToSqlTimestamp(new Date()))
				   
				  /*
				   * where Clause 
				   */
				   updPstmt.setInt(5,updArt.artNr)
				   updPstmt.setInt(6,updArt.varNr)
				   updPstmt.setInt(7,updArt.gebiNr)
				   updPstmt.setLong(8,updArt.tid)
				   
				  /* To execute the query to update a record*/
			  	   val result= updPstmt.executeUpdate()
			  	   
				  }) // end of each article update
     		  }) // end of  hmGroupedArt loop
		  } catch {
			case sqlE:SQLException => { 
				log.error("Update operation is failed: for article: Query:"  ,sqlE)
				result = -1 
				throw sqlE
			}
			case e: Throwable => {
				log.error("Update operation is failed: for article: Query:"  ,e)
				result = -1 
				throw e
			}						
		} finally {
				/* do finally operations */
		}//end of try
	result  			
  }//end of UpdateChildRecords 
  
  /*
   * set Valid From & To Values: UFM-457
   */
  def setValidTillValue(params: StkOrdArticleEntity, supno: Int, con: Connection) = {
    var pstmt: PreparedStatement = null
    var rs: ResultSet = null
    try {
      log.debug("Query to set BUBP Permanent Value:" + validTillQry)

      pstmt = con.prepareStatement(validTillQry)
      pstmt.setInt(1, params.artNr)
      pstmt.setInt(2, params.varNr)
      pstmt.setInt(3, supno)
      rs = pstmt.executeQuery()
      while (rs.next) {
        params.validFrom_MD = DateUtil.toUtilDate(rs.getDate("valid_From"))
        val validTill = DateUtil.toUtilDate(rs.getDate("valid_To"))
        if (validTill != null) {
          params.validTo = Some(validTill)
          params.validFrom = Some(DateUtil.getNextDayDate())
        }
      }
    } catch {
      case sqlE: SQLException => {
        log.error("setValidTillValue Failed: ", sqlE)
      }
      case e: Throwable => {
        log.error(" Failed to run setValidTillValue ", e)
      }
    } finally {
      if (rs != null) rs.close()
      if (pstmt != null) pstmt.close()
    } //end of finally 
  } //end of setValidTillValue 
  
 /*
  * This query used to check  for the existing orders with temp table.
  */
   var sqlTocheckExistsOrd =  """
	    		select count(*)  as cnt 
	 			from zb_bestellung 
	 			where LIEF_NR||LAGER_LIEF_NR||PROJEKT_XD_ID||trunc(LIEFER_DAT) in (
	            		select LIEF_NR||LAGER_LIEF_NR||PROJEKT_XD_ID||trunc(LIEFER_DAT)
	            		from ZB_TEMP_ORD_CHECK
	            )

	   	"""
  /*
   * This query used to check  for the existing orders with temp table.
   */
   var OrdNrTidQuery =  """
	    		select bestell_nr  as ordNr
			       ,tid         as tid
			    from zb_bestellung 
			    where  bestell_typ    ='STOC'
			    and    bestell_status = 'NEW'
			    and    lief_nr        = ?
			    and    lager_lief_nr  = ?
			    and    liefer_dat     = ?
			    and    projekt_xd_id  = ?
	 	"""     
     
     
 /*
  * update query for the price and qty on ZB_LIEF_BESTELLUNG table based on the given  articles id  
  */
   var updateQuery = """ 
	   			update zb_lief_bestellung set bestell_menge = ? , ek_preis_eur = ? ,aend_pers_nr = ?, letz_aend_dat=?  where art_nr = ? and var = ? and gebi_nr = ? and tid = ? 
	   			"""

  /* Query to get the TID of ZB_BESTELLUNG table*/	
  var newTIDQuery = "SELECT TID_SEQ.NEXTVAL as tid FROM dual"    
    
 /* Query to get the NEW ORDER NUMBER . the -1 is done to avoid any duplication from the legacy sequence generation. refer to : generateUniqueOrderNumber() */	
  var newOrdNrQuery = "  select HBJ_SEQ02.nextval + (c02k01.C02P02_GET_PAR_N('ZB','BEST_NR_ADD', 99000000 )-1) ordNr from dual"
    
    
  /* Query to get the sales line id by giving the sales line number */	
  var sqlToFetchProjVlXdId = """
	    select a.PROJEKT_VL_XD_ID from zb_PROJEKTE_VL_XD a , zb_projekte_xd b
		where b.PROJEKT_XD_ID = ?
		and a.PROJEKT_XD_ID  = b.PROJEKT_XD_ID 
		and b.status != 'CLO' 
	  """    
  /* BUBP Permanent: UFM-457 */  
    val validTillQry =  """  
                        SELECT trunc(gueltig_ab) valid_From, trunc(gueltig_bis) valid_To
                            FROM ma_var_lief_dat
                             WHERE 1 = 1
                               AND art_nr = ?
                               AND var = ?
                               AND lief_nr = ?
                               AND trunc(sysdate+1) between gueltig_ab and gueltig_bis
                    """
    
 /** 
  * Query to insert a new STOC order record in zb_bestellung ( Header record ). 
  */	
  def getInsertHeaderTabQuery : String = {  	
    var insertPredQuery = """
    	insert into ZB_BESTELLUNG(tid,                                                               
          BESTELL_NR,                                                                      
          BESTELL_TYP,                                                                     
          BESTELL_DAT ,                                                                    
          LIEFER_DAT,                                                                      
          ERSTE_ZWEITE_LIEF_KZ,                                                            
          LIEF_NR,                                                                         
          LAGER_LIEF_NR,                                                                   
          STATUS ,                                                                         
          BESTELL_STATUS ,                                                                 
          BESTELL_ART,                                                                     
          PROJEKT_XD_ID,                                                                   
          PROJEKT_VL_XD_ID  ,                                                              
          HIER_LFD   ,                                                                     
          HIER_LFD_VL  ,                                                                   
          ZEITPUNKT_MARKT_IMPORT,                                                          
          LIEFER_DAT_NAECHST,                                                              
          LIEF_DAT_NAECHST_MARKT_ABW ,                                                     
          FAX_STATUS ,                                                                     
          KOMMENTAR ,                                                                       
          ERST_PERS_NR ,                                                                   
          ERST_DAT   ,                                                                     
          AEND_PERS_NR ,                                                                   
          LETZ_AEND_DAT ,
    	  EKSG_XD_ID 
    	) values(
    	 ?			--  TID          1
        ,? 			--  BESTELL_NR   2                                                        
        ,'STOC'     --  BESTELL_TYP                                                         
        ,trunc(sysdate) --  BESTELL_DAT                                                        
        ,?          --  LIEFER_DAT   3                                                       
        ,null       --  ERSTE_ZWEITE_LIEF_KZ                                               
        ,?          --  LIEF_NR    4                                                     
        ,?          --  LAGER_LIEF_NR    5                                                  
        ,'INITIAL'  --  STATUS                                                             
        ,'NEW'       --  BESTELL_STATUS                                                     
        ,null       --  BESTELL_ART
        ,?          --  PROJEKT_XD_ID    6                                                     
        ,?          --  PROJEKT_VL_XD_ID 7                                                       
        ,null       --  HIER_LFD    (store id)                                              
        ,null       --  HIER_LFD_VL                                                        
        ,null       --  ZEITPUNKT_MARKT_IMPORT                                             
        ,null       --  LIEFER_DAT_NAECHST                                                 
        ,null       --  LIEF_DAT_NAECHST_MARKT_ABW                                         
        ,null       --  FAX_STATUS                                                         
        ,null       --  KOMMENTAR                                                          
        ,?          --  ERST_PERS_NR  8                                                        
        ,?          --  ERST_DAT      9                                                       
        ,?          --  AEND_PERS_NR  10                                                       
        ,?         --  LETZ_AEND_DAT 11
        ,?)        --  EKSG_XD_ID  12
     """
  	insertPredQuery
  }//end of getInsertSTASQuery
  
  
 /** 
  * Query to insert a new STOC order record into zb_lief_bestellung (  chiled  record)  
  */	
  def getInsertZLBTabQuery : String = {  	
    var insertPredQuery = """
				insert into zb_lief_bestellung                                  
				(                                                               
				TID                            ,                                
				BESTELL_NR                     ,                                
				BESTELL_TYP                    ,                                
				ART_NR                         ,                                
				VAR                            ,                                
				GEBI_NR                        ,                                
				SUBSYS_ART_NR                  ,                                
				SOLL_MENGE                     ,                                
				BESTELL_MENGE                  ,                                
				EK_PREIS_EUR                   ,                                
				EK_PREIS_UKZ                   ,                                
				EK_PREIS                       ,                                
				LIEFER_MENGE                   ,                                
				ERST_PERS_NR                   ,                                
				ERST_DAT                       ,                                
				AEND_PERS_NR                   ,                                
				LETZ_AEND_DAT                  ,                                
				VERTEILTE_MENGE                ,                                
				ARTIKEL_STATUS                 ,                                
				PERS_NR_SPERR                  ,                                
				BESTELL_MENGE_LETZT            ,                                
				EK_PREIS_EUR_LETZT             ,                                
				VORBEST_XD_ID                  ,                                
				VORBEST_ART_XD_ID              ,                                
				PROJEKTARTIKEL_XD_ID           ,                                
				MARKT_BEST_LIEF_XD_ID          ,                                
				MARKT_BESTELL_ART_XD_ID        ,                                
				MARKT_BEST_LIEF_ART_XD_ID      ,                                
				MARKT_BESTELL_ART_LIEF_XD_ID   ,                                
				BESTELLUNG_XD_ID               ,                              
				MRP                            ,
        STSTZ                          ,  
        EK_MWST                        ,
        HSN                            ,
        CGST                           ,
        SGST                           ,
        IGST                           ,
        CESS                           
        )                                                               
				values                                                          
				(                                                               
					 ?									---TID          1                          
					,?									---BESTELL_NR   2                          
					,'STOC'	  					        ---BESTELL_TYP                    
					,?									---ART_NR      3                            
					,?									---VAR          4                          
					,?									---GEBI_NR       5                          
					,?									---SUBSYS_ART_NR   6                       
					,null			  				    ---SOLL_MENGE                             
				    ,?									---BESTELL_MENGE   7                     
					,?									---EK_PREIS_EUR     8                      
				    ,null								---EK_PREIS_UKZ                         
					,null								---EK_PREIS                               
				    ,null								---LIEFER_MENGE                         
					,?									---ERST_PERS_NR    9                       
					,?									---ERST_DAT         10                      
					,?									---AEND_PERS_NR       11                    
					,?									---LETZ_AEND_DAT       12                   
					,0								    ---VERTEILTE_MENGE                        
					,null								---ARTIKEL_STATUS                         
					,null								---PERS_NR_SPERR                          
					,null								---BESTELL_MENGE_LETZT                    
					,null								---EK_PREIS_EUR_LETZT                     
					,null								---VORBEST_XD_ID                          
					,null								---VORBEST_ART_XD_ID                      
					,?   								---PROJEKTARTIKEL_XD_ID 13                  
					,null								---MARKT_BEST_LIEF_XD_ID                  
					,null								---MARKT_BESTELL_ART_XD_ID                
					,null								---MARKT_BEST_LIEF_ART_XD_ID              
					,null								---MARKT_BESTELL_ART_LIEF_XD_ID           
					,null								---BESTELLUNG_XD_ID  
          ,?                  ---MRP 14
          ,?                  ---VAT 15
          ,?                  ---EK_MWST (vat indicator) 16
          ,?                  ---HSN 17
          ,?                  ---CGST 18
          ,?                  ---SGST 19
          ,?                  ---IGST 20
          ,?                  ---CESS 21                     
				                                                                
				)                                                               
    	"""
  	insertPredQuery
  }//end of getInsertSTASQuery
}//end of main class