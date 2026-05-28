package net.metrosystems.ufm.storequantities.entity

import java.sql.{CallableStatement, Connection, PreparedStatement, ResultSet, SQLException}
import java.util.Date

import scala.annotation.serializable
import scala.collection.mutable.ListBuffer

import net.metrosystems.base.persistence.DBGlue
import net.metrosystems.base.util.DateUtil
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.{RootApp, RootAppConstants}

import scala.concurrent._
import ExecutionContext.Implicits.global
import scala.util.Success
import scala.util.Failure


@serializable 
class StoreQtyInsUpdGlue extends DBGlue[StoreQtyArticleEntity]{
  
 def defaultMapping = (rs: ResultSet) => new StoreQtyArticleEntity(
		 														 	 rs.getInt("artNr")
									                                ,rs.getInt("varNr")
									                                ,rs.getInt("gebiNr")
									                                ,rs.getInt("sortGrp")
									                                ,rs.getInt("subSysNr")
									                                ,""
									                                ,""
									                                ,0
									                                ,0L
									                                ,0L
															 )
  def loadAll() = _load("",Nil)
  def load(id: Int) = _load("", List(id)).head  
  def save() = {}
  def save(entitiy: StoreQtyArticleEntity) = {}
  def update(entity: StoreQtyArticleEntity) = {}  
  val dateFormat = DateUtil.dateFormat  
  

 def insertOrUpdateHeaderTabRecord( hmSQrdInf:  ListBuffer[StoreQtyArticleEntity],filter: StoreQtySelectedFilterEntity,con: Connection): Int = {
   
	   var result = 0
	   var insertParentQuery: String = ""
	   var insertChildQuery: String = ""
	   var idPstmt:PreparedStatement = null
	   var pstmt:PreparedStatement = null
	   var childPstmt:PreparedStatement = null
  	   var IdPstmt:PreparedStatement = null
  	   var isChildExistPstmt:PreparedStatement = null	   
	   var existingParentIdPstmt:PreparedStatement = null
	   
	   var parentIDForCutOfftime1 	      = 0L
	   var parentIDForCutOfftime2 	      = 0L
	   
	   var pos                = 0
	   var qty                = 0f
 		try {
 		  
 		  
		 	   /*
				* To get the parent id
				*/
  			     idPstmt  = con.prepareStatement(parentIdQuery)
 		  
	 		    /*
				 * To get the parent id for store hier lfd 
				 */
				 existingParentIdPstmt  = con.prepareStatement(existingParentIdQuery.toString)
 		   		  
					 
 		  
 				/* Get the required insert query to insert records in zb_t_markt_best_temp_xd */
 				  insertParentQuery = getInsertParentQuery
 				  pstmt   = con.prepareStatement(insertParentQuery)

 				/* Get the required insert query to insert records in zb_t_markt_best_temp_art_xd */
 				  insertChildQuery = getInsertChildQuery
 				  childPstmt   = con.prepareStatement(insertChildQuery)

 				  isChildExistPstmt= con.prepareStatement(existingChildQuery)
				  IdPstmt  = con.prepareStatement(childIdQuery)
 				  
					 log.debug(" childIdQuery:"+childIdQuery)
					 log.debug(" existingChildQuery:"+existingChildQuery)
 				  
 				    log.debug(" parentIdQuery:"+parentIdQuery) 				  
 				    log.debug(" insertParentQuery:"+insertParentQuery)
 				    log.debug(" existingParentIdQuery:"+existingParentIdQuery) 				  
 				  
 				  
  			     	/*
  			     	 * Check record exists for cutofftime1 
  			     	 */ 				    
 				  	parentIDForCutOfftime1 =getParentIdForStoreHierLfd(filter.ordDay, filter.storeHierLfd,1,filter.puar,hmSQrdInf.head.projetId,existingParentIdPstmt,  con )
				  	
 				  	/*
 				  	 *insert record for cutofftime2
 				  	 */
 				  	if(parentIDForCutOfftime1 == -1) {
	 					  /*
			  		      * Get the markt_best_temp_xd_id  from the sequence HBI_SEQ01.NEXTVAL 
			  		      */  				  	  
	 				  	  parentIDForCutOfftime1 =   getParentId (idPstmt, con)	
						  /* Assign the values and insert a record for each  header table */
		 			      pstmt.setLong(1,parentIDForCutOfftime1) 			  // markt_best_temp_xd_id
						  pstmt.setDate(2, DateUtil.toSqlDate(filter.ordDay))
			  		      pstmt.setLong(3,filter.storeHierLfd.toInt) 			  // hier_lfd
			  		      pstmt.setString(4, RootAppConstants.STATUS_NEW)
			  		      
			  		      /* To set the maintenance fields */
			  		      pstmt.setString(5, filter.loggedInUserID)
			  		      pstmt.setTimestamp  (6, DateUtil.utilDateToSqlTimestamp(new Date()))
			  		      pstmt.setString(7, filter.loggedInUserID)
			  		      pstmt.setTimestamp  (8, DateUtil.utilDateToSqlTimestamp(new Date()))
	
			  		      pstmt.setInt(9, 1) 			  // best_ende_zeit  for cutofftime 1 
			  		      pstmt.setInt(10, filter.puar.toInt) 			          // eksg
                  pstmt.setLong(11, hmSQrdInf.head.projetId)         //project Id
	
			  		      /* To execute the query to insert a record*/
			  		     val blnHeadResult =  pstmt.execute()
			  		     if(blnHeadResult)log.debug(" cutofftime1 header redord successfully inserted ...")
						/*
						 * loop through each prepared insert article list and insert header record and corresponding child record.
						 */
 				  		hmSQrdInf.foreach( artEle =>   {
					  		/*
					       * Insert record into the zb_t_markt_best_temp_art_xd table  for cutofftime2
					       */
			  		         if ( artEle.delDay1 != null  && artEle.isQty1Modified)  {
			  		         /* if(artEle.splitEnty1.qty1 > 0f  ) result =  insertChildRecords(parentIDForCutOfftime1,artEle,filter,0, artEle.splitEnty1.qty1,artEle.delDay1,con,childPstmt,IdPstmt,isChildExistPstmt)
					  		     if(artEle.splitEnty1.qty2 > 0f  ) result =  insertChildRecords(parentIDForCutOfftime1,artEle,filter,0, artEle.splitEnty1.qty2,artEle.delDay1,con,childPstmt,IdPstmt,isChildExistPstmt)
					  		     if(artEle.splitEnty1.qty3 > 0f  ) result =  insertChildRecords(parentIDForCutOfftime1,artEle,filter,0, artEle.splitEnty1.qty3,artEle.delDay1,con,childPstmt,IdPstmt,isChildExistPstmt)
					  		     if(artEle.splitEnty1.qty4 > 0f  ) result =  insertChildRecords(parentIDForCutOfftime1,artEle,filter,0, artEle.splitEnty1.qty4,artEle.delDay1,con,childPstmt,IdPstmt,isChildExistPstmt)
			  		         */
			  		          if(artEle.splitEnty1.qty1 >= 0f || artEle.splitEnty1.qty2 >= 0f || artEle.splitEnty1.qty3 >= 0f || artEle.splitEnty1.qty4 >= 0f ) result =  insertOrUpdateChildRecords(parentIDForCutOfftime1,artEle,artEle.isQty1Modified,filter,0, artEle.splitEnty1.qty1,artEle.splitEnty1.qty2,artEle.splitEnty1.qty3,artEle.splitEnty1.qty4,artEle.delDay1,con,childPstmt,IdPstmt,isChildExistPstmt)  
			  		         }
 				  		}) // end of loop 			  		     
			  		     
			  		     
			  		     
 				  	}else  {
						/*
						 * loop through each prepared insert article list and insert header record and corresponding child record.
						 */
 				  		hmSQrdInf.foreach( artEle =>   {
					  		/*
					       * Insert record into the zb_t_markt_best_temp_art_xd table  for cutofftime2
					       */
			  		         if ( artEle.delDay1 != null && artEle.isQty1Modified  )  {
			  		           /* if(artEle.splitEnty1.qty1 > 0f  ) result =  insertChildRecords(parentIDForCutOfftime1,artEle,filter,0, artEle.splitEnty1.qty1,artEle.delDay1,con,childPstmt,IdPstmt,isChildExistPstmt)
					  		     if(artEle.splitEnty1.qty2 > 0f  ) result =  insertChildRecords(parentIDForCutOfftime1,artEle,filter,0, artEle.splitEnty1.qty2,artEle.delDay1,con,childPstmt,IdPstmt,isChildExistPstmt)
					  		     if(artEle.splitEnty1.qty3 > 0f  ) result =  insertChildRecords(parentIDForCutOfftime1,artEle,filter,0, artEle.splitEnty1.qty3,artEle.delDay1,con,childPstmt,IdPstmt,isChildExistPstmt)
					  		     if(artEle.splitEnty1.qty4 > 0f  ) result =  insertChildRecords(parentIDForCutOfftime1,artEle,filter,0, artEle.splitEnty1.qty4,artEle.delDay1,con,childPstmt,IdPstmt,isChildExistPstmt)
			  		        */ 
			  		         if(artEle.splitEnty1.qty1 >= 0f || artEle.splitEnty1.qty2 >= 0f || artEle.splitEnty1.qty3 >= 0f || artEle.splitEnty1.qty4 >= 0f ) result =  insertOrUpdateChildRecords(parentIDForCutOfftime1,artEle,artEle.isQty1Modified,filter,0, artEle.splitEnty1.qty1,artEle.splitEnty1.qty2,artEle.splitEnty1.qty3,artEle.splitEnty1.qty4,artEle.delDay1,con,childPstmt,IdPstmt,isChildExistPstmt)
					  		     
			  		         
			  		         }
 				  		}) // end of loop 
 				  	  
 				  	} // end of IF 
 				  
  			     
  			     
  			     
  			     	/*
  			     	 * Check record exists for cutofftime2 
  			     	 */
 				  	parentIDForCutOfftime2 =getParentIdForStoreHierLfd(filter.ordDay, filter.storeHierLfd,2,filter.puar,hmSQrdInf.head.projetId,existingParentIdPstmt,  con )
  			     
 				  	/*
 				  	 *insert record for cutofftime2
 				  	 */
 				  	if(parentIDForCutOfftime2 == -1) {
	 					  /*
			  		      * Get the markt_best_temp_xd_id  from the sequence HBI_SEQ01.NEXTVAL 
			  		      */  				  	  
	 				  	  parentIDForCutOfftime2 =   getParentId (idPstmt, con)	
						  /* Assign the values and insert a record for each  header table */
		 			      pstmt.setLong(1,parentIDForCutOfftime2) 			  // markt_best_temp_xd_id
						  pstmt.setDate(2, DateUtil.toSqlDate(filter.ordDay))
			  		      pstmt.setLong(3,filter.storeHierLfd.toInt) 			  // hier_lfd
			  		      pstmt.setString(4, RootAppConstants.STATUS_NEW)
			  		      
			  		      /* To set the maintenance fields */
			  		      pstmt.setString(5, filter.loggedInUserID)
			  		      pstmt.setTimestamp  (6, DateUtil.utilDateToSqlTimestamp(new Date()))
			  		      pstmt.setString(7, filter.loggedInUserID)
			  		      pstmt.setTimestamp  (8, DateUtil.utilDateToSqlTimestamp(new Date()))
	
			  		      pstmt.setInt(9, 2) 			  // best_ende_zeit  for cutofftime 1 
			  		      pstmt.setInt(10, filter.puar.toInt) 			          // eksg
	                pstmt.setLong(11, hmSQrdInf.head.projetId)                // project id
			  		      /* To execute the query to insert a record*/
			  		     val blnHeadResult =  pstmt.execute()
			  		     if(blnHeadResult)log.debug(" cutofftime2 header redord successfully inserted ...")
			  		     /*
						 * loop through each prepared insert article list and insert header record and corresponding child record.
						 */
 				  		hmSQrdInf.foreach( artEle =>   {
						  		/*
						       * Insert record into the zb_t_markt_best_temp_art_xd table for cutofftime2
						       */
			  		         if ( artEle.delDay2 != null && artEle.isQty2Modified )  {
			  		         /*if(artEle.splitEnty2.qty1 > 0f  ) result =  insertChildRecords(parentIDForCutOfftime2,artEle,filter,0, artEle.splitEnty2.qty1,artEle.delDay2,con,childPstmt,IdPstmt,isChildExistPstmt)
					  		     if(artEle.splitEnty2.qty2 > 0f  ) result =  insertChildRecords(parentIDForCutOfftime2,artEle,filter,0, artEle.splitEnty2.qty2,artEle.delDay2,con,childPstmt,IdPstmt,isChildExistPstmt)
					  		     if(artEle.splitEnty2.qty3 > 0f  ) result =  insertChildRecords(parentIDForCutOfftime2,artEle,filter,0, artEle.splitEnty2.qty3,artEle.delDay2,con,childPstmt,IdPstmt,isChildExistPstmt)
					  		     if(artEle.splitEnty2.qty4 > 0f  ) result =  insertChildRecords(parentIDForCutOfftime2,artEle,filter,0, artEle.splitEnty2.qty4,artEle.delDay2,con,childPstmt,IdPstmt,isChildExistPstmt)
			  		         */
			  		         if(artEle.splitEnty2.qty1 >= 0f || artEle.splitEnty2.qty2 >= 0f || artEle.splitEnty2.qty3 >= 0f || artEle.splitEnty2.qty4 >= 0f ) result =  insertOrUpdateChildRecords(parentIDForCutOfftime2,artEle,artEle.isQty2Modified,filter,0, artEle.splitEnty2.qty1,artEle.splitEnty2.qty2,artEle.splitEnty2.qty3,artEle.splitEnty2.qty4,artEle.delDay2,con,childPstmt,IdPstmt,isChildExistPstmt)  
			  		         }
 				  			}) // end of foreach			  		     
			  		     
 				  	}else  {  			     
						/*
						 * loop through each prepared insert article list and insert header record and corresponding child record.
						 */
 				  		hmSQrdInf.foreach( artEle =>   {
						  		/*
						       * Insert record into the zb_t_markt_best_temp_art_xd table for cutofftime2
						       */
			  		         if ( artEle.delDay2 != null && artEle.isQty2Modified )  {
			  		            /* if(artEle.splitEnty2.qty1 > 0f  ) result =  insertChildRecords(parentIDForCutOfftime2,artEle,filter,0, artEle.splitEnty2.qty1,artEle.delDay2,con,childPstmt,IdPstmt,isChildExistPstmt)
					  		     if(artEle.splitEnty2.qty2 > 0f  ) result =  insertChildRecords(parentIDForCutOfftime2,artEle,filter,0, artEle.splitEnty2.qty2,artEle.delDay2,con,childPstmt,IdPstmt,isChildExistPstmt)
					  		     if(artEle.splitEnty2.qty3 > 0f  ) result =  insertChildRecords(parentIDForCutOfftime2,artEle,filter,0, artEle.splitEnty2.qty3,artEle.delDay2,con,childPstmt,IdPstmt,isChildExistPstmt)
					  		     if(artEle.splitEnty2.qty4 > 0f  ) result =  insertChildRecords(parentIDForCutOfftime2,artEle,filter,0, artEle.splitEnty2.qty4,artEle.delDay2,con,childPstmt,IdPstmt,isChildExistPstmt)
			  		        */
			  		         if(artEle.splitEnty2.qty1 >= 0f || artEle.splitEnty2.qty2 >= 0f || artEle.splitEnty2.qty3 >= 0f || artEle.splitEnty2.qty4 >= 0f ) result =  insertOrUpdateChildRecords(parentIDForCutOfftime2,artEle,artEle.isQty2Modified,filter,0, artEle.splitEnty2.qty1,artEle.splitEnty2.qty2,artEle.splitEnty2.qty3,artEle.splitEnty2.qty4,artEle.delDay2,con,childPstmt,IdPstmt,isChildExistPstmt)  
			  		         }
 				  		}) // end of foreach
 				  }	// end of if 

 				  	
		  } catch {
			case sqlE:SQLException => { 
				log.error("insertHeaderTabRecord()Insert operation is failed: for article: Query:"  ,sqlE)
				result = -1  
				throw sqlE
			}
			case e: Throwable => {
				log.error("insertHeaderTabRecord()Insert operation is failed: for article: Query:"  ,e)
				result = -1 
				throw e
			}						
		} finally {
				/* do finally operations */
		    	if (childPstmt != null) childPstmt.close()
		    	if(IdPstmt != null) IdPstmt.close()
		    	if(isChildExistPstmt != null) isChildExistPstmt.close()
		}//end of try
 		  
 result
 } ///insertHeaderTabRecord 
  
  
  def insertOrUpdateChildRecords(parentTID: Long,  artEnt: StoreQtyArticleEntity,qtyModified:Boolean,filter:StoreQtySelectedFilterEntity,pos:Int, qty:Float,qty2:Float,qty3:Float,qty4:Float,delDay:Date ,con: Connection, pstmt:PreparedStatement, IdPstmt:PreparedStatement,isChildExistPstmt:PreparedStatement): Int = {
  	var result = 0 
  	var updPstmt:PreparedStatement = null

  	  try {
  		  	
  		  	log.debug( " insertChildRecords=> parentTID:"+parentTID+ " artEnt.projetArticleId:"+artEnt.projetArticleId+" :pos"+pos)

  	         val isRecExist = isChildRecExists(pos,artEnt.projetArticleId,parentTID,isChildExistPstmt, con)
  	         updPstmt   = con.prepareStatement(updQueryNew)
  	         
  	         /*if already child record exists for pos ,projectarticleXdID and parentId then skip the insert into child table*/	
  	         if(!isRecExist) {
					 
					 /*
			  		  * Get the child Id  from the sequence  
			  		  */
		  		     var id = getChildId (IdPstmt, con)  
		
		  		     pstmt.setLong(1,id)   									//markt_best_temp_art_xd_id
		  		     pstmt.setInt(2,pos)   									//markt_bestell_pos
		  		     pstmt.setInt(3,artEnt.subSysNr)   						//subsys_art_nr
		  		     pstmt.setFloat(4,qty)   								//soll_menge
		  		     pstmt.setFloat(5,qty2)   								//soll_menge
		  		     pstmt.setFloat(6,qty3)   								//soll_menge
		  		     pstmt.setFloat(7,qty4)   								//soll_menge
		  		     pstmt.setDate(8, DateUtil.toSqlDate(delDay) )  //liefer_dat
		  		     
				      /* To set the maintenance fields */
				      pstmt.setString(9, filter.loggedInUserID)
				      pstmt.setTimestamp  (10, DateUtil.utilDateToSqlTimestamp(new Date()))
				      pstmt.setString(11, filter.loggedInUserID)
				      pstmt.setTimestamp  (12, DateUtil.utilDateToSqlTimestamp(new Date()))
		  		     
		  		     
		  		     pstmt.setLong(13,artEnt.projetArticleId)   			//projektartikel_xd_id
		  		     pstmt.setLong(14,parentTID)   							//markt_best_temp_xd_id
		  		     
		  		     if( artEnt.comments !=None ) {
		  		    	 pstmt.setString(15,artEnt.comments.asInstanceOf[Option[String]].get)     				//kommentar
		  		     }else pstmt.setString(15,null)
		  		     
		  		     
		  		     pstmt.setFloat(16,qty)   								//vk_menge
		  		     pstmt.setLong(17,artEnt.salesBdl)    					//vk_gebi_nr
		  		      pstmt.setInt(18,artEnt.dcNr)    					//dc number
		  		     /* To execute the query to update a record*/
					 val result= pstmt.executeUpdate()
  	        }
  	         else if(qtyModified) {
  	            execUpdStmtNew(updPstmt,qty
				 	          ,qty2
				 	          ,qty3
				 	          ,qty4
				 			   	  ,1
				 			   	  ,artEnt.comments  
				 			   	  ,artEnt.projetArticleId
				 			   	  ,parentTID				 			   	 			   	  
				 			   	  ,filter)
  	         }
		} catch {
			case sqlE:SQLException => { 
				log.error("insertChildRecords(),insertArtOrdRecord/Update is failed :"+ parentTID ,sqlE)
				result = -1 
				throw sqlE
			}
			case e: Throwable => {
				log.error("insertChildRecords(),insertArtOrdRecord/Update is failed :"+ parentTID ,e)
				result = -1 
				throw e
			}						
		} finally {
		  if(updPstmt != null) updPstmt.close()
		}//end of try
  	
  	
  	result  	    	
  }//end of insertChildRecords   

  
  
  
  
   /**
  * Generate ID  for the table markt_best_temp_xd_id
  */
  def getParentId(pstmt:PreparedStatement, con: Connection ): Long = {
        var seq: Long  = -1;
		try {
			if (con != null) {
				var rs = pstmt.executeQuery()
				if (rs.next()) seq = rs.getLong("id")
			    if (rs != null) rs.close() 	 	
			}
		} catch {
			case sqlE:SQLException => { 
				log.error("getParentId() is failed:" ,sqlE) 
				throw sqlE
			}
			case e: Throwable => {
				log.error("getParentId() is failed:" ,e)  
				throw e
			}						
		} finally {
		}//end of try
	seq  	    	
  }//end of getParentId 
  

  
   /**
  * Generate ID  for the table markt_best_temp_xd_id
  */
  def getParentIdForStoreHierLfd(ordDay:Date, StoreHierLfd:String,cutOffTime:Int,puar:String,proId:Long,pstmt:PreparedStatement, con: Connection ): Long = {
        var seq: Long  = -1;
        var rs : ResultSet = null
        
		try {
		  
			pstmt.setInt(1,StoreHierLfd.toInt)
			pstmt.setDate(2,DateUtil.toSqlDate(ordDay))
			pstmt.setInt(3,cutOffTime)
			pstmt.setInt(4,puar.toInt)
      pstmt.setLong(5,proId)
			if (con != null) {
				rs = pstmt.executeQuery()
				if (rs.next()) seq = rs.getLong("id")
			}
		} catch {
			case sqlE:SQLException => { 
				log.error("getParentIdForStoreHierLfd() is failed:" ,sqlE)
				
				throw sqlE
			}
			case e: Throwable => {
				log.error("getParentIdForStoreHierLfd() is failed:" ,e)  
				throw e
			}						
		} finally {
		  if (rs != null) rs.close() 	
		}//end of try
	seq  	    	
  }//end of getParentIdForStoreHierLfd   
  

  
  
     /**
  * check child rec existence
  */
  def isChildRecExists(pos:Int, projArtXdId:Long,parentId:Long,pstmt:PreparedStatement, con: Connection ): Boolean = {
        var result: Boolean  = false
        var rs : ResultSet = null
		try {

			//pstmt.setInt(1,pos)
			pstmt.setLong(1, projArtXdId)
			pstmt.setLong(2, parentId)
			if (con != null) {
				rs = pstmt.executeQuery()
				if (rs.next()) 
				  { val cnt = rs.getLong("cnt")
				  	if(cnt ==0 ) result = false else result= true
				  } 
				
			}
		} catch {
			case sqlE:SQLException => { 
				log.error("isChildRecExists() is failed:" ,sqlE)
				
				throw sqlE
			}
			case e: Throwable => {
				log.error("isChildRecExists() is failed:" ,e)  
				throw e
			}						
		} finally {
		  if (rs != null) rs.close() 	 
		}//end of try
	result  	    	
  }//end of isChildRecExists  
  
  
  
  
  
   /**
  * Generate new getVorbestArtXdId
  */
  def getChildId(pstmt:PreparedStatement, con: Connection ): Long = {
        var seq: Long  = -1
        var rs : ResultSet = null
		try {
			if (con != null) {
				rs = pstmt.executeQuery()
				if (rs.next()) seq = rs.getLong("id")
			}
		} catch {
			case sqlE:SQLException => { 
				log.error("getChildId is failed:" ,sqlE) 
				throw sqlE
			}
			case e: Throwable => {
				log.error("getChildId is failed:" ,e)  
				throw e
			}						
		} finally {
		  if (rs != null) rs.close()
		}//end of try
	seq  	    	
  } //end of getChildId 

  def doRelease(filter: StoreQtySelectedFilterEntity, cutOffTimeNumber: Int,proIdList:List[Long]): String = {
    var result = ""
    val startTime = DateUtil.getLogTime
    try {
      setRunStatus(filter, cutOffTimeNumber,proIdList) match {
        case x if (x > 0) => {
          (cutOffTimeNumber != RootAppConstants.COT2) match { // 1EGT185305 - change of store import process => If COT2 then do not call export routine.Only update the status to "WAIT"
            case true => {
              //new Actor { override def act() = { releaseOrds(filter, cutOffTimeNumber) } }.start
              exportOrders(filter, cutOffTimeNumber).onComplete {
                case Success(str) => { log.info("Export is executed successfully: " + str + " ( USER [ " + filter.loggedInUserID + " ]  STORE  [" + filter.sid + "] cutOffTimeNumber [" + cutOffTimeNumber + "] Total  " + DateUtil.getLogDuration(startTime) + " )") }
                case Failure(ex) => { log.info("Export  execution is failed: " + ex) }
              }
              result = "Export is  triggered successfully"
            }
            case _ => result = "COT2 status updated successfully"
          } // end of COT2  match 
        }
        case _ => result = "Export is not triggered "
      } // end of  setRunStatus()
    } catch {
      case e: Exception =>
        log.error(" doRelease():" ,e)
        throw e
    } finally {
      //do finally operations if required.
    } //end of finally 

    result
  } // end of doRelease()

  private def exportOrders(filter: StoreQtySelectedFilterEntity, cutOffTimeNumber: Int) = future {
	   releaseOrds(filter, cutOffTimeNumber)
   
  } 
  
  def setRunStatus4DSD(ordNumbers:String,newStatus:String)={
    var   con = RootApp.datasource.getConnection()
    var result = 0
    var pstmt: PreparedStatement = null
    try {
       val UpdOrdStatusToRUNQuery= getUpdOrdStatusToRUN(ordNumbers)
      pstmt = con.prepareStatement(UpdOrdStatusToRUNQuery)
      log.debug(" DSDUpdateOrdTORUNStatusQuery : " + UpdOrdStatusToRUNQuery)
      pstmt.setString(1, newStatus) // new Status
      result = pstmt.executeUpdate()  
    } catch {
      case sqlE: SQLException => {
        log.error("updateDSDOrderStatus() SQL operation is failed")
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("updateDSDOrderStatus() operation is failed")
        result = -1
        throw e
      }
    } finally {
    if (pstmt != null) pstmt.close()
    if(con!=null){
       con.close()}
    } //end of try
    result
    
  }
  
  def getUpdOrdStatusToRUN(ordNums: String): String = {
  val UpdOrdStatusToRUNQuery = 
              """update zb_bestellung set bestell_status= ? where 
      bestell_nr in(""" + ordNums + """)"""  
         
              UpdOrdStatusToRUNQuery
  }

  /*
   * set DSD order status: UFM-483
   */
  def getOrdStatus4DSD(projID: Long, delDay: Date): Boolean = {
    var con = RootApp.datasource.getConnection()
    var pstmt: PreparedStatement = null
    var rs: ResultSet = null
    var status: String = ""
    var result = false
    try {
      log.debug("Query to set DSD Order Status :" + statusofDSDOrdQry)
      pstmt = con.prepareStatement(statusofDSDOrdQry)
      pstmt.setLong(1, projID)
      pstmt.setDate(2, DateUtil.toSqlDate(delDay))
      rs = pstmt.executeQuery()
      while (rs.next) {
        status = rs.getString("status")
        status match {
          case "EXP" => result = false
          case "IWO" | "RUN" | "NEW" | "NOTIFIED" | "EPR" => result = true
          case _ => result = false
        }
      }
    } catch {
      case sqlE: SQLException => {
        log.error("getOrdStatus4DSD Failed: ", sqlE)
      }
      case e: Throwable => {
        log.error(" Failed to run getOrdStatus4DSD ", e)
      }
    } finally {
      if (con != null) con.close()
      if (rs != null) rs.close()
      if (pstmt != null) pstmt.close()
    } //end of finally 
    result
  } //end of getOrdStatus4DSD

  def getOrdStat4DSD(ordNum: String): String = {
    var con = RootApp.datasource.getConnection()
    var pstmt: PreparedStatement = null
    var rs: ResultSet = null
    var status: String = ""
    try {
      log.debug("Query to set DSD Order Status :" + dsdOrdStatusQry)
      pstmt = con.prepareStatement(dsdOrdStatusQry)
      pstmt.setString(1, ordNum)
      rs = pstmt.executeQuery()
      if (rs.next()) {
        status = rs.getString("status")
      }
    } catch {
      case sqlE: SQLException => {
        log.error("getOrdStat4DSD Failed: ", sqlE)
      }
      case e: Throwable => {
        log.error(" Failed to run getOrdStat4DSD ", e)
      }
    } finally {
      if (con != null) con.close()
      if (rs != null) rs.close()
      if (pstmt != null) pstmt.close()
    } //end of finally 
    status
  } //end of getOrdStat4DSD
  
 def setRunStatus(filter: StoreQtySelectedFilterEntity, cutOffTimeNumber: Int,proIdList:List[Long]): Int = {
    var result:Int = -1
    var con: Connection = null
    var pstmt: PreparedStatement = null
    try {
    	log.info("  USER [ "+ filter .loggedInUserID +" ]  STORE  ["+ filter.sid +"]  Start: setRunStatus() "); val startTime = DateUtil.getLogTime
      /*Get DB Connection*/
      con = RootApp.datasource.getConnection()
       con.setAutoCommit(false)
      log.info(" storeHierarchyNumber:" + filter.storeHierLfd + " salesLineHierarchyNumber:" + RootApp.vl_HierLfd
        + " ordDay:" + filter.ordDay + " puar:" + filter.puar + " cutOffTimeNumber:" + cutOffTimeNumber)
        
      pstmt = con.prepareStatement(setStatusQry4Rel)
      proIdList.foreach(proId =>{ 
      /* set the input values */
      if(cutOffTimeNumber ==  RootAppConstants.COT2 )    pstmt.setString(1, RootAppConstants.STATUS_WAIT) //  if COT2 then status should updated to "WAIT" [1EGT185305 - change of store import process]
      else 					        pstmt.setString(1, RootAppConstants.STATUS_RUN)
      pstmt.setInt(2, filter.storeHierLfd.toInt)
      pstmt.setDate(3, DateUtil.toSqlDate(filter.ordDay))
      pstmt.setInt(4, filter.puar.toInt)
      pstmt.setInt(5, cutOffTimeNumber)
      pstmt.setString(6, RootAppConstants.STATUS_NEW)
      pstmt.setLong(7, proId)
      pstmt.addBatch()
      })
      
      /* Execute the procedure call */
      pstmt.executeBatch()
      result = 1
      con.commit()
      log.info("  USER [ "+ filter .loggedInUserID +" ]  STORE  ["+ filter.sid +"]  End: setRunStatus(): setRunStatus() method duration " + DateUtil.getLogDuration(startTime))
    } catch {
      case e: Exception => {
        con.rollback()
        log.error(" setRunStatus():" ,e)
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close()
      if (con != null) con.close()
    } //end of finally    

    result
  } // end of setRunStatus

   
  val setStatusQry4Rel =  
  """
  UPDATE zb_t_markt_best_temp_xd a
      SET a.status = ?,
          a.letz_aend_dat = SYSDATE
    WHERE 1=1 
      and hier_lfd    = ?
      and trunc(bestell_dat) = ?
      and eksg       = ?
      and best_ende_zeit  = ?
      and status      = ?
      and projekt_xd_id=?
  """  
   
   /*
    * release orders based on the cutoff time
    */
   def releaseOrds (filter:StoreQtySelectedFilterEntity,cutOffTimeNumber:Int):String = {
     
     var result = ""
     var con: Connection = null 
     var stmt: CallableStatement = null
     try {
    	   log.info("Start releaseOrds(): "+ System.currentTimeMillis())
    	   /*Get DB Connection*/
    	 	con = RootApp.datasource.getConnection()
	
    	   log.info(" storeHierarchyNumber:"+filter.storeHierLfd+" salesLineHierarchyNumber:"+RootApp.vl_HierLfd
    	       +" ordDay:"+filter.ordDay+" puar:"+filter.puar+" cutOffTimeNumber:"+cutOffTimeNumber)
    	 	stmt  = con.prepareCall("{ ? = call zb500k01.import_store_orders_from_ufm2(?, ?, ?, ?,?)}")

    	 	stmt.registerOutParameter(1, java.sql.Types.VARCHAR)
			/* set the input values */
			stmt.setInt(2, filter.storeHierLfd.toInt)
			stmt.setInt(3, RootApp.vl_HierLfd)
			stmt.setDate(4, DateUtil.toSqlDate(filter.ordDay))
			stmt.setInt(5, filter.puar.toInt)
			stmt.setInt(6, cutOffTimeNumber)

			/* Execute the procedure call */
			stmt.execute();

			/* Fetch the result from the out parameters */
			result = stmt.getString(1)
			
			log.info( " releaseOrds() => result:"+result)
			log.info("End releaseOrds(): "+ System.currentTimeMillis())
		} catch {
			case e: Exception => {log.error(" releaseOrds():" ,e)
			throw e
			}	
		} finally {
		  if(stmt != null) stmt.close()
		  if (con != null) con.close()
		}//end of finally    
     
    result 
   } // end of releaseOrds
  
  

   
   
     
 /**
  * To update price and  quantity for the given articles. 
  */
  def UpdateChildRecords(lbSQArtEntities:  ListBuffer[StoreQtyArticleEntity],filter:StoreQtySelectedFilterEntity,con: Connection): Int = { 
    var result = 0
    var childResult = 0
    var updPstmt:PreparedStatement = null
    var childPstmt:PreparedStatement = null
      	   var IdPstmt:PreparedStatement = null
  	   var isChildExistPstmt:PreparedStatement = null
     var insertChildQuery: String = ""
		try {
		  
		   				/* Get the required insert query to insert records in zb_t_markt_best_temp_art_xd */
 				  insertChildQuery = getInsertChildQuery
 				  childPstmt   = con.prepareStatement(insertChildQuery)
		  
			/* update query  */
			updPstmt   = con.prepareStatement(updQuery)
			log.debug(" updQuery:"+updQuery)
   
			isChildExistPstmt= con.prepareStatement(existingChildQuery)
			IdPstmt  = con.prepareStatement(childIdQuery)
					 
			log.debug(" childIdQuery:"+childIdQuery)
			log.debug(" existingChildQuery:"+existingChildQuery)			
			
   
			lbSQArtEntities.foreach( updArt  =>{
			  
			  if(updArt.splitEnty1.pos1 ==1 ){
				 	   execUpdStmt(updPstmt,updArt.splitEnty1.qty1
				 	          ,updArt.splitEnty1.qty2
				 	          ,updArt.splitEnty1.qty3
				 	          ,updArt.splitEnty1.qty4
				 			   	  ,updArt.splitEnty1.pos1
				 			   	  ,updArt.comments  
				 			   	  ,updArt.projetArticleId
				 			   	  ,filter.storeHierLfd
				 			   	  ,1
				 			   	  ,filter.ordDay
				 			   	  ,filter)
				 	 }else if(updArt.splitEnty2.pos1 ==1 ){
				 	   execUpdStmt(updPstmt,updArt.splitEnty2.qty1
				 	          ,updArt.splitEnty2.qty2
				 	          ,updArt.splitEnty2.qty3
				 	          ,updArt.splitEnty2.qty4
				 			   	  ,updArt.splitEnty2.pos1
				 			   	  ,updArt.comments  
				 			   	  ,updArt.projetArticleId
				 			   	  ,filter.storeHierLfd
				 			   	  ,2
				 			   	  ,filter.ordDay
				 			   	  ,filter)
				 	 }
 /*
				 	 if(updArt.splitEnty1.pos1 ==1 ){
				 	   execUpdStmt(updPstmt,updArt.splitEnty1.qty1
				 			   	  ,updArt.splitEnty1.pos1
				 			   	  ,updArt.comments  
				 			   	  ,updArt.projetArticleId
				 			   	  ,filter.storeHierLfd
				 			   	  ,1
				 			   	  ,filter.ordDay
				 			   	  ,filter)
				 	 }
				 	 
				 	 if(updArt.splitEnty1.pos2 ==2 ){  // if split position found in DB
				 	   execUpdStmt(updPstmt,updArt.splitEnty1.qty2
				 			   	  ,updArt.splitEnty1.pos2
				 			   	  ,updArt.comments
				 			   	  ,updArt.projetArticleId
				 			   	  ,filter.storeHierLfd
				 			   	  ,1
				 			   	  ,filter.ordDay
				 			   	  ,filter) 
				 	 }else if(updArt.splitEnty1.qty2 > 0 ) { // if split position not found in DB and qty is given for the  split level then insert the split position record 
				 		  childResult =  insertChildRecords(updArt.parentId1,updArt,filter,2, updArt.splitEnty1.qty2,updArt.delDay1,con,childPstmt,IdPstmt,isChildExistPstmt)
				 	 }
				 	 
				 	 
				 	 if(updArt.splitEnty1.pos3 ==3 ){
				 	   execUpdStmt(updPstmt,updArt.splitEnty1.qty3
				 			   	  ,updArt.splitEnty1.pos3
				 			   	  ,updArt.comments
				 			   	  ,updArt.projetArticleId
				 			   	  ,filter.storeHierLfd
				 			   	  ,1
				 			   	  ,filter.ordDay
				 			   	  ,filter)				 	   
						 
				 	 }else if(updArt.splitEnty1.qty3 > 0 ) {
				 		  childResult =  insertChildRecords(updArt.parentId1,updArt,filter,3, updArt.splitEnty1.qty3,updArt.delDay1,con,childPstmt,IdPstmt,isChildExistPstmt)
				 	 } 
				 	 
				 	 if(updArt.splitEnty1.pos4 ==4 ){
				 	   execUpdStmt(updPstmt,updArt.splitEnty1.qty4
				 			   	  ,updArt.splitEnty1.pos4
				 			   	  ,updArt.comments
				 			   	  ,updArt.projetArticleId
				 			   	  ,filter.storeHierLfd
				 			   	  ,1
				 			   	  ,filter.ordDay
				 			   	  ,filter)
				 	 }else if(updArt.splitEnty1.qty4 > 0 ) {
				 		  childResult =  insertChildRecords(updArt.parentId1,updArt,filter,4, updArt.splitEnty1.qty4,updArt.delDay1,con,childPstmt,IdPstmt,isChildExistPstmt)
				 	 }
				 	 

				 	 if(updArt.splitEnty2.pos1 ==1 ){
				 	   execUpdStmt(updPstmt,updArt.splitEnty2.qty1
				 			   	  ,updArt.splitEnty2.pos1
				 			   	  ,updArt.comments
				 			   	  ,updArt.projetArticleId
				 			   	  ,filter.storeHierLfd
				 			   	  ,2
				 			   	  ,filter.ordDay
				 			   	  ,filter)
				 	   
				 	 } 
				 	 
				 	 if(updArt.splitEnty2.pos2 ==2 ){
				 	   execUpdStmt(updPstmt,updArt.splitEnty2.qty2
				 			   	  ,updArt.splitEnty2.pos2
				 			   	  ,updArt.comments
				 			   	  ,updArt.projetArticleId
				 			   	  ,filter.storeHierLfd
				 			   	  ,2
				 			   	  ,filter.ordDay
				 			   	  ,filter)
				 	   
				 	 }else if(updArt.splitEnty2.qty2 > 0 ) {
				 		  childResult =  insertChildRecords(updArt.parentId2,updArt,filter,2, updArt.splitEnty2.qty2,updArt.delDay2,con,childPstmt,IdPstmt,isChildExistPstmt)
				 	 } 
				 	 
				 	 if(updArt.splitEnty2.pos3 ==3 ){
				 	   execUpdStmt(updPstmt,updArt.splitEnty2.qty3
				 			   	  ,updArt.splitEnty2.pos3
				 			   	  ,updArt.comments
				 			   	  ,updArt.projetArticleId
				 			   	  ,filter.storeHierLfd
				 			   	  ,2
				 			   	  ,filter.ordDay
				 			   	  ,filter)				 	   
				 	   
				 	 }else if(updArt.splitEnty2.qty3 > 0 ) {
				 		  childResult =  insertChildRecords(updArt.parentId2,updArt,filter,3, updArt.splitEnty2.qty3,updArt.delDay2,con,childPstmt,IdPstmt,isChildExistPstmt)
				 	 } 
				 	 
				 	 if(updArt.splitEnty2.pos4 ==4 ){
				 	   execUpdStmt(updPstmt,updArt.splitEnty2.qty4
				 			   	  ,updArt.splitEnty2.pos4
				 			   	  ,updArt.comments
				 			   	  ,updArt.projetArticleId
				 			   	  ,filter.storeHierLfd
				 			   	  ,2
				 			   	  ,filter.ordDay
				 			   	  ,filter)				 	   
				 	 }else if(updArt.splitEnty2.qty4 > 0 ) {
				 		  childResult =  insertChildRecords(updArt.parentId2,updArt,filter,4, updArt.splitEnty2.qty4,updArt.delDay2,con,childPstmt,IdPstmt,isChildExistPstmt)
				 	 } 
			*/ 
			} ) // end of foreach 
			
   
   		  } catch {
			case sqlE:SQLException => { 
				log.error(" UpdateChildRecords() Update operation is failed: for article: Query:"  ,sqlE)
				result = -1 
				throw sqlE
			}
			case e: Throwable => {
				log.error("UpdateChildRecords() Update operation is failed: for article: Query:"  ,e)
				result = -1 
				throw e
			}						
		} finally {
				/* do finally operations */
		  if(updPstmt != null)updPstmt.close()
		  if(childPstmt != null)childPstmt.close()
		}//end of try
	result  			
  }//end of UpdateChildRecords 
   
 
  /*
   * updating the child record based on the split position
   */
  def execUpdStmt (updPstmt:PreparedStatement,qty:Float,qty2:Float,qty3:Float,qty4:Float,pos:Int,comments:Option[Any],projetArticleId:Long,storeHierLfd:String,bestZeit:Int,ordDay:Date,filter:StoreQtySelectedFilterEntity ) : Int = {
    var result = 0
    try {
      log.debug ("  update comments: "+comments)
		 updPstmt.setFloat(1,qty)
		 updPstmt.setFloat(2,qty2)
		 updPstmt.setFloat(3,qty3)
		 updPstmt.setFloat(4,qty4)
		 updPstmt.setFloat(5,qty)
		 
		 log.debug(" updArt.splitEnty1.qty1:"+qty)
		 
		 if(  comments !=None && !comments.equals("") ) { 
			 updPstmt.setString(6,comments.asInstanceOf[Option[String]].get )
		 }else updPstmt.setString(6,null)
		 
 		 updPstmt.setString(7, filter.loggedInUserID)
         updPstmt.setTimestamp  (8, DateUtil.utilDateToSqlTimestamp(new Date()))

		 
		 updPstmt.setLong(9,projetArticleId)
		 //updPstmt.setInt(7,0)
		 
		 
		 updPstmt.setInt(10,storeHierLfd.toInt)
		 updPstmt.setInt(11,bestZeit)
		 updPstmt.setDate(12,DateUtil.toSqlDate(ordDay))
		 updPstmt.setString(13, RootAppConstants.STATUS_NEW)
		 
			  /* To execute the query to update a record*/
		 val result= updPstmt.executeUpdate()		
    } catch {
			case sqlE:SQLException => { 
				log.error(" execUpdStmt() Update operation is failed: for article: Query:"  ,sqlE)
				result = -1 
				throw sqlE
			}
			case e: Throwable => {
				log.error("execUpdStmt() Update operation is failed: for article: Query:"  ,e)
				result = -1 
				throw e
			}						
		} finally {
				/* do finally operations */
		}//end of try
	result  	 
  }// end of execUpdStmt
  
  /*
   * updating the child record based on the split position
   */
  def execUpdStmtNew (updPstmt:PreparedStatement,qty:Float,qty2:Float,qty3:Float,qty4:Float,pos:Int,comments:Option[Any],projetArticleId:Long,parentID:Long, filter:StoreQtySelectedFilterEntity ) : Int = {
    var result = 0
    try {
      log.debug ("  update comments: "+comments)
		 updPstmt.setFloat(1,qty)
		 updPstmt.setFloat(2,qty2)
		 updPstmt.setFloat(3,qty3)
		 updPstmt.setFloat(4,qty4)
		 updPstmt.setFloat(5,qty)
		 
		 
		 log.debug(" updArt.splitEnty1.qty1:"+qty)
		 
		 if(  comments !=None && !comments.equals("") ) { 
			 updPstmt.setString(6,comments.asInstanceOf[Option[String]].get )
		 }else updPstmt.setString(6,null)
		 
 		 updPstmt.setString(7, filter.loggedInUserID)
         updPstmt.setTimestamp  (8, DateUtil.utilDateToSqlTimestamp(new Date()))

		 
		 updPstmt.setLong(9,projetArticleId)
		 //updPstmt.setInt(7,0)
		 updPstmt.setLong(10,parentID)
		 
			  /* To execute the query to update a record*/
		 val result= updPstmt.executeUpdate()		
    } catch {
			case sqlE:SQLException => { 
				log.error(" execUpdStmt() Update operation is failed: for article: Query:"  ,sqlE)
				result = -1 
				throw sqlE
			}
			case e: Throwable => {
				log.error("execUpdStmt() Update operation is failed: for article: Query:"  ,e)
				result = -1 
				throw e
			}						
		} finally {
				/* do finally operations */
		}//end of try
	result  	 
  }// end of execUpdStmtNew
  
  
  
  ////   SQL QUERIES   /////
    /* Query to get the markt_best_temp_xd_id of zb_t_markt_best_temp_xd table*/	
  var parentIdQuery = "SELECT HBW_SEQ01.NEXTVAL as id FROM dual"   

    /* Query to get the markt_best_temp_art_xd_id of zb_t_markt_best_temp_art_xd table*/	
  var childIdQuery = "SELECT HBX_SEQ01.NEXTVAL as id FROM dual"   

    
 /** 
  * Query to insert a new store quantity articles   
  */	
  def getInsertParentQuery : String = {  	
    var parentQuery  = """
    			insert into  zb_t_markt_best_temp_xd 
					(
					markt_best_temp_xd_id
				--	,markt_bestell_nr
					,bestell_dat          
					,hier_lfd             
					,status               
					,erst_pers_nr         
					,erst_dat             
					,aend_pers_nr         
					,letz_aend_dat        
					,best_ende_zeit       
					,eksg 
          ,projekt_xd_id                
					                 
					
					)
					
					values (
					 ?                    ---markt_best_temp_xd_id
					--,nuLl                 --markt_bestell_nr
					,trunc(?)            --bestell_dat
					,?                    --hier_lfd
					,?                    --status  
					,?                    --erst_pers_nr
					,?                    --erst_dat
					,?                     --aend_pers_nr 
					,?                     -- letz_aend_dat
					,?                      --best_ende_zeit
					,?                      --eksg
          ,?                      --projekt_xd_id
					)
      """
    		parentQuery
  }
  
  
  
   def getInsertChildQuery : String = {  	
    var childQuery  = """
    			insert into zb_t_markt_best_temp_art_xd
					(
					        markt_best_temp_art_xd_id
					        ,markt_bestell_pos        
					        ,subsys_art_nr            
					        ,soll_menge
					        ,soll_menge_2
					        ,soll_menge_3
					        ,soll_menge_4	               
					        ,liefer_dat               
					        ,liefertag                
					        ,erst_pers_nr             
					        ,erst_dat                 
					        ,aend_pers_nr             
					        ,letz_aend_dat            
					        ,projektartikel_xd_id     
					        ,markt_best_temp_xd_id    
					        ,kommentar                
					        ,vk_menge                 
					        ,vk_gebi_nr               
					        ,log_lief_nr               
					
					)
					values (
					         ?       ----MARKT_BEST_TEMP_ART_XD_ID
					        ,?        ----MARKT_BESTELL_POS        
					        ,?       ----SUBSYS_ART_NR            
					        ,?        ----SOLL_MENG
					        ,?        ----SOLL_MENGE2
					        ,?        ----SOLL_MENGE3
					        ,?        ----SOLL_MENGE4	               
					        ,?       ----LIEFER_DAT               
					        ,null        ----LIEFERTAG                
					        ,?        ----ERST_PERS_NR             
					        ,?        ----ERST_DAT                 
					        ,?        ----AEND_PERS_NR             
					        ,?        ----LETZ_AEND_DAT            
					        ,?        ----PROJEKTARTIKEL_XD_ID     
					        ,?        ----MARKT_BEST_TEMP_XD_ID    
					        ,?        ----KOMMENTAR                
					        ,?        ----VK_MENGE                 
					        ,?        ----VK_GEBI_NR               
					        ,?        ----LOG_LIEF_NR                
					    )
    			"""
    	childQuery
   }

  
   
 /*
  * update query for the quantity ,comments  on zb_t_markt_best_temp_art_xd table based on the given  articles id  
  */ 
val updQuery = """
					update  zb_t_markt_best_temp_art_xd 
					set soll_menge = ?,soll_menge_2 = ?,soll_menge_3 = ?,soll_menge_4 = ? , vk_menge = ? ,kommentar = ? ,aend_pers_nr=?,letz_aend_dat=?
					where 1=1 
					and projektartikel_xd_id = ?  
  				--	and markt_bestell_pos    = ?  
					and markt_best_temp_xd_id  in (
					
								                    select markt_best_temp_xd_id from zb_t_markt_best_temp_xd
								                    where 1 =1 
								                    and hier_lfd = ?
  													and best_ende_zeit       = ? 
								                    and trunc(bestell_dat) = ?
   													and status   = ?
										)
  
  
			"""

val updQueryNew = """
					update  zb_t_markt_best_temp_art_xd 
					set soll_menge = ?,soll_menge_2 = ?,soll_menge_3 = ?,soll_menge_4 = ? ,  vk_menge = ? ,kommentar = ? ,aend_pers_nr=?,letz_aend_dat=?
					where 1=1 
					and projektartikel_xd_id = ?  
  				--	and markt_bestell_pos    = ?  
					and markt_best_temp_xd_id =?
   
			"""

  
    
  /*get the parent Id for the store hier lfd and order day*/
    
    
  val existingParentIdQuery = """  
							select markt_best_temp_xd_id as id
							from zb_t_markt_best_temp_xd
							where 1 =1 
							and hier_lfd       = ?
							and bestell_dat    = ?
							and best_ende_zeit = ?
     						and eksg           = ?
                and projekt_xd_id=?

  						"""  
  
 val existingChildQuery = """  
					    select count(*) as cnt from zb_t_markt_best_temp_art_xd
					where 1=1 
					--and markt_bestell_pos    = ?
					and projektartikel_xd_id = ? 
					and markt_best_temp_xd_id = ?

  						"""    
 val statusofDSDOrdQry = 
     """select b.bestell_nr,b.bestell_status status from zb_bestellung b,zb_lief_bestellung l 
                where 1=1
                and b.projekt_xd_id = ?
                and b.bestell_typ like 'DSD'
                and b.bestell_dat = trunc(sysdate)
                and b.liefer_dat = trunc(?)
                and b.tid = l.tid
                and l.soll_menge > 0
                """ 

 val dsdOrdStatusQry = """
                        select bestell_nr,bestell_status status 
                              from zb_bestellung
                              where bestell_nr = ?
                """ 
}