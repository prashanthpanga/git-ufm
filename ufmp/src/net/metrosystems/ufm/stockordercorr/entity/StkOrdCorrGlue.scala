package net.metrosystems.ufm.stockordercorr.entity

import java.sql.{CallableStatement, Connection, PreparedStatement, ResultSet, SQLException}
import java.util.Date
import scala.annotation.serializable
import scala.collection.mutable.ListBuffer
import scala.math.BigDecimal.{double2bigDecimal, javaBigDecimal2bigDecimal}
import net.metrosystems.base.persistence.DBGlue
import net.metrosystems.base.util.{DateUtil, StateChangeType}
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.RootApp
import net.metrosystems.ufm.common.calc.ArtVarGeb
import net.metrosystems.ufm.common.masterdata.ArticleInfoEntity
import net.metrosystems.ufm.common.util.UFMUtils
import net.metrosystems.ufm.common.util.ArticleAdditionalInfoUtil


@serializable 
class StkOrdCorrGlue extends DBGlue[StkOrdCorrArticleEntity]{
  
 def defaultMapping = (rs: ResultSet) => new StkOrdCorrArticleEntity(
		 														  rs.getInt("artNr")
	  															, rs.getInt("varNr")
	  															, rs.getInt("gebiNr")
	  															, rs.getInt("sortGrp")
	  															, rs.getInt("subSysNr")
	  															, rs.getInt("cbb")
	  															, rs.getString("artDesc")
	  															, rs.getLong("projektId")
	  															, rs.getInt("suppNr")
	  															, rs.getInt("dcNr")
	  															, rs.getDate("ordDay")
	  															, rs.getDate("delDay")
	  															, rs.getFloat("ordQty")
	  															, rs.getLong("ordNr")
	  															, rs.getBigDecimal("price")
	  															, Option(rs.getString("grQty").toFloat)
	  															, rs.getInt("boxInfo")
	  															, rs.getFloat("distQty")
	  															, rs.getFloat("remQty")
	  															, rs.getFloat("remStk")
	  															, rs.getString("ordStaus")
	  															, rs.getString("artStaus")
	  															
															 )
  def loadAll() = _load("",Nil)
  def load(id: Int) = _load("", List(id)).head  
  def save() = {}
  def save(entitiy: StkOrdCorrArticleEntity) = {}
  def update(entity: StkOrdCorrArticleEntity) = {}  
  val dateFormat = DateUtil.dateFormat
  

  /*
   * Get all the orders and corresponding articles
   */
  def getOrdEntities(params: StkOrdCorrSelectedFilterEntity = null): ListBuffer[StkOrdCorrArticleEntity] = {
        var lbOrdEntities = new ListBuffer[StkOrdCorrArticleEntity]		
    	val con = RootApp.datasource.getConnection()
    	var articleMD     = new scala.collection.immutable.HashMap[ArtVarGeb,ArticleInfoEntity]
    try {
      
	 	   /*
		   * Get the In Memory Article Information
		   */

    		try {
    			 articleMD = RootApp.proxyMD.getArticleInfoMap()
    			}catch {
		 		case e:Exception => {
				throw new Exception ("  In memory data not loaded.Please contact Administrator...")
		 		}
    		}		 	
		 	
		 	
		 	/*
		 	 * Get the orders 
		 	 */
    		lbOrdEntities =getOrders(params,con)
    		
    	   /*
    		* set the article information like article desc ,cbb, sgNr etc from "In Memory Data"
   		    */
    		setArticleInfo(lbOrdEntities,articleMD,con)
    		
    	   /*
    		*  filter the order article list based on the  selected filter criteria like article desc and sgNr etc ... 
    		*/
    		if (lbOrdEntities.size > 0 ) lbOrdEntities = getFilOrdArticles(params,lbOrdEntities)


		  /*
		   * prepare the ListBuffer Article List with 
		   *  a) Not "CLO" status 
		   *  b) From the "CLO" status group only consider the latest delivery day article
		   */    		
    		if (lbOrdEntities.size > 0 ) lbOrdEntities =  businessLogicImp (lbOrdEntities)
    		
    		
    	   /*
    		* set the total rem.Qty  at article and DC level for article status "GRE"
    		*/
    		if (lbOrdEntities.size > 0 ) lbOrdEntities= getToalRemQty (params,lbOrdEntities,con)
    		
    		
    		
    		/*
    		 * set the moq and facotr for the dc and article combination
    		 */
    		if (lbOrdEntities.size > 0 ) lbOrdEntities =  updDCMOQAndFactor(lbOrdEntities,con)

    		/*1EGT151323 - ES MCC UFM Online article description*/
    		ArticleAdditionalInfoUtil.setSOCArtAddlInfo(lbOrdEntities,con)
    		
        /*check if the AVG is moved into different assortment */
        if (lbOrdEntities.size > 0 )    setIsArtAssMoved(lbOrdEntities,con)
        
		 	log.debug("==============================================================================")		 	
		 	log.debug(" Size of the order article List :"+lbOrdEntities.size)
		 	log.debug("==============================================================================")
    		
		} catch {			
			case e:Exception => {
				log.error("getStkOrdEntities operation of Articles is failed:" ,e)
				throw e
			}
		} finally {			
			/* do finally operations */
			if (con != null) con.close()
		}//end of try
	 
	lbOrdEntities
 }//end of getStkOrdEntities      
  
  
  /*
   * prepare the ListBuffer Article List with 
   *  a) Not "CLO" status 
   *  b) From the "CLO" status group only consider the latest delivery day article
   */
  def businessLogicImp(lbartEnt :ListBuffer[StkOrdCorrArticleEntity]):ListBuffer[StkOrdCorrArticleEntity] = {
    
    var lbResult      = new ListBuffer[StkOrdCorrArticleEntity]
    var tempOrdLi     = new ListBuffer[String]
    var lbTempClo      = new ListBuffer[StkOrdCorrArticleEntity]

    /*
     * prepare the ListBuffer with the articled status except "CLO"                                       
     */
    val lbNotCloOrd = lbartEnt.filterNot(_.artStatus.equals("CLO")) 
   
    /*
    * fetch are the "CLO" status article and group by artNr,varNr,gebiNr
    * Then we get the ListBuffer of ListBuffer article List
    */
    val lbCloOrd    = (lbartEnt.filter(_.artStatus.equals("CLO")).groupBy(a=>a.artNr+a.varNr+a.gebiNr+a.dcNr)).values  // all the status except "CLO"
   
   
   /*
    * pick the latest Delivery Day article from teh "CLO" status articles List
    */
    lbCloOrd.foreach(f=> {
     lbTempClo.append( f.maxBy(_.delDay) )
    })
   
   	/*
	* assign all the element from not closed order  List to  the ListBuffer  "lbResult" 
	*/
    lbResult ++= lbNotCloOrd
   
    
    lbResult.foreach(art => {
      tempOrdLi.append(art.artNr+""+art.varNr+""+art.gebiNr+""+art.artStatus)
    })

    
    /*
     * Add "CLO" status article which are not part of the group article prepared by "GRE","EXP" status 
     */
    lbTempClo.foreach(art=> {
       if( !tempOrdLi.contains(art.artNr+""+art.varNr+""+art.gebiNr+""+art.artStatus) ) {
          lbResult.append(art)
        }
    })// end of cloArt
    
    
    tempOrdLi.clear()
    lbResult
  } // end of businessLogicImp

   
  /*
	* Update MOQ and FACTOR for the DC and article
    */
    def updDCMOQAndFactor(lbartEnt :ListBuffer[StkOrdCorrArticleEntity],con: Connection):ListBuffer[StkOrdCorrArticleEntity]= {

         var lbResult = new ListBuffer[StkOrdCorrArticleEntity]
		 val pStmt = con.prepareStatement(hierLfdAndSaleLineNrQry.toString())
		 try{
		   
			/*
			 * Get the hier lfd and salesLineNr  from rt_vl2 and  zb_vl which is active
			 */
			 val lisalesHierLfd = getHierLfdAndSaleLineNr(con,pStmt)
 				var lfd = 0; var salesLineNr = 0;
				if(lisalesHierLfd.size >= 2) { lfd = lisalesHierLfd(0); salesLineNr  = lisalesHierLfd(1) }
			    lbartEnt.foreach(eleArt => {
			       /*
			       * Getting  moq and factor for  the DC and article 
	 	    	   */
			        val liMoqOrdFact = getDCMOQAndFactor(eleArt.artNr,eleArt.varNr,eleArt.gebiNr,eleArt.dcNr,lfd,con)       
					var moq = 1f; var factor = false;
					if(liMoqOrdFact.size >= 2) { moq = liMoqOrdFact(0); factor  = (if(liMoqOrdFact(1) == 0f) false else true) }
					
			        eleArt.dcMoq_=(moq)
			        eleArt.dcMoqFactor_=(factor) 
			        lbResult.append(eleArt)

 			 })// end of article
		    }catch {
		    	case sqlE:SQLException => { 
				 log.error("updDCMOQAndFactor()  failed:" ,sqlE)
				 throw sqlE
		    	}
		    	case e:Exception => {
		 		 log.error("updDCMOQAndFactor()  failed:" ,e)
				 throw e
		    	}
	     	} finally {
	     		if (pStmt != null) pStmt.close()
	     	}//end of finally
	     	
	  lbResult   	
  } // end of updDCMOQAndFactor
  
  
  
   /*check if the AVG is moved into different assortment.If AVG moved to different assortment then this AVG is closed in original order.So this type of AVG should not be opened */ 
  def setIsArtAssMoved(lbartEnt: ListBuffer[StkOrdCorrArticleEntity], con: Connection) = {
    var rs: java.sql.ResultSet = null
    val pStmt = con.prepareStatement(qry2CheckIsArtAssMoved.toString())
    log.debug("qry2CheckIsArtAssMoved:" + qry2CheckIsArtAssMoved)
    try {
      
     lbartEnt.foreach ( ele=>{
      pStmt.setLong(1,ele.artNr )
      pStmt.setLong(2,ele.varNr )
      pStmt.setLong(3,ele.gebiNr )
      pStmt.setLong(4,ele.ordNr )
      rs = pStmt.executeQuery()
      while (rs.next()) {
         if ( rs.getInt("cnt") > 0 )  lbartEnt.-=(ele)  //ele.isArtAssMoved_=(true)   
      }
      
      
     }) // end of loop 
     
    } catch {
      case sqlE: SQLException => {
        log.error("setIsArtAssMoved()  failed:" ,sqlE)
        throw sqlE
      }
      case e: Exception => {
        log.error("setIsArtAssMoved()  failed:" ,e)
        throw e
      }
    } finally {
      if (rs != null) rs.close()
      if (pStmt != null) pStmt.close()
      
    } //end of finally

  } // end of setIsArtAssMoved 
    
    
    
    
  
   /**
   * To get the moq and  factor   for that DC and article
   */ 	
	def getDCMOQAndFactor( artNo: Int, varNo: Int, bundleNo: Int,dcNo:Int,storeHielLfd: Int,con: Connection):  ListBuffer[Float] = {		
	  var liResult = new ListBuffer[Float]()
		try {
			var stmt: CallableStatement = con.prepareCall("{call zb020k01.GET_MIAB_MENGE_VIELFACH(?,?,?,?,?,?,?,?)}")

			/* set the input values */
			stmt.setInt(1, artNo)
			stmt.setInt(2, varNo)
			stmt.setInt(3, bundleNo)
			stmt.setInt(4, storeHielLfd)
			stmt.setInt(5, dcNo)
			stmt.setDate(6, new java.sql.Date(new java.util.Date().getTime()));

			/* Register the output values */
			stmt.registerOutParameter(7, java.sql.Types.INTEGER)
			stmt.registerOutParameter(8, java.sql.Types.INTEGER)

			/* Execute the procedure call */
			stmt.execute();

			/* Fetch the result from the out parameters */
			var moq    = stmt.getFloat(7)
			var factor = stmt.getFloat(8)

			liResult.append(moq)
			liResult.append(factor)

		} catch {
			case e: Exception => log.error("" ,e)
		}

		liResult
	}//end of getDCMOQAndFactor 
  

	  /**
   * To get the HIERLFD and salesLineNr
   */ 
 	def getHierLfdAndSaleLineNr(con: Connection ,pStmt: PreparedStatement) :  ListBuffer[Int] = {
	 	var rs: java.sql.ResultSet = null
	 	var liResult = new ListBuffer[Int]()
	 	try {
 		 	 rs = pStmt.executeQuery()	
 		 	 while (rs.next()) {							
 		 		 liResult.append(rs.getInt("hierLfd"))
 		 		 liResult.append(rs.getInt("salesLineNr"))
 		 	 	}//end of while
		 	} catch {
		 			case e: Exception => log.error("" ,e)
		 	}finally {
		 		if (rs != null) rs.close()
		 	}
 	liResult		
   }// end of getHierLfdAndSaleLineNr
	
	
	
  /*
  * set the article information like article desc , sg nr, cbbnr etc..from "In Memory Data"
  */
  def setArticleInfo (lbartEnt :ListBuffer[StkOrdCorrArticleEntity],artMD: scala.collection.immutable.HashMap[ArtVarGeb, ArticleInfoEntity],con:Connection):Unit = {
        var prst:PreparedStatement = null
	    lbartEnt.foreach(ele=> {
	    	var artID = new ArtVarGeb(ele.artNr, ele.varNr, ele.gebiNr)
	    	if(artMD.contains(artID)) {
	    	  ele.artDesc_= (artMD.get(artID).get.articleDescription)
	    	  ele.cbb_=((artMD.get(artID).get.cntBundle))
	    	  ele.sortGrp_=((artMD.get(artID).get.sgNr))
	    	  ele.subSysNr_=((artMD.get(artID).get.subSysNr))
	    	  ele.sortText_=((artMD.get(artID).get.sortText))
	    	  ele.sizeText_=((artMD.get(artID).get.sizeText))
	    	} /* QC17004 :In case  the article is not found in  memory data then it will fetch from the  DB table(s) and set accordingly */
	    	  else {
			    	try {
			    	    prst = con.prepareStatement(artInfoQry.toString())
			    	    
			    	    prst.setInt(1,RootApp.vl_HierLfd)
			    	    prst.setInt(2,ele.artNr)
			    	    prst.setInt(3,ele.varNr)
			    	    prst.setInt(4,ele.gebiNr)
			            prst.setDate(5, DateUtil.toSqlDate(ele.ordDay))
			            prst.setDate(6, DateUtil.toSqlDate(ele.ordDay))
			            prst.setDate(7, DateUtil.toSqlDate(ele.ordDay))
			    	    
			    	    val rs = prst.executeQuery()
					    while (rs.next()) {	
								val artDesc       		 = rs.getString("artDesc")
								val content_bundle       = rs.getInt("content_bundle")
								val sg_nr    			 = rs.getInt("sg_nr")
								val subsys    			 = rs.getInt("subsys")
								val promotion = rs.getString("promotion")

								ele.artDesc_=(artDesc)
					    	    ele.cbb_=(content_bundle)
					    	    ele.sortGrp_=(sg_nr)
					    	    ele.subSysNr_=(subsys)	
					    	    ele.promotion_=(promotion)
					  		}// end of while loop
			    	    if(rs!=null )rs.close()
			    	  }catch {
			    	  	case sqlE:SQLException => { 
						log.error("setArticleInfo  failed:" ,sqlE)
						throw sqlE
			    	  	}
			    	  	case e: Throwable => {
						log.error("setArticleInfo  failed:" ,e)
						throw e
			    	  }
				} finally {
				   if (prst  != null) prst.close()
				}//end of try
	    	  
	    	} // end of else 
	    }) // end of lbartEnt
  } // end  setArticleInfo
  
	
   /*
    * set the total rem.Qty at article and DC level for only for "GRE" status article
    */
   def getToalRemQty(params: StkOrdCorrSelectedFilterEntity,lbOrdArt:ListBuffer[StkOrdCorrArticleEntity],con: Connection): ListBuffer[StkOrdCorrArticleEntity]={
     	var prst:PreparedStatement = null
	    var lbResult = new ListBuffer[StkOrdCorrArticleEntity]
		try {
			 /*
			 * prepare the ListBuffer with the articled status except "GRE"                                       
			 */
			  val lbNotGREStatusOrds = lbOrdArt.filterNot(_.artStatus.equals("GRE")) 

			/*
			 * prepare the ListBuffer with the articled status except "EXP"                                       
			 */
			  val lbNotGREEXPStatusOrds = lbNotGREStatusOrds.filterNot(_.artStatus.equals("EXP")) 			  
			  
			 /*
			 * prepare the ListBuffer with the articled status  "GRE"                                       
			 */
			  val lbGREStatusOrds = lbOrdArt.filter(_.artStatus.equals("GRE")) 
	

			 /*
			 * prepare the ListBuffer with the articled status  "EXP"                                       
			 */
			  val lbEXPStatusOrds = lbOrdArt.filter(_.artStatus.equals("EXP")) 
			  
			  
			  /*
			  * assign all the element from not "GRE" order  List to  the ListBuffer  "lbResult" 
			  */
		      lbResult ++= lbNotGREEXPStatusOrds

		      lbGREStatusOrds ++=lbEXPStatusOrds
		      	
		      lbGREStatusOrds.foreach(e=> log.debug(" lbGREStatusOrds::Status :"+e.artStatus))
		      
		    
		      val remStkQry = getRemStockQry.toString()   + remStkGroupBy
		      log.debug("getRemStock() : remStkQry: "+remStkQry)
		  	  prst = con.prepareStatement(remStkQry.toString())
			  val rs = prst.executeQuery()
			  while (rs.next()) {	
				val artNr       = rs.getInt("artNr")
				val varNr       = rs.getInt("varNr")
				val gebiNr    	= rs.getInt("gebiNr")
				val dcNr    	= rs.getInt("dcNr")
				val totalRemQty = rs.getFloat("remStk")
				
				  /*
				  * get the rem.stock for only article status of "GRE"
				  */
  				  var lbRemStk = lbGREStatusOrds.filter(ele=> ele.artNr==artNr && ele.varNr==varNr && ele.gebiNr == gebiNr && ele.dcNr== dcNr  )
  				    lbRemStk.foreach(artEle => {
  				    	log.debug("  artNr:"+artNr+"  varNr:"+varNr+"  gebiNr:"+gebiNr+"  dcNr:"+dcNr+"  totalRemQty:"+totalRemQty)
    				     artEle.totalRemQty=(totalRemQty)
	  				    lbResult.append(artEle)
  				    })
  				    lbRemStk.clear()

  				    
  				 				    
  				    
  				    
				}// end of while loop

/*				
				
				remStkCriteria = if(params.remStkCriteria != null && !(params.remStkCriteria.trim().equals("")))  params.remStkCriteria.trim() else ""
        		remStkCriteria match {
	        		  case "=0" => if (remStk == 0) {
	        			  				  
	        			  				  var lbRemStk = lbOrdArt.filter(ele=> ele.artNr==artNr && ele.varNr==varNr && ele.gebiNr == gebiNr && ele.dcNr== dcNr )
	        			  				  lbRemStk.foreach(artEle => {
	        			  				    artEle.remStk=(remStk)
	        			  				    lbResult.append(artEle)
	        		              		    log.debug("match found for =0 ")
	        			  				  })
	        			  				  lbRemStk.clear()
	        		    				}
	        		  case ">0" => if (remStk > 0) {
	        			  				  
	        			  				  var lbRemStk = lbOrdArt.filter(ele=> ele.artNr==artNr && ele.varNr==varNr && ele.gebiNr == gebiNr && ele.dcNr== dcNr )
	        			  				  lbRemStk.foreach(artEle => {
		        			  				    artEle.remStk=(remStk)
		        			  				    lbResult.append(artEle)
		        			  				    log.debug("match found for >0 ")
	        			  				  })
	        			  				  lbRemStk.clear()
	        		    				}
        		  
	        		  case "<0" => if (remStk < 0) {
	        			  				  
	        			  				  var lbRemStk = lbOrdArt.filter(ele=> ele.artNr==artNr && ele.varNr==varNr && ele.gebiNr == gebiNr && ele.dcNr== dcNr )
	        			  				  lbRemStk.foreach(artEle => {
		        			  				    artEle.remStk=(remStk)
		        			  				    lbResult.append(artEle)
	        			  				    	log.debug("match found for <0 ")	        			  				    
	        			  				    })
	        			  				  lbRemStk.clear()
	        		    				}
					  case _ =>	    {

	        			  				  var lbRemStk = lbOrdArt.filter(ele=> ele.artNr==artNr && ele.varNr==varNr && ele.gebiNr == gebiNr && ele.dcNr== dcNr )
	        			  				    lbRemStk.foreach(artEle => {
		        			  				    artEle.remStk=(remStk)
		        			  				    lbResult.append(artEle)
		        			  				    log.debug(" no match found  "+remStk)	
	        			  				    })
	        			  				    lbRemStk.clear()
					  				 }
	        		  
				    }// end of match
				
				
*/				
			  if (rs != null) rs.close()

		}catch {
			case sqlE:SQLException => { 
				log.error("getRemStock()  failed:" ,sqlE)
				throw sqlE
			}
			case e: Throwable => {
				log.error("getRemStock()  failed:" ,e)
				throw e
			}
		} finally {
		   if (prst  != null) prst.close()
		}//end of try
		
		lbResult
   } // end of 	getToalRemQty
	
 	/**
	 * To get the list of delivery Day and order list for the article ,supplier and dc combination.
	 */
	 def getOrders(params: StkOrdCorrSelectedFilterEntity,con: Connection) :ListBuffer[StkOrdCorrArticleEntity]  = {
	    var prst:PreparedStatement = null
	    var lbResult = new ListBuffer[StkOrdCorrArticleEntity]	
		try {
		  
		  /* Prepare the query by taking the selected input  */			
		   	val ordQuery = getQry(params)
			log.debug("ordQuery Query  Info:" + ordQuery)
			if(ordQuery == null || ordQuery.trim().equals(""))  log.debug("empty query :  "+ordQuery)
			
			prst = con.prepareStatement(ordQuery.toString())
			val rs = prst.executeQuery()

			while (rs.next()) {	

			    val tid         = rs.getInt("tid")
				val artNr       = rs.getInt("artNr")
				val varNr       = rs.getInt("varNr")
				val gebiNr    	= rs.getInt("gebiNr")
				val subSysNr    = rs.getInt("subSysNr")
				val projektId 	= rs.getInt("projektId")

				val ordNr       = rs.getLong("OrdNr")
				val ordDay      = DateUtil.getDate(dateFormat.format(rs.getDate("ordDay"))) 
				val delDay      = DateUtil.getDate(dateFormat.format(rs.getDate("delDay")))
				val ufmPrice    = rs.getFloat("ufmPrice")
				val ordStatus   = rs.getString("ordStatus")
				val artStatus   = rs.getString("artStatus")
				
				//DC Info
				val dcSuppNr    = rs.getInt("dcSuppNr")				

				// Supplier Info
				val suppNr      = rs.getInt("suppNr")			

				val ordQty      = rs.getFloat("ordQty") 
				var grQty       =Option( rs.getFloat("grQty")) 
				if(rs.wasNull()) grQty = None
				var boxInfo     = rs.getInt("boxInfo")
//				var boxInfo       =Option( rs.getFloat("boxInfo")) 
				if(rs.wasNull()) boxInfo = -1
				val distQty     = rs.getFloat("distQty")				
				val remQty      = rs.getFloat("remQty")				
				/* 
				 * Prepare the article id, which will be used as unique key 
				 */
//				var artID = new ArtVarGeb(artNr, varNr, gebiNr)
			    val artEnt = StkOrdCorrArticleEntity(artNr,varNr,gebiNr,0,subSysNr,0,"",projektId,suppNr,dcSuppNr,ordDay,delDay,ordQty,ordNr
			        								 ,ufmPrice,grQty,boxInfo,distQty,remQty,0f,ordStatus,artStatus)
                artEnt.tid_=(tid)
                artEnt.originalGrQty_=(grQty)   
                
		    lbResult.append(artEnt)
			}//end of while
 		  if (rs != null) rs.close()
		} catch {
			case sqlE:SQLException => { 
				log.error("getOrders  failed:" ,sqlE)
				throw sqlE
			}
			case e: Throwable => {
				log.error("getOrders  failed:" ,e)
				throw e
			}
		} finally {
		   if (prst  != null) prst.close()
		}//end of try
		
		lbResult
	}//end of getOrders	
	
  
	 
   /* 
    * Preparation of filtered artikels 
    */
    def getFilOrdArticles(params: StkOrdCorrSelectedFilterEntity, lbOrdArt: ListBuffer[StkOrdCorrArticleEntity]): ListBuffer[StkOrdCorrArticleEntity] = {
		 var lbResult = new ListBuffer[StkOrdCorrArticleEntity]
		 /*
		  * assign all the element from Master List to  the ListBuffer  "lbResult" 
		  */
		 lbResult ++= lbOrdArt
		/*
	     *Filtered article based on the  artDesc 
	     */
	    if(params.artDesc != null && !params.artDesc.equals("")){
	      lbResult = getArtBsdOnArtDescSearch(params.artDesc,lbResult) // pass hmResult as parameter
	    }
    
	    /*
	     * Filtered artikels based on the  sgNo 
	     */
	    if(params.sgNr != null && !params.sgNr.equals("")){
	      lbResult = getArtBsdOnsgNoSearch(UFMUtils.doSplit(params.sgNr),lbResult) // pass hmResult as parameter
	    }


	    /*
	     * Filtered artikels based on the  subSysNr 
	     * 
	     */
	    if(params.subSysNr != null && !params.subSysNr.equals("")){
	      lbResult = getArtBsdOnsubSysNrSearch(UFMUtils.doSplit(params.subSysNr),lbResult) // pass lbResult as parameter
	    }	 	    
	    
	   lbResult
  	}//end of getFilterArticleInfo	 

   /* 
	* Get the valid articles based on artikel description, search from MD
    */
	def getArtBsdOnArtDescSearch(artDesc: String, lbOrdArt: ListBuffer[StkOrdCorrArticleEntity]): ListBuffer[StkOrdCorrArticleEntity] = {
	   var lbDescResult = new ListBuffer[StkOrdCorrArticleEntity]
	  /* Apply article description filter, on master list */
        if (artDesc !=null && artDesc.trim() != "") {
          /* Wild card search */
          if (artDesc.trim().startsWith("%") && artDesc.trim().endsWith("%")) {
            var descCriteria = artDesc
            val resDescCriteria = descCriteria.replaceAll("%", "")
            lbOrdArt.foreach(ele => if(ele.artDesc.trim().toLowerCase.contains(resDescCriteria.trim().toLowerCase)) {
   	  			lbDescResult.append(ele)
		     })
          } else if (artDesc.trim().startsWith("%")) {          	
            var descCriteria = artDesc
            val resDescCriteria = descCriteria.replaceAll("%", "")
            lbOrdArt.foreach(ele => if(ele.artDesc.trim().toLowerCase.endsWith(resDescCriteria.trim().toLowerCase)) {
   	  			lbDescResult.append(ele)
		     })            
            
          } else if (artDesc.trim().endsWith("%")) {          	
            var descCriteria = artDesc
            val resDescCriteria = descCriteria.replaceAll("%", "")
            
            lbOrdArt.foreach(ele => if(ele.artDesc.trim().toLowerCase.startsWith(resDescCriteria.trim().toLowerCase)) {
   	  			lbDescResult.append(ele)
		     })               
		     
          } else {
            var descCriteria = artDesc
            lbOrdArt.foreach(ele => if(ele.artDesc.trim().equalsIgnoreCase(descCriteria.trim())) {
   	  			lbDescResult.append(ele)
            })
          }  // end of else 
        }// end of "artDesc" null check
	  

	  lbDescResult
	}//end of getArtBsdOnArtDescSearch	    
    
    
	/* 
	* Get the valid articles based on sgNo
	*/
	def getArtBsdOnsgNoSearch(sgNr: String, lbOrdArt:  ListBuffer[StkOrdCorrArticleEntity]): ListBuffer[StkOrdCorrArticleEntity] = {
	  var lbSgNrResult = new ListBuffer[StkOrdCorrArticleEntity]
	  if(sgNr !=null && sgNr.trim() != ""){
	    val arrSg: Array[String] = if (sgNr.contains(','))sgNr.split(',')
	  				   else  Array("")	
	  	if(sgNr.contains(',')){
		     for ( x <- arrSg ) {
		       if(checkIfNumber(x)) {
	    	 	  lbOrdArt.foreach(ele => if(ele.sortGrp == x.toInt) {
			      lbSgNrResult.append(ele)
			     })		
		       } 
		     }
	  	}else {
	  	  if(checkIfNumber(sgNr)) {
	  		lbOrdArt.foreach(ele => if(ele.sortGrp == sgNr.toInt) {
		    lbSgNrResult.append(ele)
		   })
	  	  } 
	  	}
	  }
	  //log.debug("filtered list size:  "+hmResult.size)
	  lbSgNrResult
	}//end of getArtBsdOnsgNoSearch		

	
	
	/* 
	* Get the valid articles based on subSysNr, search from MD
	*/
	def getArtBsdOnsubSysNrSearch(subSysNr: String, lbOrdArt:  ListBuffer[StkOrdCorrArticleEntity]): ListBuffer[StkOrdCorrArticleEntity] = {
	  var lbsubSysNrResult = new ListBuffer[StkOrdCorrArticleEntity]
	  if(subSysNr !=null && subSysNr.trim() != ""){
	    val arrSg: Array[String] = if (subSysNr.contains(','))subSysNr.split(',')
	  				   else  Array("")	
	  	if(subSysNr.contains(',')){
		     for ( x <- arrSg ) {
		       if(checkIfNumber(x)) {
	    	 	  lbOrdArt.foreach(ele => if(ele.subSysNr == x.toInt) {
			      lbsubSysNrResult.append(ele)
			     })		
		       } 
		     }
	  	}else {
	  	  if(checkIfNumber(subSysNr)) {
	  		lbOrdArt.foreach(ele => if(ele.subSysNr == subSysNr.toInt) {
		    lbsubSysNrResult.append(ele)
		   })
	  	  } 
	  	}
	  }
	  //log.debug("filtered list size:  "+hmResult.size)
	  lbsubSysNrResult
	}//end of getArtBsdOnsgNoSearch		
	

   /*
    * checking the number validity
	*/
 	def checkIfNumber(str:String): Boolean  = {
        try {
            Integer.parseInt(str)
        } catch {
          case ex: NumberFormatException => return false
          case _: NumberFormatException => return false
        }
        return true
    }// end of checkIfNumber	
	
	 
  /**
   * To get the complete Query for transaction tables based on filter criteria.	
   */
    def getQry(params: StkOrdCorrSelectedFilterEntity):String = {
    	var resultQuery = ""
  		 resultQuery = getOrdQry  +params.getWhereClause() 	  		
     	resultQuery
   }//end of getQry

    
  /*
   * update the stock correction
   */
   def doUpdate (lbUpdOrd: ListBuffer[StkOrdCorrArticleEntity],filter:StkOrdCorrSelectedFilterEntity) : Int = {
       var retResult = 0
       val con = RootApp.datasource.getConnection()
	   val dateFormat = DateUtil.dateFormat
	   var  updPstmt:PreparedStatement = null
	   var artStatus =  ""
	     
	   try {
		  	 /* update query  */
			updPstmt   = con.prepareStatement(updateQuery)
			log.debug(" updQuery:"+updateQuery)
			

		   /*
			* loop through each prepared insert article list and insert header record and corresponding child record.
			*/
			lbUpdOrd.foreach(ele => {
			      val changeType = ele.getChangeType
			      log.debug(" doUpdate () :changeType :"+changeType+" GRQty "+ele.grQty)
			      changeType match {
 				  	case StateChangeType.UPDATE => {			        
						   log.debug(" grQty:"+ele.grQty+" ordPrice:"+ele.price+" artNr:"+ele.artNr+" varNr:"+ele.varNr+" gebiNr:"+ele.gebiNr+" tid:"+ele.tid+" OrdNr:"+ele.ordNr+" artStatus:"+ele.artStatus+" originalGrQty:"+ele.originalGrQty)
						   
					     if(ele.artStatus.equals("CLO") &&  (ele.originalGrQty != None && ele.originalGrQty.asInstanceOf[Option[Float]].get  > 0f ) )  {
						       artStatus = "GRE"
						     }
						   else if (ele.artStatus.equals("CLO") &&  ( ele.originalGrQty  == None ) 
						       &&  ( Some(ele.grQty) !=None &&  ele.grQty.asInstanceOf[Option[Float]].get > 0f) ) {
						     artStatus = "EXP"
						   }
						   else {
						     artStatus=ele.artStatus
						   }
						   log.debug(" Dearived Status:"+artStatus)
						  /*
						   * Updating the order qty and price
						   */
						  
						   if( ele.grQty !=None ) {
						      updPstmt.setFloat(1,ele.grQty.asInstanceOf[Option[Float]].get)  //liefer_menge
						      updPstmt.setFloat(2,ele.grQty.asInstanceOf[Option[Float]].get)  //we_menge
						      
						      if(ele.boxInfo > 0 &&  (ele.originalGrQty != None && ele.originalGrQty.asInstanceOf[Option[Float]].get  > 0f ) )
						      {
						      var size = ele.originalGrQty.asInstanceOf[Option[Float]].get / ele.boxInfo.toFloat
						      
						        var box = ele.grQty.asInstanceOf[Option[Float]].get / size
						        
						         updPstmt.setFloat(3,box)                                       //we_box
						      }else{
						         if(ele.boxInfo == -1) updPstmt.setString(3,null) else updPstmt.setInt(3,0)  
						      }
						    
						   } 
						   else { 
						     updPstmt.setString(1,null)  //liefer_menge
						     updPstmt.setString(2,null)  //we_menge
						     updPstmt.setString(3,null)  //we_box
						   }
						   
						   
						   
						   /* To set the maintenance fields */				   
						   updPstmt.setString(4,filter.loggedInUserID)
						   updPstmt.setTimestamp(5,DateUtil.utilDateToSqlTimestamp(new Date()))
						   updPstmt.setString(6,artStatus)
						  /*
						   * where Clause 
						   */
						   updPstmt.setInt(7,ele.artNr)
						   updPstmt.setInt(8,ele.varNr)
						   updPstmt.setInt(9,ele.gebiNr)
						   updPstmt.setLong(10,ele.ordNr)
						   updPstmt.setLong(11,ele.tid)
						   
						   
						  /* To execute the query to update a record*/
					  	   val result= updPstmt.executeUpdate()
					  	   
 				 	 } // end of case 
 				  case _ => {}	
			       }// end of match
			  	   
				 }) // end of each article update

		 }catch {			
			case e:Exception => {
				retResult = -1
				log.error("doUpdate of orders  is failed:" ,e)
				throw e
			}
		} finally {			
			/* do finally operations */
			if (updPstmt != null) updPstmt.close()
			if (con != null) con.close()
		}//end of try
  	retResult
  } // end of doUpdate

 

   
   
   
   
 /*
  * update query for the price and qty on ZB_LIEF_BESTELLUNG table based on the given  articles id  
  */
   var updateQuery = """ 
	   			update zb_lief_bestellung set liefer_menge = ?,  we_menge=?, we_box=?, aend_pers_nr = ?, letz_aend_dat=?  , artikel_status = ?,  PERS_NR_SPERR ='UI_BV' where art_nr = ? and var = ? and gebi_nr = ? and  bestell_nr = ? and tid = ?   
	   			"""   
   
 /**
  * Get the all the order existing in transaction tables.
  */
  def getOrdQry():String = {  	
			val result = """

                                           SELECT
                                             zb.tid            as tid             --- primary key
                                            ---article entity
                                            ,zlb.art_nr        as artNr           --article Nr 
                                            ,zlb.var           as varNr           --varient 
                                            ,zlb.gebi_nr       as gebiNr          --Bundle Nr 
                                            ,zlb.subsys_art_nr as subSysNr        --subsysdtem Nr
                                            ,zb.projekt_xd_id  as projektId       --assortment
                                            ,zb.bestell_dat    as ordDay          --Order Day
                                            
                                            ---Order  entity
                                            ,zb.bestell_nr     as OrdNr           --Order Nr
                                            ,zlb.bestell_menge as ordQty          --Order Quantity 
                                            ,zlb.ek_preis_eur  as ufmPrice        --ufm price     
                                            ,zb.bestell_status as ordStatus       --Order Status  
                                            ,nvl(zlb.artikel_status,'EXP') as artStatus
                                            ,trunc(zb.liefer_dat)     as delDay          --Delivery DAy
                                            ---DC entity
                                            ,zb.lager_lief_nr  as dcSuppNr        --DC/Lager Nr
                                            ---supplier entity
                                            ,zb.lief_nr          as suppNr         --supplier 
                                            
                                            ,zlb.liefer_menge    as grQty
											,zlb.we_box          as boxInfo        --GR box info from MDLS
                                            ,zlb.VERTEILTE_MENGE as distQty
                                            
                                           --, (nvl(zlb.LIEFER_MENGE,0) - nvl(zlb.VERTEILTE_MENGE, 0) )      as   remQty
										    ,decode (zlb.liefer_menge,null,(nvl(zlb.BESTELL_MENGE,0) - nvl(zlb.VERTEILTE_MENGE, 0)),(nvl(zlb.LIEFER_MENGE,0) - nvl(zlb.VERTEILTE_MENGE, 0) )  ) AS remQty			  
                                            FROM 
                                                   zb_bestellung zb
                                                   ,zb_lief_bestellung zlb
                                                   ,li_lieferant ll
                                              WHERE 1               		 = 1   
                                              AND   zb.tid          		 = zlb.tid
                                              ANd   zb.lief_nr       		 = ll.lief_nr
                                              AND   UPPER(zb.BESTELL_TYP)    = 'STOC'
											  AND   UPPER(zb.BESTELL_STATUS) = 'EXP'
                                              AND  (  TRUNC(ZB.LIEFER_DAT ) <= TRUNC(SYSDATE) 
                                                      AND (   
                                                            UPPER(ZLB.ARTIKEL_STATUS)    = 'EXP'
                                                            OR UPPER(ZLB.ARTIKEL_STATUS) = 'PR_UPD'
                                                            OR UPPER(ZLB.ARTIKEL_STATUS) = 'QU_UPD'                                                   
                                                        --    OR  ZLB.ARTIKEL_STATUS IS NULL 
                                                           )
                                                    
                                                   OR UPPER(ZLB.ARTIKEL_STATUS) = 'GRE'
                                                   OR UPPER(ZLB.ARTIKEL_STATUS) = 'CLO'      
                                                  )
    				"""
				
		result
  }//end of getDelDayOrdQryHead
    
 
   
  /**
  * Get the available stock at article and DC level
  */
  def getRemStockQry():String = {
    
    val result = """
						 SELECT
						    zlb.art_nr        as artNr
						   ,zlb.var           as varNr
						   ,zlb.gebi_nr       as gebiNr
						   ,zb.lager_lief_nr  as dcNr
						,   nvl(sum ( decode(zlb.LIEFER_MENGE, NULL, (nvl(zlb.BESTELL_MENGE, 0) - nvl(zlb.VERTEILTE_MENGE, 0)), (nvl(zlb.LIEFER_MENGE, 0) - nvl(zlb.VERTEILTE_MENGE, 0))) ),0)
						            as   remStk
						 FROM 
						       zb_bestellung zb
						       ,zb_lief_bestellung zlb
						  WHERE 1               		  = 1   
						  AND   zb.tid          		  = zlb.tid
						  AND   UPPER(zb.BESTELL_TYP)     = 'STOC'
						  AND   UPPER(zb.BESTELL_STATUS)  = 'EXP'
 						  AND (UPPER(zlb.artikel_status) in ( 'GRE','EXP') 
    							OR  zlb.artikel_status is null
    						)
              AND TRUNC(ZB.LIEFER_DAT)<=TRUNC(SYSDATE)

    			"""
    	result
  }
   
 /*
  * Available Stock Group By Query 
  */
  val remStkGroupBy = 
	  					"""
						 group by
						 zlb.art_nr
						,zlb.var 
						,zlb.gebi_nr
						,zb.lager_lief_nr
	  					"""
    
/*
  * Query to get the hier lfd
  */
  val hierLfdAndSaleLineNrQry ="""
                        select  rv.hier_lfd as hierLfd
	  						   ,rv.vl       as salesLineNr
                         from zb_vl zv ,rt_vl2 rv
                        where 1               = 1  
	  					  and zv.hier_lfd= rv.hier_lfd
                          and rv.kz_wws != 899
                          and zv.kz_aktiv = 1 and zv.sub_in_hier_lfd is null 
                          and sysdate between rv.gueltig_ab and rv .gueltig_bis 
                          and ROWNUM < 2 
	  			"""
    
    val qry2CheckIsArtAssMoved ="""
                  select count(*) as cnt from zb_lief_bestellung 
                  where 1=1 
                  and bestell_typ ='STOC'
                  and art_nr = ?
                  and var   = ?
                  and gebi_nr = ?
                  and nvl(vorbest_xd_id,0)  = ?
          """  
    
  /*
  * Missing article info from zb_artikel_view table  
  */
  val artInfoQry ="""
                        select 
						  art.art_bez as artDesc 
						 ,art.gebi content_bundle 
						 ,art.sg_nummer  sg_nr
						,ZB150K01.getSubsysNr(art.art_nr, art.var, art.gebi_nr, sysdate,?)  subsys
    					,pa.werbe_info as promotion  
						from zb_artikel_view  art , ZB_PROJEKTARTIKEL_XD pa  
						where  1=1
						and rownum  = 1 
						and art.art_nr  = ?
						and art.var     = ?
						and art.gebi_nr = ?
    					and pa.art_nr = art.art_nr   
            			and pa.var = art.var 
            			and pa.gebi_nr = art.gebi_nr 
    					and trunc(?) BETWEEN art.maj_gueltig_ab AND art.maj_gueltig_bis
          				and trunc(?) BETWEEN art.mam_gueltig_ab AND art.mam_gueltig_bis
          				and trunc(?) BETWEEN art.max_gueltig_ab AND art.max_gueltig_bis
    
	  			"""  
    
    
}// end of StkOrdCorrGlue 