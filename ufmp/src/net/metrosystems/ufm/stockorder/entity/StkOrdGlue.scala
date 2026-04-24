package net.metrosystems.ufm.stockorder.entity

import java.sql.CallableStatement
import java.sql.Connection
import java.sql.PreparedStatement
import java.sql.ResultSet
import java.sql.SQLException
import java.util.Date
import scala.annotation.serializable
import scala.collection.mutable.ArrayBuffer
import scala.collection.mutable.HashMap
import scala.collection.mutable.ListBuffer
import scala.math.BigDecimal.double2bigDecimal
import scala.math.BigDecimal.int2bigDecimal
import scala.math.BigDecimal.javaBigDecimal2bigDecimal
import scala.util.control.Breaks.break
import scala.util.control.Breaks.breakable
import net.metrosystems.base.persistence.DBGlue
import net.metrosystems.base.util.DateUtil
import net.metrosystems.base.util.StateChangeType
//import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.RootApp
import net.metrosystems.ufm.common.calc.ArtVarGeb
import net.metrosystems.ufm.common.masterdata.ArticleInfoEntity
import net.metrosystems.ufm.common.util.UFMUtils
import java.util.Calendar
import org.apache.commons.beanutils.converters.SqlDateConverter
import java.util.ArrayList
import net.metrosystems.ufm.palfactor.service.PalFactorService
import net.metrosystems.ufm.common.calc.ArtVarGeb
import org.springframework.beans.factory.annotation.Autowired
import net.metrosystems.ufm.ordermaintenance.entity.OMUtilGlue
import net.metrosystems.ufm.common.util.MRPUtils
import net.metrosystems.ufm.common.util.BUBPUtilGlue
import net.metrosystems.base.util.UFMLogger
import StkOrdGlue.log
import net.metrosystems.base.web.{RootApp, RootAppConstants, RootWebpage}
import java.util.Calendar
import java.util.GregorianCalendar
object StkOrdGlue {
  val log = UFMLogger.namedLog(classOf[StkOrdGlue].getCanonicalName()) 
}

@serializable 
class StkOrdGlue(palFactorService:PalFactorService) extends DBGlue[StkOrdArticleEntity]{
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
  var hmStkOrdArtEntities = new HashMap[ArtVarGeb, StkOrdArticleEntity]
  val dateFormat = DateUtil.dateFormat
  val stkOrdInsUpdGlue = new StkOrdInsUpdGlue()
  val bubpUtilGlue = new BUBPUtilGlue() //UFM-457
  var values = new ListBuffer[StkOrdHistoricalSalesEntity]
  var filterEntity=0
  /**
   * To get the stock order entities(Article Entities, DC Entities, Supplier entities, DelDay entities, Order entities)
   * @To Do
   */
   def getStkOrdEntities(params: StkOrdSelectedFilterEntity ): HashMap[ArtVarGeb,ListBuffer[StkOrdArticleEntity]] = {
		
   	    var hmFilterdArtMD = new HashMap[ArtVarGeb, ListBuffer[ArticleInfoEntity]]
   	    var hmStkOrdArtEntities = new HashMap[ArtVarGeb,ListBuffer[StkOrdArticleEntity]]
    	val con = RootApp.datasource.getConnection()
    	var articleMD     = new scala.collection.immutable.HashMap[ArtVarGeb,List[ArticleInfoEntity]]    	
		try {
    		/*
    		 *  selected week days is not part of the delivery date range return empty hash map.
    		 */
    		val createDDLB = createDelDays(params)
    		if(createDDLB.size==0 && ( params.dayEnt.mon ||params.dayEnt.tue||params.dayEnt.wed || params.dayEnt.thu ||params.dayEnt.fri ||params.dayEnt.sat ||params.dayEnt.sun )) {
    		  
    			 try{
    				if (con != null) con.close()
    			 }catch {
    			   case e:Exception => {
    				   log.error("getStkOrdEntities close the connection:" ,e)
    			   }
    			 }
     			 return hmStkOrdArtEntities
    		} // end of IF 
    		
    		con.setAutoCommit(false)
    		
		 	log.info("==============================================================================")    		
		 	log.info("Start getStkOrdEntities()....."+ System.currentTimeMillis())
		    log.info("==============================================================================")
		 	/*
		 	 * Get the In Memory Article Information
		 	 */
    		try {
          filterEntity=params.puar
    		  /* From Filter ,if DelDayUntil is not given then assign the  DelDayFrom to DelDayUntil */
    		  if (params.DelDayUntil == null || params.DelDayUntil.equals("")) params.DelDayUntil = params.DelDayFrom
    			 articleMD = RootApp.proxyMD.getArticleInfoListMap(params.DelDayFrom, params.DelDayUntil)
    			}catch {
		 		case e:Exception => {
				throw new Exception ("  In memory data not loaded.Please contact Administrator...")
		 		}
    		}	
		 	
		    /*Get the filtered Articles from the Master Data cache Object*/ 
		 	hmFilterdArtMD =  getFilterArticleInfo(params, articleMD)     //return HashMap of [ArtVarGeb,ArticleInfoEntity]
		 	
		 	log.info("==============================================================================")		 	
		 	log.info(" In Memory Article  size:"+hmFilterdArtMD.toList.size)
		 	log.info("==============================================================================")
		 	
		 	/*Get the stock order artikel entities as hash map*/
		 	if (hmFilterdArtMD.size > 0 ) hmStkOrdArtEntities = getStkOrdArtEntities(params,hmFilterdArtMD)
		 	
		 	/*prepare validity period entities for artcle*/
           if (hmStkOrdArtEntities.size > 0) hmStkOrdArtEntities = getValidPeriodEntities(params, hmStkOrdArtEntities)
		 	
		 	/*The below method will update the above hash map 'hmStkOrdArtEntities'
		 	 * with supplier list for each stock order artikel entity
		 	 */		 	
		 	log.info("Start addArtSuppList ...Call =>"+ System.currentTimeMillis())
		 	if (hmStkOrdArtEntities.size > 0 )addArtSuppList(params,hmStkOrdArtEntities,con)
		 	log.info("End addArtSuppList ...  Call =>"+ System.currentTimeMillis())
		 	values = histSalesData(params,hmStkOrdArtEntities,con)
      
		 	//log.info("temp tablee "+artvar(con))
		 	log.info("==============================================================================")
		 	log.info("Stocke Order Article Size:"+hmStkOrdArtEntities.toList.size)
		 	log.info("==============================================================================")
		 	/*
		 	 * set the moq and factor for the article and supplier combination at supplier level
		 	 */
		 	log.info("Start setSuppMOQAndFactor ...Call=>")
		 	if (hmStkOrdArtEntities.size > 0 )setSuppMOQAndFactor(hmStkOrdArtEntities,con)
		 	log.info("After setSuppMOQAndFactor ...Call=>")		 		
		 	
		 	
		 	/* The below method will update the above hash map 'hmStkOrdArtEntities'
		 	 * with dc list for each stock order artikel entity
		 	 */
		 	log.info("Start addArtDCList ...Call")
		 	if (hmStkOrdArtEntities.size > 0 )addArtDCList(params,hmStkOrdArtEntities)
		 	log.info("End addArtDCList ...Call")

	
		 	/*This will update the hash map hmStkOrdArtEntities with 
		 	 * orders and deliver day entities
		 	 */
		 	log.info("Start addDelDayOrdList ...Call=>")
		 	if (hmStkOrdArtEntities.size > 0 ) addDelDayOrdList(params,hmStkOrdArtEntities,con )
		 	log.info("End addDelDayOrdList .....Call=>")
		 	/* 
		 	 * Add Empty delivery day based on max delivery day list an Article entity 
		 	 */
		 	log.info("Start addEmptyDelDays ...Call=>")
		 	if (hmStkOrdArtEntities.size > 0 )addEmptyDelDays(hmStkOrdArtEntities,params )
		 	log.info("End addEmptyDelDays ....Call=>")
		 	
		 	/* 
		 	 * Add Empty orders based on supplier list for an Article entity 
		 	 */
		 	log.info("Start addEmptyOrders ...Call=>")
		 	if (hmStkOrdArtEntities.size > 0 )addEmptyOrders(hmStkOrdArtEntities )
		 	log.info("End addEmptyOrders ...  Call=>")
		 	/*
		 	 * add article and supplier reference to the order entity 
		 	 */

		 	log.info("Start addArtSuppToOrder ...Call=>")
		 	if (hmStkOrdArtEntities.size > 0 )addArtSuppToOrder(hmStkOrdArtEntities )
		 	log.info("End addArtSuppToOrder ...  Call=>")
		 	
		 	/*
		 	 * set the sperr_stat (blocking code ) to the each delivery day level for each article  and supplier 
		 	 */
		 	log.info("Start setSperrStatus ...Call=>")
		 	if (hmStkOrdArtEntities.size > 0 )setSperrStatus(hmStkOrdArtEntities,con)
		 	log.info("After setSperrStatus ...Call=>")				 	
		 	
		 	/*
		 	 * update the available quantity 
		 	 */
		 	log.info("Start setAvailableQty ...Call=>")
		 	if (hmStkOrdArtEntities.size > 0 ) setAvailableQty( hmStkOrdArtEntities,params,con )
		 	log.info("End setAvailableQty ...  Call=>")
		 			 	
		 	/*
		 	 * update the on order quantity 
		 	 */
		 	log.info("Start updOnOrdqty ...Call=>")
		 	if (hmStkOrdArtEntities.size > 0 )updOnOrdqty( hmStkOrdArtEntities,con )
		 	log.info("End updOnOrdqty ...  Call=>")
		 			 	
		 	/*
		 	 * update moq and factor for the DC and article
		 	 */
		 	log.info("Start updMOQAndFactor ...Call=>")
		 	if (hmStkOrdArtEntities.size > 0 )updMOQAndFactor( hmStkOrdArtEntities,con )
		 	log.info("End updMOQAndFactor ...  Call=>")
		 			 	
		 	/*
		 	 * setting the BUBP price for the order entity
		 	 */
		 	log.info("Start setBUBP ...Call=>")
		 	if (hmStkOrdArtEntities.size > 0 ) setBUBP(hmStkOrdArtEntities,params, con )	 	
		 	log.info("End setBUBP ...  Call=>")
      
      /* Setting BUBP Permanent Value: UFM-457 */
      log.info("Start setBUBPPermValue ...Call=>")
      if (hmStkOrdArtEntities.size > 0 ) setBUBPPermValue(params.puar,hmStkOrdArtEntities, con )    
      log.info("End setBUBPPermValue ...  Call=>")
	
			/* setting the blocking code at article nad dc level 	 */
		    log.info("start  setArtDCSperrStatus ...Call=>")
			if (hmStkOrdArtEntities.size > 0) setArtDCSperrStatus(hmStkOrdArtEntities, con)
			log.info("End setArtDCSperrStatus().....Call=>" + System.currentTimeMillis())

			/*	set daily orders new and exported quantities	*/
			log.info("Start to set daily orders new and exported quantities ...Call=>")
		 	if (hmStkOrdArtEntities.size > 0 ) setDailyArticlesQuantities(hmStkOrdArtEntities.flatMap(_._2).toList, params, con )	 	
		 	log.info("End to set daily orders new and exported quantities ...  Call=>")
		 	
		 	/* UFM 562	update orderday for old orders in new state in given del date range	*/
			log.info("Start to update orderday for old orders in new state in given del date range ...Call=>")
		 	val oldorderExistArts = hmStkOrdArtEntities.flatMap(_._2).filter(_.oldOrdersOrdDatToUpdate.size>0)
		 	var listofExistingOrds = ListBuffer[String]()	
		 	oldorderExistArts.foreach(ele=>{		 	  	 	  
		 	  listofExistingOrds.++=(ele.oldOrdersOrdDatToUpdate)		 	  
		 	})
		 	listofExistingOrds = listofExistingOrds.distinct
		 	var existingOrders = new StringBuffer()
		 	listofExistingOrds.foreach( ordnum => {
		 	  existingOrders.append(ordnum)
		 	  existingOrders.append(",")
		 	})
		if(existingOrders.length()>0){
		  existingOrders = existingOrders.deleteCharAt(existingOrders.length() - 1)
		  log.info("old orders to update orderday" + existingOrders)
		  updateOldStkOrderOrdDate(existingOrders.toString(), con)
		}
	 	log.info("End to update orderday for old orders in new state in given del date range ...Call=>")
		
			
			//debugInfo(hmStkOrdArtEntities)

			/* Commit the total transaction */
			con.commit()
			log.info("==============================================================================")
			log.info("END getStkOrdEntities()....." + System.currentTimeMillis())
			log.info("==============================================================================")	 	
		 	
			params.isFromSTAS match {
				case true => hmStkOrdArtEntities = setSTASGapQty(params, hmStkOrdArtEntities)   
				case _ => /* Do nothing */
			}
		 	
		} catch {			
			case e:Exception => {
				log.error("getStkOrdEntities operation of Articles is failed:" ,e)
				con.rollback()
				throw e
			}
		} finally {			
			/* do finally operations */
			if (con != null) con.close()
		}//end of try
	 	hmStkOrdArtEntities
  }//end of getStkOrdEntities
  
  /*1EGT161188 - UFM Direct link from dialoge STAS  to STOC*/
  def setSTASGapQty(filter: StkOrdSelectedFilterEntity, artLi: HashMap[ArtVarGeb, ListBuffer[StkOrdArticleEntity]]): HashMap[ArtVarGeb, ListBuffer[StkOrdArticleEntity]] = {
    var result = new HashMap[ArtVarGeb, ListBuffer[StkOrdArticleEntity]]
    var Supplierpercentage=RootApp.MultiSupplierData(filter.puar,filter.projektID)
    var dcLevelCheck=Supplierpercentage.groupBy{ element =>( element._1,element._2,element._3,element._4)}
    var sum=0
    filter.artDCGapQtyMap.foreach(stasArtEle => {
      artLi.foreach(soArtEleLi => {
       
        (stasArtEle._1 == soArtEleLi._1) match {
          case true => {
             var lbArt = new ListBuffer[StkOrdArticleEntity]
            
            soArtEleLi._2.foreach(soArtEle => {
              val stasDCLb = stasArtEle._2
              log.info(" article map size " + stasDCLb.size)
              stasDCLb.foreach(stasDcEle => {
                soArtEle.dcEntities.foreach(soDcEle => {
                  if (soDcEle.dcSuppNr == stasDcEle._1) {
                    soDcEle.delDayEntities.foreach(ddEle => {
                      var key=(ddEle.ordEntities.head.artEnty.artNr,ddEle.ordEntities.head.artEnty.varNr,ddEle.ordEntities.head.artEnty.gebiNr,soArtEleLi._2.head.dcEntities.head.dcSuppNr)
                      if(dcLevelCheck.contains(key)){ 
                       var percentage=dcLevelCheck.get(key).get
                       for(i<-percentage){
                        sum =sum + i._6
                       }
            
                       if(sum!=0)
                       {
                       val sortedSuppPercentage =percentage.sortBy(ele=>ele._6).reverse.head   
                       val supplierOrdenty = ddEle.ordEntities.filter(_.suppEnty.suppNr == sortedSuppPercentage._5).toList.head
                       val supplier=  supplierOrdenty.suppEnty  
                       if(RootApp.sqsBoxCap(filter.puar.toInt).equalsIgnoreCase("1") && soArtEleLi._2.head.isKg && supplier.isMultiple ==true && soArtEleLi._2.head.cbb==1){
                        var ceiledQty = math.floor(stasDcEle._2 *supplier.moq ).toFloat 
                        if(ceiledQty<supplier.moq) ceiledQty = supplier.moq
                        val roundedQty = UFMUtils.getRounded2MOQ(ceiledQty, supplierOrdenty.suppEnty.moq, supplierOrdenty.suppEnty.isMultiple)
                        supplierOrdenty.ordQtytemp_=((supplierOrdenty.ordQty/supplier.moq) + UFMUtils.getOneDicimal((roundedQty/supplier.moq  )))
                        supplierOrdenty.ordQty_=(supplierOrdenty.ordQty + (roundedQty))
                       }
                       else{
                       var zeroMoqCheck = if(RootApp.sqsBoxCap(filter.puar.toInt).equalsIgnoreCase("1") && soArtEleLi._2.head.isKg && soDcEle.moq == 0f) true else false
                       supplierOrdenty.ordQty_=(UFMUtils.getRounded2MOQ((supplierOrdenty.ordQty + stasDcEle._2), supplier.moq, supplier.isMultiple,isZeroMoq = zeroMoqCheck))
                       }
                       }
                       if(sum==0){
                         val supplier = ddEle.ordEntities.head.suppEnty
                        if(RootApp.sqsBoxCap(filter.puar.toInt).equalsIgnoreCase("1") && soArtEleLi._2.head.isKg && supplier.isMultiple ==true && soArtEleLi._2.head.cbb==1){
                        var ceiledQty = math.floor(stasDcEle._2 *supplier.moq ).toFloat
                        if(ceiledQty<supplier.moq) ceiledQty = supplier.moq
                        val roundedQty = UFMUtils.getRounded2MOQ(ceiledQty, ddEle.ordEntities.head.suppEnty.moq, ddEle.ordEntities.head.suppEnty.isMultiple)
                        ddEle.ordEntities.head.ordQtytemp_=((ddEle.ordEntities.head.ordQty/supplier.moq) + UFMUtils.getOneDicimal((roundedQty/supplier.moq  )))
                        ddEle.ordEntities.head.ordQty_=(ddEle.ordEntities.head.ordQty + (roundedQty))
                       }
                       else{
                        var zeroMoqCheck = if(RootApp.sqsBoxCap(filter.puar.toInt).equalsIgnoreCase("1") && soArtEleLi._2.head.isKg && soDcEle.moq == 0f) true else false
                       ddEle.ordEntities.head.ordQty_=(UFMUtils.getRounded2MOQ((ddEle.ordEntities.head.ordQty + stasDcEle._2), ddEle.ordEntities.head.suppEnty.moq, ddEle.ordEntities.head.suppEnty.isMultiple,isZeroMoq = zeroMoqCheck))
                       }
                        }
                       sum=0
                       
                      }
                      else { 
                        val supplier = ddEle.ordEntities.head.suppEnty
                        if(RootApp.sqsBoxCap(filter.puar.toInt).equalsIgnoreCase("1") && soArtEleLi._2.head.isKg && supplier.isMultiple ==true && soArtEleLi._2.head.cbb==1){
                        var ceiledQty = math.floor(stasDcEle._2 *supplier.moq ).toFloat
                        if(ceiledQty<supplier.moq) ceiledQty = supplier.moq
                        val roundedQty = UFMUtils.getRounded2MOQ(ceiledQty, ddEle.ordEntities.head.suppEnty.moq, ddEle.ordEntities.head.suppEnty.isMultiple)
                        ddEle.ordEntities.head.ordQtytemp_=((ddEle.ordEntities.head.ordQty/supplier.moq) + UFMUtils.getOneDicimal((roundedQty/supplier.moq  )))
                        ddEle.ordEntities.head.ordQty_=(ddEle.ordEntities.head.ordQty + (roundedQty))
                        }
                      
                      else{
                      var zeroMoqCheck = if(RootApp.sqsBoxCap(filter.puar.toInt).equalsIgnoreCase("1") && soArtEleLi._2.head.isKg && soDcEle.moq == 0f) true else false
                      ddEle.ordEntities.head.ordQty_=(UFMUtils.getRounded2MOQ((ddEle.ordEntities.head.ordQty + stasDcEle._2), ddEle.ordEntities.head.suppEnty.moq, ddEle.ordEntities.head.suppEnty.isMultiple,isZeroMoq = zeroMoqCheck))
                      }
                      }
                      })
                  }
                })
              })
              lbArt.append(soArtEle)
            })
             result += (soArtEleLi._1 -> lbArt)
          }
          case _ => /**/
        } // end of outter match 
       
      })
    })
    result
  } // end of  setSAASGapQty
  
  /*
   * Adding the article and supplier reference to the order entity
   */
   def addArtSuppToOrder(stkOrdArtEntities:  HashMap[ArtVarGeb, ListBuffer[StkOrdArticleEntity]]) = {
		 stkOrdArtEntities.foreach(liEle => {
		  liEle._2.foreach( artEnt =>  { 
	 	  artEnt.dcEntities.foreach(dcEnt => {
		   
	 	    dcEnt.delDayEntities.foreach(delDayEnt => {
	 	        var i = 0
	 	    	delDayEnt.ordEntities.foreach(ordEnt => {
	 	    	  ordEnt.suppEnty = artEnt.suppEntities(i)
	 	    	  ordEnt.artEnty = artEnt
	 	    	  i += 1
	 	    	})	      
	  
	 	    })//end of dcEnt.delDayEntities.foreach
	 	  })//artEnt._2.dcEntities.foreach		   
		  })//end of artEnt list  
		 })//end of artEnt
  }//end of addArtSuppToOrder
  
  /* Create an empty order entities  based on the supplier list */
  def addEmptyOrders( stkOrdArtEntities:  HashMap[ArtVarGeb, ListBuffer[StkOrdArticleEntity]]	) = {
	log.debug("================Start of addEmptyOrders =======================")  	 	
 	stkOrdArtEntities.foreach(liEle => {
 	  liEle._2.foreach( artEnt =>  {
 	  
 	 var suppList = new ListBuffer[Int]()	
 	  artEnt.suppEntities.foreach(suppEnt => {
 	    suppList.append(suppEnt.suppNr)
 	  })
 	  artEnt.dcEntities.foreach(dcEnt => {
 	    dcEnt.delDayEntities.foreach(delDayEnt => {
 	    	var ordSuppList = new ListBuffer[Int]()	
 	     	delDayEnt.ordEntities.foreach(ordEnt =>{
 	        	 ordSuppList.append(ordEnt.suppNr)
 	       })
 	       for (sItem <- suppList) { 
 	         if(!ordSuppList.toList.contains(sItem)){
 	           var dat = DateUtil.toUtilDate(DateUtil.getCurrentDate())
 	          delDayEnt.ordEntities.append(new StkOrdOrderEntity(0L,dat,delDayEnt.delDay,0,0f,"",sItem,0f))
 	         }//end of If condition 
 	       }//end of for loop   
 	    })//end of dcEnt.delDayEntities.foreach
 	  })//artEnt._2.dcEntities.foreach

 	  /*Sorting the orders list*/
 	  artEnt.dcEntities.foreach(dcEnt => {
 	    dcEnt.delDayEntities.foreach(delDayEnt => {
 	    	var exsOrdList = delDayEnt.ordEntities
 	    	var sortOrdLB = new ListBuffer[StkOrdOrderEntity]()
 	    	sortOrdLB.appendAll(exsOrdList)
 	    	
 	    	for(x <- exsOrdList) {
 	    		if(x.suppNr != 0 ){
 	    		  val idx = suppList.indexOf(x.suppNr)
 	    		  sortOrdLB.update(idx,x)
 	    		}
 	    	}
 	       if(sortOrdLB.size > 0){
 	    	delDayEnt.ordEntities.clear()
 	        delDayEnt.ordEntities.appendAll(sortOrdLB)
 	       } 
 	        
 	    })//end of dcEnt.delDayEntities.foreach
 	  })//artEnt._2.dcEntities.foreach 	  
 	  
 	 })// article list 
 	})//end of stkOrdArtEntities.foreach
 	log.debug("================End of addEmptyOrders =======================")
  }//end of addEmptyOrders  
  
  /* Create an empty delivery day entities for remaining articles based on the 
   * max delivery days for a article. This is required for screen rendering
   */
 def addEmptyDelDays(stkOrdArtEntities:  HashMap[ArtVarGeb, ListBuffer[StkOrdArticleEntity]],sldFlEnty: StkOrdSelectedFilterEntity) = {
    log.debug("================Start of addEmptyDelDays=======================") 
    
      /*
       * create delivery days for the selected week days in the Filter.	
       */
    val createDDLB = createDelDays(sldFlEnty)
    log.debug("create days:"+createDDLB)
    
    /* Selected delivery days in the Filter criteria */
    var deldayFrom = sldFlEnty.DelDayFrom 
    var deldayUntil = sldFlEnty.DelDayUntil
    
    var maxDelDayLB = new ListBuffer[StkOrdDelDayEntity]()
    
    /* Get the maximum delivery day list */
    stkOrdArtEntities.foreach(liEle => {
      
      liEle._2.foreach( artEnt => {
      artEnt.dcEntities.foreach(eleDC => {
         if(eleDC.delDayEntities.size > maxDelDayLB.size)
           maxDelDayLB = eleDC.delDayEntities
           
         /* Create an empty delivery days based on the selected 
          * delivery day range
          */  
         if(maxDelDayLB.isEmpty){
           /* initialize the loop control date object */
           var lpDate = if(deldayFrom != null)deldayFrom else new Date()
           if(deldayUntil == null)deldayUntil = DateUtil.getNextDayDate()
           
           while(!lpDate.after(deldayUntil)){

             /* Add the delivery day entity */
             if(createDDLB.contains(lpDate))
            	 eleDC.delDayEntities.append(new StkOrdDelDayEntity(lpDate))
             /* increment the lpDate */
             lpDate = new Date(lpDate.getYear(),lpDate.getMonth(),lpDate.getDate()+1)
           }
         }else {//end of maxDelDayLB.isEmpty  
               val deldayLB = new ListBuffer[Date]()
               for(ele <- eleDC.delDayEntities) deldayLB.append(ele.delDay)
                 
              /* initialize the loop control date object */
              var lpDate = if(deldayFrom != null)deldayFrom else new Date()
              if(deldayUntil == null)deldayUntil = DateUtil.getNextDayDate()
	          while(!lpDate.after(deldayUntil)){

	            /* Add the delivery day entity */
	             if(!deldayLB.contains(lpDate)&& createDDLB.contains(lpDate) ){
	            	 eleDC.delDayEntities.append(new StkOrdDelDayEntity(lpDate))
	             }
	             /* increment the lpDate */
	             lpDate = new Date(lpDate.getYear(),lpDate.getMonth(),lpDate.getDate()+1)
	           }             
         }//end of else
      })//end of eleDC
      })//end of artticle list
    })//end of artEnt
    
    
    /* Loop through for sorting delivery days from Left to Right */
    stkOrdArtEntities.foreach(liEle => {
      liEle._2.foreach( artEnt => {
      artEnt.dcEntities.foreach(eleDC => {
         /* Sorting the delivery days from left to right */
         var ddSortedLB = eleDC.delDayEntities.sortWith((a,b) => a.delDay.compareTo(b.delDay)<0)
         if(ddSortedLB.size >0) {
           eleDC.delDayEntities.clear()
           eleDC.delDayEntities.appendAll(ddSortedLB)
         }

      })//end of eleDC
      })//end of artEnt list
    })//end of artEnt
    
    log.debug("================End of addEmptyDelDays=======================") 
    
  }//end of addEmptyDelDays
  

  /*
   * Create the delivery days for the selected week days in the Filter.
   */
  def createDelDays(filter:StkOrdSelectedFilterEntity ): ListBuffer[Date] ={
    
    val delDayLB = new ListBuffer[Date]
    var diff = 0
    var i    = 0
    
    /*
     * Get difference between From Date and Until Date
     */
    if(filter.DelDayFrom!=null && filter.DelDayUntil != null ) {
     
      diff= DateUtil.daysBetween(filter.DelDayFrom,filter.DelDayUntil)
     
    }else if(filter.DelDayFrom == null && filter.DelDayUntil == null ) {
      
      filter.DelDayFrom  = DateUtil.getNextDayDate()
      filter.DelDayUntil = DateUtil.getNextDayDate()
      
    }else if  ( filter.DelDayFrom  == null && filter.DelDayUntil != null ) {
      filter.DelDayFrom  = filter.DelDayUntil
    }
    
    while ( i <= diff) {
    	
        /*
         * get the week day value [ 0,1,2,3,4,5,6]
         */
       val runDate = new Date(filter.DelDayFrom.getYear(),filter.DelDayFrom.getMonth(),filter.DelDayFrom.getDate()+i)
       
       /*
        * In case all the week days checkboxes are de-selected then need to render the delivery day panel FromDelDay to UntilDay.
        */
       if (!filter.dayEnt.sun && !filter.dayEnt.mon &&  !filter.dayEnt.tue &&  !filter.dayEnt.wed &&  !filter.dayEnt.thu 
        		 		&&  !filter.dayEnt.fri && !filter.dayEnt.sat   )  {
    	   delDayLB.append(runDate)	
       }else {
    	   log.debug("runDate:"+runDate)
    	   runDate.getDay() match {
	           case 0 =>  if (filter.dayEnt.sun)  delDayLB.append(runDate) // SUNDAY 
		       case 1 =>  if (filter.dayEnt.mon)  delDayLB.append(runDate) // MONDAY
		       case 2 =>  if (filter.dayEnt.tue)  delDayLB.append(runDate) // TUEDAY
		       case 3 =>  if (filter.dayEnt.wed)  delDayLB.append(runDate) // WEDNUSDAY
		       case 4 =>  if (filter.dayEnt.thu)  delDayLB.append(runDate) // THURSDAY
		       case 5 =>  if (filter.dayEnt.fri)  delDayLB.append(runDate) // FRIDAY
		       case 6 =>  if (filter.dayEnt.sat)  delDayLB.append(runDate) // SATURDAY
		       case _ =>  log.debug(" createDelDays:: no match found")
    	   }// end of match
       
       }// end of else 
      i += 1
      
     }// end of  while 
    
     delDayLB
    
  }// end of createDelDays

    
    	
  /*
  * set BUBP price 
  */
  def setBUBP(hmStkOrdInf: HashMap[ArtVarGeb, ListBuffer[StkOrdArticleEntity]],params: StkOrdSelectedFilterEntity, con: Connection)= {

    val prstBUBPIns      = con.prepareStatement(tempCalcBUBPQuery.toString() + params.getSuppWhereClause )
    log.debug(" prstBUBPIns:"+tempCalcBUBPQuery.toString() + params.getSuppWhereClause )
    
    val defBUBPParamStmt = con.prepareStatement(defBUBPParamQuery.toString())
    log.debug(" defBUBPParamStmt:"+defBUBPParamQuery.toString() )

    val pBUBPPriStmt = con.prepareStatement(bubpPriceQuery.toString())
    log.debug(" pBUBPPriStmt:"+bubpPriceQuery.toString())
    
    val pBUBPPriStmtOld = con.prepareStatement(bubpPriceQueryOld.toString())
    log.debug(" pBUBPPriStmtOld:"+bubpPriceQueryOld.toString())
    
    var defBUBParam = 0 
    try {
    	  /*
    	   * inserting 	data from ma_var_lief_dat to GTT table  "zb_temp_calc_bubp"
    	   */
    	  prstBUBPIns.execute()
    	  
    	  /*
    	   * Getting the default BUBP parameter 
    	   */
    	  val defRs = defBUBPParamStmt.executeQuery()
    	  
    	   while (defRs.next()) {							
		     	 defBUBParam  = defRs.getInt("bubpDefParam")
			}//end of while
    	  
           log.debug("defBUBParam:"+defBUBParam)
          hmStkOrdInf.foreach(liEle => {
            liEle._2.foreach( eleArt => {
        	  	eleArt.suppEntities.foreach(suppEnt => {
		  		  					eleArt.dcEntities.foreach(dcEnty => { 
		  		  						dcEnty.delDayEntities.foreach(delDayEnty => {
  						   		          delDayEnty.ordEntities.foreach(ordEntty => {
  						   		          if(ordEntty.suppNr == suppEnt.suppNr ) {
                                 
  						   		            val defBUBPDate = if (defBUBParam == 1 ) ordEntty.delDay
                                else ordEntty.ordDay
                    if (RootApp.considerMRP) {
                      /** set VK gebi nr for the article to fetch store specific  BUBP, MRP & VAT values*/
                      val artDcStInfoMap = RootApp.proxyMD.getArtDCStoreInfoMap(defBUBPDate)
                      val artDcStResultMap = artDcStInfoMap.filter(ele => (ele.projStatus.equalsIgnoreCase("IWO") && ele.bkCode <= 2
                        && (defBUBPDate.compareTo(ele.fromDt) >= 0 && defBUBPDate.compareTo(ele.toDt) <= 0))).groupBy(_.avg)
                      log.info("In-memory article dc store relation artDcStResultMap size :" + artDcStResultMap.size)
                      liEle._2.foreach(ele => {
                        artDcStResultMap.contains(ele.avg) match {
                          case true => ele.vkGebiNr = artDcStResultMap(ele.avg).head.vkBdlNr
                          case false =>
                            val vkGebiNr = new MRPUtils().getVkGebiNr(ele.artNr, ele.varNr, ele.gebiNr, defBUBPDate, con)
                            ele.vkGebiNr = if (vkGebiNr != 0) vkGebiNr else ele.gebiNr
                        }
                      })
                      val dcHierlfd = getDcHierlfd(dcEnty.dcSuppNr, con)
                      val bubp = new MRPUtils().getBUBP(eleArt, suppEnt.suppNr, dcHierlfd, defBUBPDate, con)
                      ordEntty.bubp_=(bubp)
                      suppEnt.setSupBubp_=(bubp) //UFM-457
                      suppEnt.setOldSupBubp_=(suppEnt.getSupBubp) //UFM-457

                    } else {      
                                          
  						   		             /*
  						   		             * Get the bubp price for the given article ,var,suppNr and date
  						   		             */  						   		            
		  		  							 var bewBubpPrice = getBUBPPrice (eleArt.artNr,eleArt.varNr,suppEnt.suppNr,ordEntty.ordDay,ordEntty.delDay ,defBUBPDate,con,pBUBPPriStmt)
		  		  							 
                           //IM22396514-fix
                           if(bewBubpPrice == 0 || bewBubpPrice == null){
                             bewBubpPrice = getBUBPPriceOld (eleArt.artNr,eleArt.varNr,suppEnt.suppNr,ordEntty.delDay,con,pBUBPPriStmtOld)
                           }
                           
                           ordEntty.bubp_= (bewBubpPrice)
                           suppEnt.setSupBubp_=(bewBubpPrice) //UFM-457
                           suppEnt.setOldSupBubp_=(suppEnt.getSupBubp) //UFM-457
                                    }
  						   		          }// end of  if of supplierNr comparision 
							   		    })// end of ordEntities
  		  							}) // end of delDayEntities
									
  		  						})// end of dcEntities
							
							})// end of suppEntities	
            	 })// end of article    	  
        	 })// end of HM
        	  
        	 if (defRs != null ) defRs.close()
        	 
    }catch {
			case sqlE:SQLException => { 
				log.error("setBUBP failed:" ,sqlE)
				con.rollback()
				//throw sqlE
			}
			case e:Exception => {
				log.error("setBUBP  failed:" ,e)
				//throw e
			}
		} finally {

			if (pBUBPPriStmt     != null) pBUBPPriStmt.close()
			if (prstBUBPIns      != null) prstBUBPIns.close()
			if (defBUBPParamStmt != null) defBUBPParamStmt.close()
		}//end of try
  
  }//end of setBUBP
  
  
 /*
  * update the on order quantity 
  */
   def updOnOrdqty(hmStkOrdInf: HashMap[ArtVarGeb, ListBuffer[StkOrdArticleEntity]],con: Connection)= {
    val pStmt = con.prepareStatement(onOrdersQtyQuery.toString())
    
    log.debug(" onOrdersQtyQuery:"+onOrdersQtyQuery.toString())
    try {
          hmStkOrdInf.foreach(liEle => {
            liEle._2.foreach( eleArt => {
        	  eleArt.dcEntities.toList.foreach( eleDC => {
		    	 /*
		    	  * Getting  the on order quantity to the DC and article 
		    	  */
         		  val liOnOrdQty = getOnOrderQty(eleArt.artNr,eleArt.varNr,eleArt.gebiNr,eleDC.dcSuppNr,eleArt.projektId,con,pStmt)
         		  var onOrdQty1 = 0f; var onOrdQty3 = 0f;
	  			  if(liOnOrdQty.size >= 2) { onOrdQty1 = liOnOrdQty(0); onOrdQty3  = liOnOrdQty(1) }
        		  eleDC.onOrdQty1 = onOrdQty1
        		  eleDC.onOrdQty3 = onOrdQty3
			 
        	  }) //end of DC
          })// end of article
          })// end of HM
    }catch {
			case sqlE:SQLException => { 
				log.error("updOnOrdqty for a given filter criteria is failed:" ,sqlE)
				//throw sqlE
			}
			case e:Exception => {
				log.error("updOnOrdqty for a given filter criteria is failed:" ,e)
				//throw e
			}
		} finally {
			if (pStmt != null) pStmt.close()
		}//end of try
  
  }//end of updOnOrdqty
  
  /*
  * set the on Available quantity 
  */
  def setAvailableQty(hmStkOrdInf: HashMap[ArtVarGeb, ListBuffer[StkOrdArticleEntity]],params: StkOrdSelectedFilterEntity ,con: Connection)= {
    
  //  var hmResult = new HashMap[ArtVarGeb,ListBuffer[StkOrdArticleEntity]]
	  log.info(s"${RootAppConstants.TRANS_BEGIN} StockOrder setAvailableQty Database call  process started.")
    var  Query = availableQtyQuery.toString()  //+ params.getAvailableQtyWhereClause
    val pStmt = con.prepareStatement(Query)
    var availStkCriteria = ""
    var dcLB = new ListBuffer[StkOrdDCEntity]() 
    val prstTempIns      = con.prepareStatement(availQtyInsQuery.toString() )
    log.debug("availQtyQuery:" + availQtyInsQuery.toString()  )
    log.info(s"${RootAppConstants.TRANS_END} StockOrder setAvailableQty Database call  process ended.")
    try {
      
		 /*
		  * insert available quantity  info   into temp table "zb_temp_availqty" from zb_bestellung,zb_lief_bestellung tables
		  */
   		  log.debug("Start  availQtyInsQuery...Call=>"+System.currentTimeMillis())  			
   		  prstTempIns.execute()		  	
		  log.debug("End  availQtyInsQuery...  Call=>"+System.currentTimeMillis())
      
		  log.debug(" availableQtyQuery:"+Query)	
          hmStkOrdInf.foreach(liEle => {
            liEle._2.foreach( eleArt => {
        	  eleArt.dcEntities.toList.foreach( eleDC => {

        	      /*
		    	  * Getting  the available quantity per article in the DC 
		    	  */
        		  val availQty = getAvailableQty(eleArt.artNr,eleArt.varNr,eleArt.gebiNr,eleDC.dcSuppNr,eleArt.projektId,con,pStmt)
        		  
        		  
        		  availStkCriteria = if(params.remStkCriteria != null && !(params.remStkCriteria.trim().equals("")))  params.remStkCriteria.trim() else ""
        		  
        		    /*
        		     * Check the given remStkCriteria in filter criteria.
        		     */
       availStkCriteria match {
	        		 
              case "=0" => if (availQty == 0) {
                eleDC.remQty = availQty
                dcLB.append(eleDC)
                log.debug("match found for =0 ")
              }
              case ">0" => if (availQty > 0) {
                eleDC.remQty = availQty
                dcLB.append(eleDC)
                log.debug("match found for >0 ")
              }
              case ">=0" => if (availQty >= 0) {
                eleDC.remQty = availQty
                dcLB.append(eleDC)
                log.debug("match found for >=0 ")
              }
              case "<0" => if (availQty < 0) {
                eleDC.remQty = availQty
                dcLB.append(eleDC)
                log.debug("match found for <0 ")
              }
              case "<=0" => if (availQty <= 0) {
                eleDC.remQty = availQty
                dcLB.append(eleDC)
                log.debug("match found for <=0 ")
              }
              case _ => {
                eleDC.remQty = availQty
                dcLB.append(eleDC)
              }
		  
       }// end of match
          		  
      		       }) //end of DC
      		       
      		       /*
      		        * prepare new hash map with the condition match in abvoe logic.
      		        */
      		       
      		if(dcLB.isEmpty) hmStkOrdInf -=eleArt.avg
          else {
            eleArt.dcEntities.clear()
            eleArt.dcEntities.appendAll(dcLB)
            //hmResult += (eleArt._1 ->eleArt._2)
            dcLB.clear()
          }
      		       
          })// end of article
          })// end of HM
    }catch {
			case sqlE:SQLException => { 
				log.error("setAvailableQty for a given filter criteria is failed:" ,sqlE)
				con.rollback()
				//throw sqlE
			}
			case e:Exception => {
				log.error("setAvailableQty for a given filter criteria is failed:" ,e)
				//throw e
			}
		} finally {
			if (pStmt != null) pStmt.close()
			if (prstTempIns != null) prstTempIns.close()
		}//end of try
    //hmResult
  }//end of setAvailableQty
  
  /**
   * To get the available quantity  for the  DC and article
   */ 	
	def getAvailableQty( artNo: Int, varNo: Int, bundleNo: Int,dcNo:Int,projectId:Long,  con: Connection, pStmt: PreparedStatement): Float = {		
		 var availQty = 0f
		 var rs: java.sql.ResultSet = null
	  try {
			pStmt.setInt(1, artNo)
			pStmt.setInt(2, varNo)
			pStmt.setInt(3, bundleNo)
			pStmt.setInt(4, dcNo)
			pStmt.setLong(5, projectId)
			rs = pStmt.executeQuery()	
			while (rs.next()) {							
			     	availQty       = rs.getFloat("availQty")	
			}//end of while
		} catch {
			case e: Exception => log.error("" ,e)
		} finally {
		  if (rs != null) rs.close()
		  
		}
		
		availQty
	}//end of getAvailableQty		
  
  /**
   * To get the available quantity  for the  DC and article
   */ 	
	def getAvailableQtyOld( artNo: Int, varNo: Int, bundleNo: Int,dcNo:Int,  con: Connection, pStmt: PreparedStatement): Float = {		
		 var availQty = 0f
		 var ordQty   = 0f
		 var phyQty   = 0f
		 var distQty  = 0f		 
		 var rs: java.sql.ResultSet = null
	  try {
			pStmt.setInt(1, artNo)
			pStmt.setInt(2, varNo)
			pStmt.setInt(3, bundleNo)
			pStmt.setInt(4, dcNo)
			rs = pStmt.executeQuery()	
			while (rs.next()) {							
			     	ordQty       = rs.getFloat("OrdQty")   //BESTELL_MENGE
			     	phyQty       = rs.getFloat("PhyQty")   //LIEFER_MENGE	 
			     	if(rs.wasNull()) phyQty = Float.NaN
			     	distQty      = rs.getFloat("distQty") //VERTEILTE_MENGE
			     	availQty += getDcRemQty(ordQty,phyQty,distQty)
			}//end of while
		} catch {
			case e: Exception => log.error("" ,e)
		} finally {
		  if (rs != null) rs.close()
		}
		availQty
	}//end of getAvailableQty		

  /**
   * To get the remaining quantity 
   */ 	
	def getDcRemQty(ordQty: Float ,phyQty: Float,distQty: Float): Float = {
	  var remQty = 0f	
	  phyQty.isNaN() match {
				case true => { remQty += (ordQty - distQty) }
				case _    => { 
					if(phyQty == 0)	{
						remQty += 0f	        
				  } else {
				  	remQty += (phyQty - distQty)
				  }
				}
			}
		log.debug("In getDcRemQty: "+remQty)  
		remQty
	}//end of getDcRemQty	 	
	
   /*
    * set supplier  MOQ and FACTOR for each  article 
	*/
     def setSuppMOQAndFactor(hmStkOrdInf: HashMap[ArtVarGeb, ListBuffer[StkOrdArticleEntity]],con: Connection)= {
     var pstmtt = con.prepareStatement(artSupMOQQuery)
		 var pStmt = con.prepareStatement(artSuppMOQFactorQuery)
		 log.debug("artSuppMOQFactorQuery:"+artSuppMOQFactorQuery)
		 var rs: java.sql.ResultSet = null
		 var resultSet:java.sql.ResultSet = null
		 try{
			 hmStkOrdInf.foreach(liEle => {
				liEle._2.foreach( eleArt=> {  eleArt.suppEntities.toList.foreach( eleSupp => {

					 	/* set the input values */
						pStmt.setInt(1, eleArt.artNr)
						pStmt.setInt(2, eleArt.varNr)
						pStmt.setInt(3, eleArt.gebiNr)
						pStmt.setInt(4, eleSupp.suppNr)
				 		pstmtt.setInt(1, eleArt.artNr)
						pstmtt.setInt(2, eleArt.varNr)
						pstmtt.setInt(3, eleArt.gebiNr)
						pstmtt.setInt(4, eleSupp.suppNr)
				 		resultSet = pstmtt.executeQuery()
						rs = pStmt.executeQuery()	
						var moq = 1f; var suppFactor = false;
						
						  if(resultSet.next())
						  {
						    eleSupp.isFromLocalSupMoq = true
						    moq = resultSet.getFloat("moq")
						    if(rs.next()){ 
						      suppFactor  = if(rs.getInt("isMultiple") == 0) false else true}
						  }else if(rs.next()){
						    moq 		= rs.getFloat("moq")
							  suppFactor  = if(rs.getInt("isMultiple") == 0) false else true}	
							eleSupp.moq 	   = moq
							eleSupp.isMultiple = suppFactor
				 
				 }) //end of suppEntities
				})// end of article
			 })	// end of list of arttcle
			 pStmt = con.prepareStatement(artSuppPalFactorQuery)
			 hmStkOrdInf.foreach(liEle => {
				liEle._2.foreach( eleArt=> {  eleArt.suppEntities.toList.foreach( eleSupp => {
						val avg = new ArtVarGeb(eleArt.artNr,eleArt.varNr, eleArt.gebiNr)
						val supNr=eleSupp.suppNr.toString
						//val service = palFactorService
						val pal = palFactorService.getPalFactor(avg,  eleSupp.suppNr.toString)
						eleSupp.palFactor = pal
				 
				 }) //end of suppEntities
				})// end of article
			 })	// end of list of arttcle
		    }catch {
		    	case sqlE:SQLException => { 
				log.error("setSuppMOQAndFactor()  failed:" ,sqlE)
				//throw sqlE
		    	}
		    	case e:Exception => {
		 		log.error("setSuppMOQAndFactor()  failed:" ,e)
				//throw e
		    	}
	     	} finally {
	     	  if (pstmtt != null) pstmtt.close()
	     		if (pStmt != null) pStmt.close()
	     		 if (rs != null) rs.close()
	     		 if(resultSet != null) resultSet.close()
	     	}//end of finally
   } // end of setSuppMOQAndFactor
  
	 /*
	 * Update MOQ and FACTOR for the DC and article
	 */
   def updMOQAndFactor(hmStkOrdInf: HashMap[ArtVarGeb, ListBuffer[StkOrdArticleEntity]],con: Connection)= {

		 val pStmt = con.prepareStatement(hierLfdAndSaleLineNrQry.toString())
		 try{
		   
			 /*
			  * Get the hier lfd and salesLineNr  from rt_vl2 and  zb_vl which is active
			  */
			 val lisalesHierLfd = getHierLfdAndSaleLineNr(con,pStmt)
 				var lfd = 0; var salesLineNr = 0;
				if(lisalesHierLfd.size >= 2) { lfd = lisalesHierLfd(0); salesLineNr  = lisalesHierLfd(1) }
			 hmStkOrdInf.foreach(liEle => {
			   liEle._2.foreach( eleArt =>  {
				   
				 eleArt.dcEntities.toList.foreach( eleDC => {
				   
		       /*
		       * Getting  moq and factor for  the DC and article 
 	    	   */
		        val liMoqOrdFact = getMOQAndFactor(eleArt.artNr,eleArt.varNr,eleArt.gebiNr,eleDC.dcSuppNr,lfd,con)       
				var moq = 1f; var orderFactor = false;
				if(liMoqOrdFact.size >= 2) { moq = liMoqOrdFact(0); orderFactor  = (if(liMoqOrdFact(1) == 0f) false else true) }
				
		        eleDC.moq        = moq
		        eleDC.factor     = orderFactor
		        eleDC.hierLfd    =lfd
		        eleDC.salesLineNr= salesLineNr
 			  }) //end of DC
 			 })// end of article
 			 })// end of HM
		    }catch {
		    	case sqlE:SQLException => { 
				log.error("updMOQAndFactor for a given filter criteria is failed:" ,sqlE)
				//throw sqlE
		    	}
		    	case e:Exception => {
		 		log.error("updMOQAndFactor for a given filter criteria is failed:" ,e)
				//throw e
		    	}
	     	} finally {
	     		if (pStmt != null) pStmt.close()
	     	}//end of finally
  } // end of updMOQAndFactor
  
  /*
  * set  the SperrStatus (  blocking code )of the article and supplier combination 
  */
  def setSperrStatusOld(hmStkOrdInf: HashMap[ArtVarGeb, StkOrdArticleEntity],con: Connection)= {
    val pSperrStmt = con.prepareStatement(this.artSuppSperrStatusQryOld.toString())
    log.debug(" pSperrStmt:"+artSuppSperrStatusQryOld.toString())
    try {
       val rs = pSperrStmt.executeQuery()
      	while (rs.next()) {
      			var artNr          = rs.getInt("artNr")
				var varNr          = rs.getInt("varNr")
				var gebiNr    	   = rs.getInt("gebiNr")
				var suppNr         = rs.getInt("suppNr")
				var sperrStatus    = rs.getInt("sperrStatus")
				var validFrom      = DateUtil.getDate(dateFormat.format(rs.getDate("validFrom")))
				var validUntil     = DateUtil.getDate(dateFormat.format(rs.getDate("validUntil")))
 	            hmStkOrdInf.foreach(eleArt => {
		        	  	eleArt._2.suppEntities.foreach(suppEnt => {
				  		  					eleArt._2.dcEntities.foreach(dcEnty => { 
				  		  						dcEnty.delDayEntities.foreach(delDayEnty => {
				  		  						  
				  		  						   delDayEnty.ordEntities.foreach(ordEntty => { 
				  		  							   	if(ordEntty.suppNr == suppEnt.suppNr ) {
						  		  						     
				  		  							   	  if (eleArt._2.artNr == artNr && eleArt._2.varNr== varNr && eleArt._2.gebiNr == gebiNr && 
				  		  							   	      suppEnt.suppNr == suppNr && 
				  		  							   	      ( ( DateUtil.getDate(dateFormat.format(delDayEnty.delDay)).after(validFrom) 
				  		  							   	          || DateUtil.isSameDay(DateUtil.getDate(dateFormat.format(delDayEnty.delDay)),validFrom ) 
				  		  							   	        )  
				  		  							   	          
				  		  							   	        && ( DateUtil.getDate(dateFormat.format(delDayEnty.delDay)).before(validUntil) ) 
				  		  							   	        	|| DateUtil.isSameDay(DateUtil.getDate(dateFormat.format(delDayEnty.delDay)),validUntil )  
				  		  							   	           ) 
				  		  							   	      )
				  		  							   	  
				  		  							   	    //val sperrStat = getSperrStatus (eleArt._2.artNr,eleArt._2.varNr,eleArt._2.gebiNr, suppEnt.suppNr,delDayEnty.delDay ,con,pSperrStmt)
						  		  							 ordEntty.sperrStat= (sperrStatus)
				  		  							 }// end of  if of supplierNr comparision
				  		  						 })// end of ordEntities
		  						   		        	
		  		  							}) // end of delDayEntities
											
		  		  						})// end of dcEntities
									
									})// end of suppEntities	
		        	  
		        	 })// end of article
      	 } 	 // end of while 
       if (rs != null) rs.close()
    }catch {
			case sqlE:SQLException => { 
				log.error("setSperrStatus failed:" ,sqlE)
				//throw sqlE
			}
			case e:Exception => {
				log.error("setSperrStatus  failed:" ,e)
				//throw e
			}
		} finally {
			if (pSperrStmt != null) pSperrStmt.close()
		}//end of try
  
  }//end of setSperrStatusOld
    
  /*
  * set  the SperrStatus (  blocking code )of the article and supplier combination 
  */
 def setSperrStatus(hmStkOrdInf: HashMap[ArtVarGeb, ListBuffer[StkOrdArticleEntity]],con: Connection)= {
    val pSperrStmt = con.prepareStatement(this.artSuppSperrStatusQry.toString())
    log.debug(" pSperrStmt:"+artSuppSperrStatusQry.toString())
//       log.debug(" call getartSperrState(?,?,?,?,?,?):")
//    var stmt: CallableStatement = con.prepareCall("{call getartSperrState(?,?,?,?,?,?)}")
    try {
    	 /*
    	  * setting the sperr stat for the article and supplier combination	
    	  */
          hmStkOrdInf.foreach(liEle => { 
           liEle._2.foreach( eleArt =>  { 
            
        	  	eleArt.suppEntities.foreach(suppEnt => {
		  		  					eleArt.dcEntities.foreach(dcEnty => { 
		  		  						dcEnty.delDayEntities.foreach(delDayEnty => {
		  		  						  
		  		  						   delDayEnty.ordEntities.foreach(ordEntty => { 
		  		  							   	if(ordEntty.suppNr == suppEnt.suppNr ) {
				  		  						     val sperrStat = getSperrStatus (eleArt.artNr,eleArt.varNr,eleArt.gebiNr, suppEnt.suppNr,delDayEnty.delDay ,con,pSperrStmt)
//		  		  							   		 val sperrStat = getSperrStatusWithCallable (eleArt._2.artNr,eleArt._2.varNr,eleArt._2.gebiNr, suppEnt.suppNr,delDayEnty.delDay ,con,stmt)		  		  							   	  
				  		  							 ordEntty.sperrStat= (sperrStat)
		  		  							 }// end of  if of supplierNr comparision
		  		  						 })// end of ordEntities
  		  							}) // end of delDayEntities
  		  						})// end of dcEntities
							})// end of suppEntities	
        	  
	    	  /*
   	    	   * For the given range of deliver day , the blocking code of the supplier and article combination is not equal to 0 
	    	   * then remove the supplier    	
	    	   */
				val abSuppExists = new ArrayBuffer[StkOrdSupplierEntity]
        	  	val abSuppNr = new ArrayBuffer[Int]
        	  	val abOrdExists = new ArrayBuffer[StkOrdOrderEntity]
        	  	eleArt.suppEntities.foreach(suppEnt => {
        	  						var blnIsExists = false 
		  		  					eleArt.dcEntities.foreach(dcEnty => { 
		  		  					  
		  		  						dcEnty.delDayEntities.foreach(delDayEnty => {
		  		  						  
		  		  						   delDayEnty.ordEntities.foreach(ordEntty => { 
		  		  							   	if(ordEntty.suppNr == suppEnt.suppNr ) {
		  		  							   		if ( ordEntty.sperrStat == 0 )  {
		  		  							   		  blnIsExists = true
		  		  							   		  abSuppNr.append(suppEnt.suppNr)
		  		  							   		}
		  		  							  }// end of  if of supplierNr comparision
		  		  						 })// end of ordEntities
  		  							}) // end of delDayEntities
  		  						})// end of dcEntities
  		  						if (blnIsExists)	  abSuppExists.append(suppEnt)
							})// end of suppEntities	

							
			    /*
			     * Remove the supplier entity from the article supplier List				
 			     */
				eleArt.suppEntities.clear()
				eleArt.suppEntities.appendAll(abSuppExists)
  				abSuppExists.clear()		
  			
  				  
  			   /*
  				* Remove orders  corresponding to the above removed supplier 
  				*/
  				eleArt.dcEntities.foreach(dcEnty => { 
		  		  						dcEnty.delDayEntities.foreach(delDayEnty => {
		  		  						  
		  		  						   delDayEnty.ordEntities.foreach(ordEntty => { 
		  		  							   	if(abSuppNr.contains(ordEntty.suppNr)  ) {
		  		  							   	   abOrdExists.append(ordEntty)
		  		  							   		
		  		  							  }// end of  if of supplierNr comparision
		  		  						 })// end of ordEntities
  						   		        	
		  		  						 	  delDayEnty.ordEntities.clear()
		  		  							  delDayEnty.ordEntities.appendAll(abOrdExists)
		  		  							  abOrdExists.clear()
		  		  						 
  		  							}) // end of delDayEntities
  		  						})// end of dcEntities  				  
  		  		abOrdExists.clear()
  		  		abSuppNr.clear()
  		  		
  		  		/*
  		  		 * Remove article if suppliers are not exists
  		  		 */
  		  		if ( eleArt.suppEntities.isEmpty ) hmStkOrdInf.remove(liEle._1)
  		  		
  		  })// end of article list 		
       })// end of HM
  		  		
        	 
        	 
        	 
    }catch {
			case sqlE:SQLException => { 
				log.error("setSperrStatus failed:" ,sqlE)
				//throw sqlE
			}
			case e:Exception => {
				log.error("setSperrStatus  failed:" ,e)
				//throw e
			}
		} finally {
			if (pSperrStmt != null) pSperrStmt.close()
//			if (stmt != null) stmt.close()
		}//end of try
  
  }//end of setSperrStatus
  
   /**
   * To get the SperrStatus (  blocking code )of the supplier 
   */ 	
	def getSperrStatusWithCallable( artNr:Int,varNr:Int, gebiNr: Int ,suppNr: Int, delDay: Date,  con: Connection, stmt: CallableStatement): Int = {		
		 var sperrStatus = -1
		 var rs: java.sql.ResultSet = null
	  try {
		  	stmt.setInt(1, artNr)
		  	stmt.setInt(2, varNr)
		  	stmt.setInt(3, gebiNr)	
			stmt.setInt(4, suppNr)
			stmt.setDate(5, DateUtil.toSqlDate(delDay))
			/* Register the output values */
			stmt.registerOutParameter(6, java.sql.Types.INTEGER)
			
 	 		/* Execute the procedure call */
			stmt.execute();
			sperrStatus = stmt.getInt(6)
		} catch {
			case e: Exception => log.error("" ,e)
		} finally {
		  if (rs != null) rs.close()
		  
		}
		sperrStatus
	}//end of getSperrStatus	  
    
   /**
   * To get the SperrStatus (  blocking code )of the supplier 
   */ 	
	def getSperrStatus( artNr:Int,varNr:Int, gebiNr: Int ,suppNr: Int, delDay: Date,  con: Connection, pStmt: PreparedStatement): Int = {		
		 var sperrStatus = -1
		 var rs: java.sql.ResultSet = null
	  try {
		  	pStmt.setInt(1, artNr)
		  	pStmt.setInt(2, varNr)
		  	pStmt.setInt(3, gebiNr)	
			pStmt.setInt(4, suppNr)
			pStmt.setDate(5, DateUtil.toSqlDate(delDay))
 	 	    rs = pStmt.executeQuery()	
			while (rs.next()) {							
		     	sperrStatus       = rs.getInt("sperrStatus")	
			}//end of while
		} catch {
			case e: Exception => log.error("" ,e)
		} finally {
		  if (rs != null) rs.close()
		  
		}
		sperrStatus
	}//end of getSperrStatus	  
    

	/* The method will update the hash map 'hmStkOrdArtEntities'
 	* with dc list for each stock order artikel entity
 	*/
   def addArtDCList(params: StkOrdSelectedFilterEntity,hmStkOrdInf: HashMap[ArtVarGeb, ListBuffer[StkOrdArticleEntity]])= {
     
	  val dcMD = RootApp.proxyMD.getDCInfoMap()
	   var dcName = ""
	  if(params.dcNr !=null && params.dcNr != ""){
	    val dcArry: Array[String] = if (params.dcNr.contains(','))params.dcNr.split(',')
	  				   else  Array("")	
	  	if(params.dcNr.contains(',')){
		     for ( x <- dcArry ) {
	    	 	  hmStkOrdInf.foreach(liEle =>  {
	    	 	    liEle._2.foreach( ele => {
	    	 	  /* This will return the dc name from dcMD */ 
	    	 	  if ( dcMD.get(x.trim().toInt).get.dcName!= null && !(dcMD.get(x.trim().toInt).get.dcName.equals(""))) {   
	    	 		   dcName = dcMD.get(x.trim().toInt).get.dcName  
	    	 	  }
	    	 	  
	    	 	  /* Create new DC Entity */
	    	 	  var stkOrdDCEntity = new StkOrdDCEntity(x.trim().toInt,dcName,0f,0.0f,0.0f,0.0f,false)  
	    	 	  /* Append the DC Entity to the Artikel entity*/
	    	 	  ele.dcEntities.append(stkOrdDCEntity)
			     }) // end of liEle._2.foreach
	    	 	})  // end of hmStkOrdInf.foreach		         
		      }// end of for 
	  	} else {
	  		hmStkOrdInf.foreach(liEle =>  {
	  		  
	  		   liEle._2.foreach( ele => {
	  			  /* This will return the dc name from dcMD */ 
	  			  if (dcMD.get(params.dcNr.trim().toInt).get.dcName!= null && !(dcMD.get(params.dcNr.trim().toInt).get.dcName.equals(""))) {
	  				  	 dcName = dcMD.get(params.dcNr.trim().toInt).get.dcName  
	  			  } 	
	    	 	  /* Create new DC Entity */
	    	 	  var stkOrdDCEntity = new StkOrdDCEntity(params.dcNr.toInt,dcName,0f,0.0f,0.0f,0.0f,false) 
	    	 	  /* Append the DC Entity to the Artikel entity*/
	    	 	  ele.dcEntities.append(stkOrdDCEntity)
	    	 	  /* Add to the map */
			      
			   }) // end of liEle._2.foreach   
	  		})
	  	}
	  
	} else{
  		  /*If the DC list is not given in the filter criteria
  		   * read the dc information from the cache DC MD object 
  		   */
  		  dcMD.foreach(eleDC => {
  			  var stkOrdDCEntity = new StkOrdDCEntity(eleDC._2.dcNr.toInt,eleDC._2.dcName,0f,0.0f,0.0f,0.0f,false)
  			//hmStkOrdInf.foreach(eleArt=>eleArt._2.dcEntities.append(stkOrdDCEntity))  
  		    
		      hmStkOrdInf.foreach(liEle => {
		        liEle._2.foreach( ele => {
		                ele.dcEntities.append(stkOrdDCEntity)  
  		  })
		      })  			
		}) // end of  dcMD.foreach
	}  
   }//end of addArtDCList
   
    /*set  the article and dc SperrStatus (  blocking code ) */
  def setArtDCSperrStatus(hmStkOrdInf: HashMap[ArtVarGeb, ListBuffer[StkOrdArticleEntity]], con: Connection) = {
    var pstm:PreparedStatement = null
    try {
     pstm = con.prepareStatement(this.query4ArtDCSperrStatus.toString()) 
    log.debug(" query4ArtDCSperrStatus:" + query4ArtDCSperrStatus.toString())
      /* setting the   sperr stat for the article and dc  combination */
      hmStkOrdInf.foreach(liEle => {
        liEle._2.foreach(eleArt => {
          eleArt.suppEntities.foreach(suppEnt => {
            eleArt.dcEntities.foreach(dcEnty => {
              dcEnty.delDayEntities.foreach(delDayEnty => {
            	  	//QC22625
                    val blnBlockingCode = getArtDcSperrStatus(eleArt.artNr, eleArt.varNr, eleArt.gebiNr, dcEnty.dcSuppNr,delDayEnty.delDay, pstm)
                     delDayEnty.ordEntities.foreach(_.dcSperrStatus_=(blnBlockingCode))		
              }) // end of delDayEntities
            }) // end of dcEntities
          }) // end of suppEntities	
        }) // end of article list 		
      }) // end of HM

    } catch {
      case sqlE: SQLException => {
        log.error("setArtDCSperrStatus failed:" ,sqlE)
      }
      case e: Exception => {
        log.error("setArtDCSperrStatus  failed:" ,e)
      }
    } finally {
      if (pstm != null) pstm.close()
    } //end of try

  } //end of setArtDCSperrStatus
  
   /* To get the SperrStatus (  blocking code )of the article and dc combination  i.e. if dc sperr status is true then disable the component  */
  def getArtDcSperrStatus(artNr: Int, varNr: Int, gebiNr: Int, dcNr: Int, delDay: Date, pStmt: PreparedStatement): Boolean = {
    var rs: java.sql.ResultSet = null
    val grLevelId = 0
      var blnSLRecFound: Boolean = false
    try {
      pStmt.setInt(1, artNr)
      pStmt.setInt(2, dcNr)
      pStmt.setInt(3, RootApp.vl_HierLfd)
      pStmt.setDate(4, DateUtil.toSqlDate(delDay))

          rs = pStmt.executeQuery()
      while (rs.next()) blnSLRecFound = true
      /*This is special check that if the delivery day is today and record is not found  then check for the next day validity to order the article
       * because in MMS article may be  valid from next day  
       *   */
      (DateUtil.isCurrentDate(delDay) && !blnSLRecFound) match  {
        case true => { pStmt.setDate(4, DateUtil.toSqlDate(DateUtil.getNextDayDate(delDay)))
        rs = pStmt.executeQuery()
        while (rs.next()) blnSLRecFound = true
        }
        case _ => /*nothing to do */
      } // end of match 
      
    } catch {
      case e: Exception => log.error(" getArtDcSperrStatus() " ,e)
    } finally {
      if (rs != null) rs.close()
    }
    blnSLRecFound
  } //end of getArtDcSperrStatus	
   
   
	  /* 
	   *  Prepare stock order article entities
	   */
  def getStkOrdArtEntities (params: StkOrdSelectedFilterEntity, artMD: HashMap[ArtVarGeb, ListBuffer[ArticleInfoEntity]]): HashMap[ArtVarGeb,ListBuffer[StkOrdArticleEntity]] = {
      var hmSOArtResult = new HashMap[ArtVarGeb, ListBuffer[StkOrdArticleEntity]]
	  artMD.foreach(liEle => {
	        val lb = new ListBuffer[StkOrdArticleEntity]
	        liEle._2.foreach( ele =>  {	
	    var artEntity = new StkOrdArticleEntity(ele.artno
	    		 				  ,ele.varno
	    		 				  ,ele.gbno
	    		 				  ,ele.sgNr
	    		 				  ,ele.subSysNr
           				 		  ,ele.merchandiseGroup
	    		 				  ,ele.cntBundle
	    		 				  ,ele.articleDescription
	    		 				  ,ele.sortText
								  ,if(getsortFullText(ele.artno,ele.varno)!=null) getsortFullText(ele.artno,ele.varno) else ""
	    		 				  ,ele.sizeText
	    		 				  ,if( ele.kgpiece ==1) true else false			
	    		 				  ,ele.projId
	    		 				  ,params.assrtName //may not required --@todo
	    		 				  ,ele.projektartikelId
	    		 				  ,Some(ele.fromDate)
	    		 				  ,Some(ele.toDate)	    		 				  
	    		 				  ) 
	    lb.append(artEntity)  
		})
	        	hmSOArtResult += (liEle._1 -> lb) // add to the map
	      })	   
	   hmSOArtResult
	}//end of getFilterArticleInfo

    /* 
     * Preparation of filtered artikels 
     */
    def getFilterArticleInfo (params: StkOrdSelectedFilterEntity, artMD: scala.collection.immutable.HashMap[ArtVarGeb, List[ArticleInfoEntity]]): HashMap[ArtVarGeb,ListBuffer[ArticleInfoEntity]] = {
		 var hmResult = new HashMap[ArtVarGeb, ListBuffer[ArticleInfoEntity]]
    
	    /*
	     * Filtered artikels based on the puar.Assuming PUAR always mandatory
	     */    
	    hmResult = getPuarArtikels(params.puar,artMD)
   
	    /*
	     * Filtered artikels based on the  projektID
	     */
	    if(params.projektID != 0 && !params.projektID.equals("")){
	      hmResult = getArtBsdOnPrjIdSearch(params.projektID,hmResult) // pass hmResult as parameter
	    }
    
	    /*
		* Filtered artikels based on the  article NUmber
	    */
	    if(params.artNr != null && !params.artNr.equals("")){
	      hmResult = getArtBsdOnArtNoSearch(UFMUtils.doSplit(params.artNr),hmResult) // pass hmResult as parameter
	    }
    
	    /*
	     *Filtered article based on the  artDesc 
	     * 
	     */
	    if(params.artDesc != null && !params.artDesc.equals("")){
	      hmResult = getArtBsdOnArtDescSearch(params.artDesc,hmResult) // pass hmResult as parameter
	    }
  	   if(params.merGroupId != null && !params.merGroupId.equals("")){
        hmResult = ArtBasedMerchGroupSearch(params.merGroupId,hmResult) // pass hmResult as parameter
      }
	    /*
	     * Filtered artikels based on the  sgNo 
	     */
	    if(params.sgNr != null && !params.sgNr.equals("")){
	      hmResult = getArtBsdOnsgNoSearch(UFMUtils.doSplit(params.sgNr),hmResult) // pass hmResult as parameter
	    }


	    /*
	     * Filtered artikels based on the  subSysNr 
	     * 
	     */
	    if(params.subSysNr != null && !params.subSysNr.equals("")){
	      hmResult = getArtBsdOnsubSysNrSearch(UFMUtils.doSplit(params.subSysNr),hmResult) // pass hmResult as parameter
	    }	    
	    
      hmResult
  	}//end of getFilterArticleInfo
  
   /* 
	* Get the valid articles based on subSysNr, search from MD
	*/
	def getArtBsdOnsubSysNrSearch(subSysNr: String, artMD: HashMap[ArtVarGeb, ListBuffer[ArticleInfoEntity]]): HashMap[ArtVarGeb, ListBuffer[ArticleInfoEntity]] = {
	  var hmResult = new HashMap[ArtVarGeb, ListBuffer[ArticleInfoEntity]]
	  if(subSysNr !=null && subSysNr.trim() != ""){
	    val arrsubSysNr: Array[String] = if (subSysNr.contains(','))subSysNr.split(',')
	  				   else  Array("")	
	  	if(subSysNr.contains(',')){
		     for ( x <- arrsubSysNr ) {
		         if(checkIfNumber(x)) {
					artMD.foreach(liEle => {
				        val lb = new ListBuffer[ArticleInfoEntity]
				        liEle._2.foreach( ele => if(ele.subSysNr == x.toInt) {
				        		lb.append(ele)          
				        })
				        	if (lb.size>0) hmResult += (liEle._1 -> lb) // add to the map
			     })		 
			     
			     
		        }
		      }
	  	}else {
	  	    if(checkIfNumber(subSysNr)) {

				artMD.foreach(liEle => {
			        val lb = new ListBuffer[ArticleInfoEntity]
			        liEle._2.foreach( ele => if(ele.subSysNr == subSysNr.toInt) {
			        		lb.append(ele)          
		   })
			        	if (lb.size>0) hmResult += (liEle._1 -> lb) // add to the map
			      })			     
	  	  }
	  	}
	  }
	  //log.debug("filtered list size:  "+hmResult.size)
	  hmResult
	}//end of getArtBsdOnsubSysNrSearch		
   /* 
	* Get the valid articles based on puar, search from MD
	*/
	def getPuarArtikels(puar: Int,artMD: scala.collection.immutable.HashMap[ArtVarGeb, List[ArticleInfoEntity]]): HashMap[ArtVarGeb, ListBuffer[ArticleInfoEntity]] = {
	  var hmResult = new HashMap[ArtVarGeb, ListBuffer[ArticleInfoEntity]]	
	      artMD.foreach(liEle => {
	        val lb = new ListBuffer[ArticleInfoEntity]
	        liEle._2.foreach( ele => if(ele.eksg == puar) {
	        		lb.append(ele)          
	   })
	        	if (lb.size>0) hmResult += (liEle._1 -> lb) // add to the map
	      })
	  hmResult
	}//end of getPuarArtikels

   /* 
	* Get the valid articles based on project id, search from MD
	*/
	def getArtBsdOnPrjIdSearch(projectID: Int, artMD: HashMap[ArtVarGeb, ListBuffer[ArticleInfoEntity]]): HashMap[ArtVarGeb, ListBuffer[ArticleInfoEntity]] = {
	  var hmResult = new HashMap[ArtVarGeb, ListBuffer[ArticleInfoEntity]]	
		artMD.foreach(liEle => {
	        val lb = new ListBuffer[ArticleInfoEntity]
	        liEle._2.foreach( ele => if(ele.projId == projectID) {
	        		lb.append(ele)          
	   })
	        	if (lb.size>0) hmResult += (liEle._1 -> lb) // add to the map
	      })	  
	  hmResult
	}//end of getArtBsdOnPrjidSearch
	
	/* 
	 * Get the valid articles based on sgNo, search from MD
	 */
	def getArtBsdOnsgNoSearch(sgNr: String, artMD: HashMap[ArtVarGeb, ListBuffer[ArticleInfoEntity]]): HashMap[ArtVarGeb, ListBuffer[ArticleInfoEntity]] = {
	  var hmResult = new HashMap[ArtVarGeb, ListBuffer[ArticleInfoEntity]]
	  
	  
	  if(sgNr !=null && sgNr.trim() != ""){
	    val arrSg: Array[String] = if (sgNr.contains(','))sgNr.split(',')
	  				   else  Array("")	
	  	if(sgNr.contains(',')){
		     for ( x <- arrSg ) {
		       if(checkIfNumber(x)) {
					artMD.foreach(liEle => {
				        val lb = new ListBuffer[ArticleInfoEntity]
				        liEle._2.foreach( ele => if(ele.sgNr == x.toInt) {
				        		lb.append(ele)          
				        })
				        	if (lb.size>0) hmResult += (liEle._1 -> lb) // add to the map
			     })		
		       } 
		     }
	  	}else {
	  	  if(checkIfNumber(sgNr)) {
				artMD.foreach(liEle => {
			        val lb = new ListBuffer[ArticleInfoEntity]
			        liEle._2.foreach( ele => if(ele.sgNr == sgNr.toInt) {
			        		lb.append(ele)          
		   })
			        	if (lb.size>0) hmResult += (liEle._1 -> lb) // add to the map
			      })	    	 	 
	  	  } 
	  	}
	  }
	  hmResult
	}//end of getArtBsdOnsgNoSearch		
	
	
	/* 
	 * Get the valid articles based on article numbers, search from MD
	 */
	def getArtBsdOnArtNoSearch(artli: String, artMD: HashMap[ArtVarGeb, ListBuffer[ArticleInfoEntity]]): HashMap[ArtVarGeb, ListBuffer[ArticleInfoEntity]] = {
	  
	  var hmResult = new HashMap[ArtVarGeb, ListBuffer[ArticleInfoEntity]]
	  if(artli !=null && artli.trim() != ""){
	    val arrArtikel: Array[String] = if (artli.contains(','))artli.split(',')
	  				   else  Array("")	
	  	if(artli.contains(',')){
		     for ( x <- arrArtikel ) {
		         if(checkIfNumber(x)) {
					artMD.foreach(liEle => {
				        val lb = new ListBuffer[ArticleInfoEntity]
				        liEle._2.foreach( ele => if(ele.artno == x.toInt) {
				        		lb.append(ele)          
		    	  })
				        if (lb.size>0)	hmResult += (liEle._1 -> lb) // add to the map
				      })	    	 	 

		        } 
		      }
	  	}else {
	  	   if(checkIfNumber(artli)) {
	  	     
				artMD.foreach(liEle => {
			        val lb = new ListBuffer[ArticleInfoEntity]
			        liEle._2.foreach( ele => if(ele.artno == artli.toInt) {
			        		lb.append(ele)          
		   })
			        	if (lb.size>0) hmResult += (liEle._1 -> lb) // add to the map
			      })		  	     
	  	  } 
	  	}
	  }
	  //log.debug("filterrd list size:  "+hmResult.size)
	  hmResult
	}//end of getArtBsdOnArtNocSearch	
	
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
	
	/* 
	 * Get the valid articles based on artikel description, search from MD
	 */
	def getArtBsdOnArtDescSearch(artDesc: String, artMD: HashMap[ArtVarGeb, ListBuffer[ArticleInfoEntity]]): HashMap[ArtVarGeb, ListBuffer[ArticleInfoEntity]] = {
	  var hmResult = new HashMap[ArtVarGeb, ListBuffer[ArticleInfoEntity]]
	  /* Apply article description filter, on master list */
        if (artDesc !=null && artDesc.trim() != "") {
          /* Wild card search */
          if (artDesc.trim().startsWith("%") && artDesc.trim().endsWith("%")) {
            var descCriteria = artDesc
            val resDescCriteria = descCriteria.replaceAll("%", "")

			artMD.foreach(liEle => {
		        val lb = new ListBuffer[ArticleInfoEntity]
		        liEle._2.foreach( ele => if(ele.articleDescription.trim().toLowerCase.contains(resDescCriteria.trim().toLowerCase)) {
		        		lb.append(ele)          
		     })
		        	if (lb.size>0) hmResult += (liEle._1 -> lb) // add to the map
		      })	            
            
          } else if (artDesc.trim().startsWith("%")) {          	
            var descCriteria = artDesc
            val resDescCriteria = descCriteria.replaceAll("%", "")
			artMD.foreach(liEle => {
		        val lb = new ListBuffer[ArticleInfoEntity]
		        liEle._2.foreach( ele => if(ele.articleDescription.trim().toLowerCase.endsWith(resDescCriteria.trim().toLowerCase)) {
		        		lb.append(ele)          
		        })
		        	if (lb.size>0) hmResult += (liEle._1 -> lb) // add to the map
		     })            
            
            
          } else if (artDesc.trim().endsWith("%")) {          	
            var descCriteria = artDesc
            val resDescCriteria = descCriteria.replaceAll("%", "")
			artMD.foreach(liEle => {
		        val lb = new ListBuffer[ArticleInfoEntity]
		        liEle._2.foreach( ele => if(ele.articleDescription.trim().toLowerCase.startsWith(resDescCriteria.trim().toLowerCase)) {
		        		lb.append(ele)          
		        })
		        	if (lb.size>0) hmResult += (liEle._1 -> lb) // add to the map
		     })               
		     
		     
		     
          } else {
            var descCriteria = artDesc

            
			artMD.foreach(liEle => {
		        val lb = new ListBuffer[ArticleInfoEntity]
		        liEle._2.foreach( ele => if(ele.articleDescription.trim.equalsIgnoreCase(descCriteria.trim())) {
		        		lb.append(ele)          
            })
		        	if (lb.size>0) hmResult += (liEle._1 -> lb) // add to the map
		      })            
            
          }  // end of else 
        }// end of "artDesc" null check
	  

	  hmResult
	}//end of getArtBsdOnArtDescSearch	
  
  def ArtBasedMerchGroupSearch(merchGrpId: String, artMD: HashMap[ArtVarGeb, ListBuffer[ArticleInfoEntity]]): HashMap[ArtVarGeb, ListBuffer[ArticleInfoEntity]] = {
    var hmResult = new HashMap[ArtVarGeb, ListBuffer[ArticleInfoEntity]]
    /* Apply article description filter, on master list */
        if (merchGrpId !=null && merchGrpId.trim() != "") {
         
            
         if (merchGrpId.trim().endsWith("/")) {            
           
      artMD.foreach(liEle => {
            val lb = new ListBuffer[ArticleInfoEntity]
            liEle._2.foreach( ele => if(ele.merchandiseGroup.trim().toLowerCase.startsWith(merchGrpId.trim().toLowerCase)) {
                lb.append(ele)          
            })
              if (lb.size>0) hmResult += (liEle._1 -> lb) // add to the map
         })               
         
         
         
          } else {
         
            
      artMD.foreach(liEle => {
            val lb = new ListBuffer[ArticleInfoEntity]
            liEle._2.foreach( ele => if(ele.merchandiseGroup.trim.equalsIgnoreCase(merchGrpId.trim())) {
                lb.append(ele)          
            })
              if (lb.size>0) hmResult += (liEle._1 -> lb) // add to the mapbb
          })            
            
          }  // end of else 
        }// end of "artDesc" null check
    

    hmResult
  }//end of getArtBsdOnArtDescSearch    
	/**
	 * To get the list of delivery Day and order list for the article ,supplier and dc combination.
	 */
	 def addDelDayOrdList(params: StkOrdSelectedFilterEntity, hmStkOrdInf: HashMap[ArtVarGeb, ListBuffer[StkOrdArticleEntity]],con: Connection) :Unit = {
	 	   var prst:PreparedStatement = null
		try {
		  
		  /* Prepare the query by taking the selected input  */			
		   	val delDayOrdQuery = getDelDayOrdCmplQry(params, false,DelDayOrdConstantWhereClause )
			log.debug("delDayOrdQuery Query  Info:" + delDayOrdQuery)
			if(delDayOrdQuery == null || delDayOrdQuery.trim().equals(""))  log.debug("empty query :  "+delDayOrdQuery)
			
			prst = con.prepareStatement(delDayOrdQuery.toString())
			val rs = prst.executeQuery()
			var delDayLi  = new ListBuffer[String]()
			var ordLi     = new ListBuffer[Int]()
			while (rs.next()) {	

			    var tid       = rs.getInt("tid")
				//Artikel Info
				var artNr       = rs.getInt("artNr")
				var varNr       = rs.getInt("varNr")
				var gebiNr    	= rs.getInt("gebiNr")
				var subSysNr    = rs.getInt("subSysNr")
				var projektId 	= rs.getInt("projektId")
				//Order Info
				var ordNr       = rs.getLong("OrdNr")
				var ordDay      = rs.getDate("ordDay")
				var delDay      = DateUtil.getDate(dateFormat.format(rs.getDate("delDay")))
				var ordQty      = rs.getFloat("ordQty")
				var ufmPrice    = rs.getFloat("ufmPrice")
				var ordStatus   = rs.getString("ordStatus")
				
				//DC Info
				var dcSuppNr    = rs.getInt("dcSuppNr")				

				// Supplier Info
				var suppNr      = rs.getInt("suppNr")				
								
				/* 
				 * Prepare the article id, which will be used as unique key 
				 */
				var artID = new ArtVarGeb(artNr, varNr, gebiNr)
				
				if(hmStkOrdInf.contains(artID)) {	
					var liEle = hmStkOrdInf.get(artID).get
					
					liEle.foreach( artEnty => {
					  
					if(artEnty.projektId == projektId )  {
					/* This boolean is used to enable/disable the Notify/Order button */
					if(ordQty > 0)
					  {
					  artEnty.isOrderExists_=(true)
					  if(DateUtil.isHistoryDate(ordDay)) artEnty.oldOrdersOrdDatToUpdate.+=(ordNr.toString())
					  }	
						
					artEnty.dcEntities.toList.foreach(eleDC => if (eleDC.dcSuppNr == dcSuppNr){

					  if(eleDC.delDayEntities.size > 0){
					    
					     val tmpLbDelDayEntities = new ListBuffer[StkOrdDelDayEntity]
					     
					       eleDC.delDayEntities.foreach(eleDelday => {
					         if ( DateUtil.isSameDay(eleDelday.delDay,delDay) ) {
					           tmpLbDelDayEntities.append(eleDelday)
					         }
					       })
					    if(tmpLbDelDayEntities.size == 0){
					    	/* Create the delday entity here */
					    	var delDayEntity = new StkOrdDelDayEntity(delDay)
					    	/* Create new order entity */
					    	if (DateUtil.isHistoryDate(ordDay)) ordDay = DateUtil.toSqlDate(DateUtil.today)
					    	 var ordEntity = new StkOrdOrderEntity(ordNr,ordDay,delDay,ordQty,ufmPrice,ordStatus,suppNr,0f,tid)
					    	 
					    	/* Append order entity to the order list buffer of DelDay entity */
					    	 delDayEntity.ordEntities.append(ordEntity)
					    	
					    	/* Append the DelDay to DC */
					    	eleDC.delDayEntities.append(delDayEntity)
					    }//end of eleDC.delDayEntities.size > 0
					    
					    eleDC.delDayEntities.toList.foreach(eleDelDay => if(DateUtil.isSameDay(eleDelDay.delDay,delDay)){
					      if(eleDelDay.ordEntities.size > 0){
					          val tmpLbOrdEntities = eleDelDay.ordEntities.filter(_.ordNr == ordNr)
					    	  if(tmpLbOrdEntities.size == 0){ 
					    	      /* Create new order entity */
					    	    if (DateUtil.isHistoryDate(ordDay)) ordDay = DateUtil.toSqlDate(DateUtil.today)
					    		  var ordEntity = new StkOrdOrderEntity(ordNr,ordDay,delDay,ordQty,ufmPrice,ordStatus,suppNr,0f,tid)
					    		  /* Append order entity to the order list buffer of DelDay entity*/
					    		  eleDelDay.ordEntities.append(ordEntity)
					    	  }
					    	    
					      }else {
					        // May not required as we are adding the order and del day in main else block
					      }
					    })
					  }else {
					    
					    /* Create the delday entity here */
						var delDayEntity = new StkOrdDelDayEntity(delDay)
							        
					     /* Create new order entity */
						if (DateUtil.isHistoryDate(ordDay)) ordDay = DateUtil.toSqlDate(DateUtil.today)
						var ordEntity = new StkOrdOrderEntity(ordNr,ordDay,delDay,ordQty,ufmPrice,ordStatus,suppNr,0f,tid)	

					    /* Append order entity to the order list buffer of DelDay entity*/
				        delDayEntity.ordEntities.append(ordEntity)					        
 					       /* Append the DelDay to DC*/
 				        eleDC.delDayEntities.append(delDayEntity)
					  }
					}//end of eleDC.dcSuppNr
				 )//end of foreach	
  			} // end of project id comparision.
  			  	 })//end of article list
  			  }//end of hmStkOrdInf.contains
			}//end of while
 		  if (rs != null) rs.close()
		} catch {
			case sqlE:SQLException => { 
				log.error("addDelDayOrdList  failed:" ,sqlE)
				throw sqlE
			}
			case e: Throwable => {
				log.error("addDelDayOrdList  failed:" ,e)
				throw e
			}
		} finally {
		   if (prst  != null) prst.close()
		}//end of try
	}//end of addDelDayOrdList
 	
    /*
 	 *  check  is there an articles exists for an order other than the selected articles in the filer.
 	 *  user will be warned if this query return count greater than 0 
 	 */
	 def isUnSelArtExists ( mainArtList:HashMap[ArtVarGeb,ListBuffer[StkOrdArticleEntity]], params: StkOrdSelectedFilterEntity) :Boolean =	 {
	    var blResult = false
	    var prst:PreparedStatement = null
	    val con = RootApp.datasource.getConnection()
	    var liArt = new ListBuffer[StkOrdArticleEntity] 
	    
		try {
			
		  /*prepare article list from HM */
 		  mainArtList.foreach(liEle=> {
 		    liEle._2.foreach(ele =>{
		      liArt.append(ele)
		    })
		  })
		     
		    val existngOrdList = prepareOrders(liArt) 
		    log.debug("existngOrdList:"+existngOrdList)
		    
		    if(existngOrdList.length() > 0) {
		  
			   	val isExtraOrdsExistsQuery = getOrdExistsHeadQuery + "( "+ existngOrdList +" ) "
			   	log.debug("isExtraOrdsExistsQuery :" + isExtraOrdsExistsQuery)
				if(isExtraOrdsExistsQuery == null || isExtraOrdsExistsQuery.trim().equals(""))  log.debug(" isExtraOrdsExistsQuery is empty query :  "+isExtraOrdsExistsQuery)
				prst = con.prepareStatement(isExtraOrdsExistsQuery.toString())
				val rs = prst.executeQuery()
		        breakable{				
					while (rs.next()) {	
						val artNr   = rs.getInt("artNr")
						val varNr   = rs.getInt("var")
						val gebiNr  = rs.getInt("gebiNr")
						var artID = new ArtVarGeb(artNr, varNr, gebiNr)
						if(!mainArtList.contains(artID)) {	
							blResult = true
							break 
						}
						  
					 }// end of while 
				}// end of break 	
			   	  if (rs != null) rs.close()
		   	  
		   }// end of existngOrdList length check	
		  } catch {
			case sqlE:SQLException => { 
				log.error("isUnExpOrdsExists  failed:" ,sqlE)
				throw sqlE
			}
			case e: Throwable => {
				log.error("isUnExpOrdsExists  failed:" ,e)
				throw e
			}
		} finally {
		   if (prst  != null) prst.close()
		   if (con  != null) con.close()
		}//end of try 	
		   	
   	    blResult 
 	} // end of isExtraOrdsExists
  /**
   * Prepare the required orders  for the supplier communication screen
   */  
  def prepareOrders(mainArtList:ListBuffer[StkOrdArticleEntity]) : StringBuffer = {
    
      val orders   = new StringBuffer()
      val tempOrdLb   = new ListBuffer[Long]       	
     /* 
      * Prepare the orders StringBuffer
      */
      mainArtList.foreach(artEle => {
    	  artEle.dcEntities.foreach(dcEle=>{
    		  dcEle.delDayEntities.foreach(ddEle=>{
			     ddEle.ordEntities.foreach(ordEle =>{
			   if ( ordEle.ordNr > 0 && !tempOrdLb.contains(ordEle.ordNr) ) {
					   orders.append(ordEle.ordNr).append(",")
					   tempOrdLb.append(ordEle.ordNr)
				   } // end of if
			   }) // end of ord loop
		   })// end of delday loop    	     
    	   
    	  }) // end of dc
      }) // end of loop
      

      /* deleting last character "," from the 	orders StringBuffer */
      if(orders != null && orders.length() >0 ) {
		orders.deleteCharAt(orders.lastIndexOf(","))
	  }  
     tempOrdLb.clear()
     
     
   orders
  } // end of prepareOrders  

  def getSixWeeksReportData(filter: StkOrdSelectedFilterEntity): ListBuffer[StkOrdReportDisplayEntity] = {
    val articlesMap = getSixWeeksReportArticles(filter)
    getSixWeeksReportStoreQuantities(articlesMap, filter)
  }
  
 def getSixWeeksReportArticles(filter: StkOrdSelectedFilterEntity): HashMap[Int, StkOrdReportDisplayEntity] = {
	 var result = HashMap[Int, StkOrdReportDisplayEntity]()
			 
	 if (filter != null) {
		 val sixWeeksReportArticlesQuery = getSixWeeksReportArticlesQuery(filter)
		 log.debug("6 Weeks Report Articles Qeury: " + sixWeeksReportArticlesQuery)
		 var pstmt: PreparedStatement = null
		 var conn: Connection = null
		 
		 try {
			 conn = RootApp.datasource.getConnection()
			 pstmt = conn.prepareStatement(sixWeeksReportArticlesQuery)
			 
			 setSixWeeksReportParams(pstmt, filter)
			 
			 val resultSet = pstmt.executeQuery();
			 var tempReportDisplayEntity: StkOrdReportDisplayEntity = null
			 result = new HashMap[Int, StkOrdReportDisplayEntity]()
			 var assortArtXdId: Int = 0
			 
			 while (resultSet.next()) {
				 assortArtXdId = resultSet.getInt("projektartikel_xd_id")
         
				 if (result.contains(assortArtXdId)) {
					 tempReportDisplayEntity = result.get(assortArtXdId).get
				 } else {
					 tempReportDisplayEntity = new StkOrdReportDisplayEntity
					 
					 tempReportDisplayEntity.artNr_=(resultSet.getInt("ART.-No."))
					 tempReportDisplayEntity.varNr_=(resultSet.getInt("Var"))
					 tempReportDisplayEntity.gebiNr_=(resultSet.getInt("Bdle"))
					 tempReportDisplayEntity.artDesc_=(resultSet.getString("Description"))
					 tempReportDisplayEntity.sg_=(resultSet.getString("S/G"))
					 tempReportDisplayEntity.sortText_=(resultSet.getString("SortText"))
					 tempReportDisplayEntity.sizeText_=(resultSet.getString("SizeText"))
					 tempReportDisplayEntity.cbb_=(resultSet.getString("CBB"))
					 tempReportDisplayEntity.merchandiseGroup_=(resultSet.getString("merchandiseGroup"))
					 tempReportDisplayEntity.assortment_=(resultSet.getString("assortment"))
					 tempReportDisplayEntity.salesBundleQuantity_=(resultSet.getFloat("CSB"))
					 
					 result.put(assortArtXdId, tempReportDisplayEntity)
				 }
				 
			 }
			 
		 } catch {
		 case sqlE: SQLException => {
			 log.error("Error while preparing 6 Weeks Report Articles Data. ", sqlE)
			 throw sqlE
		 }
		 case e: Exception => {
			 log.error("Error while preparing 6 Weeks Articles Report Data. ", e)
			 throw e
		 }
		 } finally {
			 if (pstmt != null) {
				 try {
					 pstmt.close()
				 } catch {
				 case e: Exception => log.debug("Error while closing Prepared Statement", e)
				 }
			 }
			 if (conn != null) {
				 try {
					 conn.close()
				 } catch {
				 case e: Exception => log.debug("Error while closing SQL Connection", e)
				 }
			 }
		 }
	 }
	 
	 result
 }
  def getSixWeeksReportStoreQuantities(articlesMap: HashMap[Int, StkOrdReportDisplayEntity], filter: StkOrdSelectedFilterEntity): ListBuffer[StkOrdReportDisplayEntity] = {
    val result = ListBuffer[StkOrdReportDisplayEntity]()
    val mapResult=  HashMap[Tuple2[Int,Int], StkOrdReportDisplayEntity]()
    if (filter != null) {
      val sixWeeksStoreWishReportQuery = getSixWeeksReportStoreQuantitiesQuery(filter)
      log.debug("6 Weeks Report Store Wish Qeury: " + sixWeeksStoreWishReportQuery)
      var pstmt: PreparedStatement = null
      var conn: Connection = null

      try {
        conn = RootApp.datasource.getConnection()
        pstmt = conn.prepareStatement(sixWeeksStoreWishReportQuery)
        setSixWeeksReportParams(pstmt, filter)
        val resultSet = pstmt.executeQuery();
        var tempReportDisplayEntity: StkOrdReportDisplayEntity = null
        var tempArtVarGeb: ArtVarGeb = null
        var buyingQuantity: Float = 0f
        var sellingQuantity: Float = 0f
        var orderDate: Date = null
        var assortArtXdId: Int = 0
        var dcNo:Int=0
        var oneArticle:StkOrdReportDisplayEntity =null
        var tempArticle:StkOrdReportDisplayEntity =null
        while (resultSet.next()) {
        	assortArtXdId = resultSet.getInt("projektartikel_xd_id")
          dcNo=resultSet.getInt("lager_lief_nr")
		      if (articlesMap.contains(assortArtXdId)) {
            if(!mapResult.contains(assortArtXdId,dcNo)){
             oneArticle = articlesMap.get(assortArtXdId).get
             tempArticle = new StkOrdReportDisplayEntity
             tempArticle.artNr_=(oneArticle._artNr)
             tempArticle.varNr_=(oneArticle._varNr)
             tempArticle.gebiNr_=(oneArticle._gebiNr)
             tempArticle.artDesc_=(oneArticle._artDesc)
             tempArticle.sg_=(oneArticle._sg)
             tempArticle.sortText_=(oneArticle._sortText)
             tempArticle.sizeText_=(oneArticle._sizeText)
             tempArticle.cbb_=(oneArticle._cbb)
             tempArticle.merchandiseGroup_=(oneArticle._merchandiseGroup)
             tempArticle.assortment_=(oneArticle._assortment)
             tempArticle.salesBundleQuantity_=(oneArticle._salesBundleQuantity)
             mapResult.put((assortArtXdId,dcNo), tempArticle)
           }
			   tempReportDisplayEntity = mapResult.get(assortArtXdId,dcNo).get
			   tempReportDisplayEntity.subsys_=(resultSet.getInt("subsys_art_nr"))
			   tempReportDisplayEntity.dc_=(resultSet.getInt("lager_lief_nr"))
		     orderDate = DateUtil.toUtilDate(resultSet.getDate("OrderDate"))
		     buyingQuantity = resultSet.getFloat("BuyingStoreWish")
		     sellingQuantity = buyingQuantity * tempReportDisplayEntity._cbb.toFloat / tempReportDisplayEntity._salesBundleQuantity 
		     tempReportDisplayEntity.setBuyingAndSellingBundleQuantity(buyingQuantity, sellingQuantity, orderDate)
         } 
        }
        result.appendAll(mapResult.values)

      } catch {
        case sqlE: SQLException => {
          log.error("Error while preparing 6 Weeks Report Store Wish Data. ", sqlE)
          throw sqlE
        }
        case e: Exception => {
          log.error("Error while preparing 6 Weeks Report Store Wish Data. ", e)
          throw e
        }
      } finally {
        if (pstmt != null) {
          try {
            pstmt.close()
          } catch {
            case e: Exception => log.debug("Error while closing Prepared Statement", e)
          }
        }
        if (conn != null) {
          try {
            conn.close()
          } catch {
            case e: Exception => log.debug("Error while closing SQL Connection", e)
          }
        }
      }
    }

    result
  }

  
  def setSixWeeksReportParams(pstmt: PreparedStatement, filter: StkOrdSelectedFilterEntity) {
    var i = 0
/*
    if (filter.projektID != 0) {
      i += 1
      pstmt.setInt(i, filter.projektID)
    }
*/
    if(filter.puar != 0) {
	  i += 1
	  pstmt.setInt(i, filter.puar)
	}
    if (filter.projektID != 0) {
      i += 1
      pstmt.setInt(i, filter.projektID)
    }
  }
  
	/**
	 * To add the supplier entities to the filtered 
	 * artikel entities [ArtVarGeb  StkOrdSupplierEntity] 
	 */
	 def addArtSuppList(params: StkOrdSelectedFilterEntity, hmStkOrdInf: HashMap[ArtVarGeb, ListBuffer[StkOrdArticleEntity]],con: Connection)= {
		log.info(s"${RootAppConstants.TRANS_BEGIN} addArtSuppList StockOrder process started.")
		val hmResults = new HashMap[ArtVarGeb, StkOrdArticleEntity]
		var  prst: PreparedStatement 		= null
		var  prstTempIns: PreparedStatement = null
		var  prstIns = con.prepareStatement("insert into ZB_TEMP_ARTVARGEBI (art_nr,var ,gebi_nr ) values( ?,?,? )")
		try {
			/**
			 * Inserting filtered artikels into temp table and
			 * joining with the artikel supplier master data tables
			 */
		      hmStkOrdInf.foreach(liEle => {
		        prstIns.setInt(1, liEle._2.head.artNr)
			    prstIns.setInt(2, liEle._2.head.varNr)
			    prstIns.setInt(3, liEle._2.head.gebiNr)		    
			    prstIns.addBatch()		       
		    
		      })		  	

		    log.debug("Start  executeBatch for ZB_TEMP_ARTVARGEBI...Call=>"+System.currentTimeMillis())
		  	prstIns.executeBatch()  // insert  art var gebi into  temp table ZB_TEMP_ARTVARGEBI
		  	log.debug("End  executeBatch for  ZB_TEMP_ARTVARGEBI ...Call=>"+System.currentTimeMillis())
		    
		   /*
		    * insert supplier info  data into temp table "zb_temp_artvargebi_supp" from ma_hier_var_gebi_lief_dat table for the filtered articles.
		    */
		  	val tempInsQry = getTempArtVarGebiSuppQuery() + params.getSuppWhereClause 
   			prstTempIns      = con.prepareStatement(tempInsQry)
   			log.debug("getTempArtVarGebiSuppQuery() :" + tempInsQry)
   			
   			log.debug("Start  tempArtVarGebiSuppQuery...Call=>"+System.currentTimeMillis())  			
   			prstTempIns.execute()		  	
		  	log.debug("End  tempArtVarGebiSuppQuery...  Call=>"+System.currentTimeMillis())
		  	
		    /* Prepare the artikel and supplier query by taking the selected input */			
			val artSuppQuery = getArtSuppCmplQry(params)

			log.debug("Query for Article  Supplier from master tables Info:" + artSuppQuery)
			val prst = con.prepareStatement(artSuppQuery.toString())
			
			
			log.debug("Start  artSuppQuery ...Call=>"+System.currentTimeMillis())
			val rs = prst.executeQuery()
			log.debug("End  artSuppQuery ...  Call=>"+System.currentTimeMillis())

			while (rs.next()) {			
			  // Supplier Entity
				var artNr       = rs.getInt("artNr")
				var varNr       = rs.getInt("varNr")
				var gebiNr    	= rs.getInt("gebiNr")
				var suppNr      = rs.getInt("suppNr")
				var suppName 	= rs.getString("suppName").trim()
					
				/* Prepare the article id, which will be used as unique key */
				var artID = new ArtVarGeb(artNr, varNr, gebiNr)
				var suppEnty = new StkOrdSupplierEntity(suppNr, suppName, 0f,false,"")

				//hmStkOrdInf.get(artID).get.suppEntities.append(suppEnty)
				  
				 hmStkOrdInf.get(artID).foreach(liEle=> {
				   liEle.foreach(ele => {
				     ele.suppEntities.append(suppEnty)
				   })
				 }) 
				
				
			}//end of while
			
			/*
			 * If the supplier not exists for an article , remove  the artcile from the master hashmap  
			 */
	/*		hmStkOrdInf.foreach(ele => {
			  if(ele._2.suppEntities.size ==0) hmStkOrdInf.remove(ele._1)
			})*/

		      hmStkOrdInf.foreach(liEle=> {
					 if(liEle._2.head.suppEntities.size ==0) hmStkOrdInf.remove(liEle._1)
				 })			
			
			/*
			 * sorting the supplier list
			 */
			
/*		hmStkOrdInf.foreach(ele => {
			  var suppLB = ele._2.suppEntities.sortWith((a,b) => a.suppNr < b.suppNr)
			  if(suppLB.size > 0){
				  ele._2.suppEntities.clear()
				  ele._2.suppEntities.appendAll(suppLB)
			  }
			})
			*/
			
	      hmStkOrdInf.foreach(liEle => {
	        liEle._2.foreach( ele => {
	          /* QC20597:*/	
			  //var suppLB = ele.suppEntities.sortWith((a,b) => a.suppNr < b.suppNr)
	          var suppLB = ele.suppEntities.sortWith((a,b) => a.suppName < b.suppName)
			  if(suppLB.size > 0){
				  ele.suppEntities.clear()
				  ele.suppEntities.appendAll(suppLB)
			  }
	          
	        })
	      })
			
  		    if (rs != null) rs.close()
		} catch {
			case sqlE:SQLException => { 
				log.error("getArtSuppList for a given filter criteria is failed:" ,sqlE)
				con.rollback()
				throw sqlE
			}
			case e: Throwable => {
				log.error("getArtSuppList for a given filter criteria is failed:" ,e)
				throw e
			}
		} finally {
		  log.info(s"${RootAppConstants.TRANS_END} addArtSuppList Stockorder process ended.")
		  if(prstTempIns!= null) prstTempIns.close()
		  if(prstIns!= null)     prstIns.close()
		  if(prst!= null)        prst.close()
		}//end of try
 	}//end of addArtSuppList
	 
	 

	 
  /**
   * To get the bubp value
   */ 	
	def getBUBPParam( suppNr: Int, delDay: Date,  con: Connection, pStmt: PreparedStatement): Int = {		
		 var bubp = -1
		 var rs: java.sql.ResultSet = null
	  try {
			pStmt.setInt(1, suppNr)
			pStmt.setDate(2, DateUtil.toSqlDate(delDay))
 	 	    rs = pStmt.executeQuery()	
			while (rs.next()) {							
			     	bubp       = rs.getInt("bubpParam")	
			}//end of while
		} catch {
			case e: Exception => log.error("" ,e)
		} finally {
		  if (rs != null) rs.close()
		}
		bubp
	}//end of getOnOrderQty		
	 
  /**
   * To get the bubp value
   */ 	
	def getBUBPPriceUsingFunc( artNr:Int,varNr:Int, suppNr: Int, ordDay: Date, delDay: Date,  con: Connection, stmt: CallableStatement): BigDecimal = {		
		 var bubp:BigDecimal = 0
		 var rs: java.sql.ResultSet = null
	  try {
		    /* Set Result Type, by registering the out parameter */
 	        stmt.registerOutParameter(1, java.sql.Types.INTEGER)

		  	stmt.setInt(2, artNr)
		  	stmt.setInt(3, varNr)		  	
			stmt.setInt(4, suppNr)
			stmt.setDate(5, DateUtil.toSqlDate(ordDay)) // if bubp param is 1 then consider delivery  date
			stmt.setDate(6, DateUtil.toSqlDate(delDay))  // if bubp param is 2 then consider order  date
		  /* Register the output values */
			stmt.registerOutParameter(7, java.sql.Types.DOUBLE)
 	 	    stmt.execute()
 	 	    bubp = stmt.getBigDecimal(7)
		} catch {
			case e: Exception => log.error("" ,e)
		} finally {
		  if (rs != null) rs.close()
		}
 	 bubp
	}//end of getBUBPPriceUsingFunc		
	
   /**
   * To get the bubp value
   */ 	
	def getBUBPPrice( artNr:Int,varNr:Int, suppNr: Int, ordDay: Date, delDay: Date, defBUBPDate: Date,  con: Connection, pStmt: PreparedStatement): BigDecimal = {		
	  var bubp:BigDecimal = 0
	  var rs: java.sql.ResultSet = null
	  try {
		  	pStmt.setInt(1, artNr)
		  	pStmt.setInt(2, varNr)		  	
			pStmt.setInt(3, suppNr)
			pStmt.setDate(4, DateUtil.toSqlDate(delDay))
			pStmt.setDate(5, DateUtil.toSqlDate(delDay))  // if bubp param is 1 then consider delivery  date 
			pStmt.setDate(6, DateUtil.toSqlDate(ordDay))  // if bubp param is 2 then consider order  date
			pStmt.setDate(7, DateUtil.toSqlDate(defBUBPDate))  // if bubp param is null then select default BUBP param then decide ordDay OR DelDay		
 	 	    rs = pStmt.executeQuery()	
			while (rs.next()) {							
		     	bubp       = rs.getBigDecimal("bubpPrice")	
			}//end of while
		} catch {
			case e: Exception => log.error("" ,e)
		} finally {
		  if (rs != null) rs.close()
		}
 	 bubp
	}//end of getBUBPPrice	
  
  def getBUBPPriceOld( artNr:Int,varNr:Int, suppNr: Int, delDay: Date,  con: Connection, pStmt: PreparedStatement): BigDecimal = {    
    var bubp:BigDecimal = 0
    var rs: java.sql.ResultSet = null
    try {
        pStmt.setInt(1, artNr)
        pStmt.setInt(2, varNr)        
      pStmt.setInt(3, suppNr)
      pStmt.setDate(4, DateUtil.toSqlDate(delDay))  
        rs = pStmt.executeQuery() 
      while (rs.next()) {             
          bubp       = rs.getBigDecimal("bubpPrice")  
      }//end of while
    } catch {
      case e: Exception => log.error("" ,e)
    } finally {
      if (rs != null) rs.close()
    }
   bubp
  }//end of getBUBPPriceOld
  
  /**
   * To update orderday for old orders when getting  stock orders
   */
  def updateOldStkOrderOrdDate(ordNums: String, con: Connection) = {
    var result = 0
    var pstmt: PreparedStatement = null
    pstmt = con.prepareStatement("""update ZB_BESTELLUNG set BESTELL_DAT =? where BESTELL_NR in (""" + ordNums + """)""")
    try {
      pstmt.setDate(1, DateUtil.toSqlDate(DateUtil.today))
      pstmt.executeUpdate()
      
    } catch {
      case sqlE: SQLException => {
        log.error("updateOldStkOrderOrdDate() SQL operation is failed:", sqlE)
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("updateOldStkOrderOrdDate() operation is failed:", e)
        result = -1
        throw e
      }
    } finally {
      /** do finally operations */
      if (pstmt != null) pstmt.close()
    } //end of try
    result
  }
	 
  /**
   * To get the onOrder quantity  for that DC and article
   */ 	
	def getOnOrderQty( artNo: Int, varNo: Int, bundleNo: Int,dcNo:Int, projectId:Long, con: Connection, pStmt: PreparedStatement):  ListBuffer[Float] = {		
	  var onOrdQty = ""
	  var rs: java.sql.ResultSet = null
	  var liResult = new ListBuffer[Float]()
	  try {
			pStmt.setInt(1, artNo)
			pStmt.setInt(2, varNo)
			pStmt.setInt(3, bundleNo)
			pStmt.setInt(4, dcNo)
			pStmt.setLong(5, projectId)
			
			pStmt.setInt(6, artNo)
			pStmt.setInt(7, varNo)
			pStmt.setInt(8, bundleNo)
			pStmt.setInt(9, dcNo)			
			pStmt.setLong(10, projectId)
			rs = pStmt.executeQuery()	
			while (rs.next()) {							
			     liResult.append(rs.getFloat("onOrdQty1"))
 		 		 liResult.append(rs.getFloat("onOrdQty3"))
			}//end of while
		} catch {
			case e: Exception => log.error("" ,e)
			liResult.append(0);	liResult.append(0)
		} finally {
		  if (rs != null) rs.close()
		}
	  liResult
	}//end of getOnOrderQty		 
	
	def setDailyArticlesQuantities(hmStkOrdInf: List[StkOrdArticleEntity], params: StkOrdSelectedFilterEntity, con: Connection)= {
		
		val dailyArtQuant: ListBuffer[((ArtVarGeb, Date, Int), (Float, Float))] = getDailyArticlesQuantities(
				params.dcList, params.DelDayFrom, params.DelDayUntil, con)
		
		hmStkOrdInf.foreach(artEntry => {// art level
			artEntry.dcEntities.foreach(stockOrdDc => {//	DC level
				stockOrdDc.delDayEntities.foreach(stockOrdDelivDay => {//	deliv day level
					var filteredDdailyArtQuant = dailyArtQuant
					log.debug("Orig filteredDdailyArtQuant \n" + filteredDdailyArtQuant.toString)
					filteredDdailyArtQuant = filteredDdailyArtQuant.filter(p =>
						p._1._1 == artEntry.avg
						&& p._1._3 == stockOrdDc.dcSuppNr
						&& p._1._2 == stockOrdDelivDay.delDay
					)
					log.debug("After filter with "
							+ " AVG " + artEntry.avg
							+ " DC " + stockOrdDc.dcSuppNr
							+ " day " + stockOrdDelivDay.delDay 
							+ " \n" + filteredDdailyArtQuant.toString)
					
					if(filteredDdailyArtQuant.size == 1) {
						stockOrdDelivDay.newOrdersQuantity = filteredDdailyArtQuant(0)._2._1
						stockOrdDelivDay.exportedOrdersQuantity = filteredDdailyArtQuant(0)._2._2
					} else {
						log.debug("Cannot find the exact match for StockOrd article new/exported quantities for DC %d avg %s on %tF; %d results found instead of 1"
							.format(stockOrdDc.dcSuppNr, artEntry.avg, stockOrdDelivDay.delDay, filteredDdailyArtQuant.size))
					}
				})
			})
		})
				
	}
	
	def getDailyArticlesQuantities(dcs: ArrayBuffer[String], deliveryDateFrom: Date, deliveryDateTo: Date, con: Connection): ListBuffer[((ArtVarGeb, Date, Int), (Float, Float))] = {
		
		var result = new ListBuffer[((ArtVarGeb, Date, Int), (Float, Float))]()
		val PLACEHOLDER_LAGER_LIEF_NR = "<PLACEHOLDER_LAGER_LIEF_NR>"
		val dcStringParams =  dcs
		 	.map(o => "?").reduce((a:String, b:String) => a + ", " + b)
		queryDailyArticlesQuantities = queryDailyArticlesQuantities.replaceFirst(PLACEHOLDER_LAGER_LIEF_NR, dcStringParams)
		 	
		val pStmt = con.prepareStatement(queryDailyArticlesQuantities.toString())
		log.debug(" getDailyArticlesQuantities:"+queryDailyArticlesQuantities.toString())

		var rs: java.sql.ResultSet = null
		var liResult = new ListBuffer[Float]()
		try {
			var idx  = 3
			pStmt.setDate(1, new java.sql.Date(deliveryDateFrom.getTime()))
			pStmt.setDate(2, new java.sql.Date(deliveryDateTo.getTime()))
			dcs.foreach(dcId => {
				pStmt.setString(idx, dcId)
				idx += 1
			})
			
			rs = pStmt.executeQuery()
			while (rs.next()) {
				result.append((
					(new ArtVarGeb(rs.getInt("art_nr"), rs.getInt("var"), rs.getInt("gebi_nr")), rs.getDate("liefer_dat"), rs.getInt("lager_lief_nr")),
					(rs.getFloat("q_new"), rs.getFloat("q_ord"))
				))
			}
		}
		catch {
			case e: Exception =>
				log.error("",e)
		}
		finally {
			if (rs != null) rs.close()
		}
		
	 	result
	}
	
   /**
   * To get the HIERLFD and salesLineNr
   */ 
 	def getHierLfdAndSaleLineNr(con: Connection ,pStmt: PreparedStatement) :  ListBuffer[Int] = {
  	 	var Result = 0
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
	
  /**
   * To get the moq and  factor   for that DC and article
   */ 	
	def getMOQAndFactor( artNo: Int, varNo: Int, bundleNo: Int,dcNo:Int,storeHielLfd: Int,con: Connection):  ListBuffer[Float] = {		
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
			var moq = stmt.getFloat(7)
			var factor = stmt.getFloat(8)

			liResult.append(moq)
			liResult.append(factor)

		} catch {
			case e: Exception => log.error("" ,e)
		}

		liResult
	}//end of getMOQAndFactor
	
	/*    
 * Prepare valid period entities for articles  
 */
  def getValidPeriodEntities(params: StkOrdSelectedFilterEntity, artMD: HashMap[ArtVarGeb, ListBuffer[StkOrdArticleEntity]]): HashMap[ArtVarGeb,ListBuffer[StkOrdArticleEntity]] = {
      var hmSOArtResult = new HashMap[ArtVarGeb, ListBuffer[StkOrdArticleEntity]]

      artMD.foreach(liEle => {
	    	  /* building validity entityes for AVG and projectId combination*/
	         val liGroupedArt = liEle._2.groupBy(a=>a.avg+a.projektId.toString()).values
	         
	         /*Iterate each group and build the validity entity list */
	         liGroupedArt.foreach(ele => {
	          val lbValidEnty = new ListBuffer[ValidityEntity]
	           ele.foreach (eleArt => {
	        	   val validEny = ValidityEntity ( eleArt.validFrom,eleArt.validTo)
       			   lbValidEnty.append(validEny)
	           }) // end of ele loop
	           
	           /*assigne validity entity list for head article */
	           if (lbValidEnty.size>0)ele.head.liValidityPeriod.appendAll(lbValidEnty.sortWith((a,b) => a.from.get.asInstanceOf[Date].compareTo(b.to.get.asInstanceOf[Date])  < 0 ))
	         })// end of liGroupedArt
         })
         
         /*filter the article list which have the validperiod entities*/
         artMD.foreach(liEle => {
            val liArt= liEle._2.filter(ele=>ele.liValidityPeriod.size> 0)
            hmSOArtResult += (liEle._1 -> liArt) // add to the map
         })
   hmSOArtResult
 }//end of getValidPeriodEntities
   
  
  def insSupplierMoq(supMoqList: ListBuffer[StkOrdSuppMoqEntity],filter:StkOrdSelectedFilterEntity): Int = {
    var result = 0
    var pstmt: PreparedStatement = null
    val con = RootApp.datasource.getConnection()
    try {
      log.debug(" qry4InSupplierMoq :=>" + qry4InSupplierMoq)
      pstmt = con.prepareStatement(qry4InSupplierMoq)
      supMoqList.foreach(ele=>{
      pstmt.setInt(1, ele.artNr)
      pstmt.setInt(2, ele.varNr)
      pstmt.setInt(3, ele.gebiNr)
      pstmt.setInt(4, ele.suppNr) //START_DAT
      pstmt.setFloat(5, ele.moq) //END_DAT
      pstmt.setString(6, filter.loggedInUserID) //ERST_PERS_NR
      pstmt.setTimestamp(7, DateUtil.utilDateToSqlTimestamp(new Date())) //ERST_DAT
      pstmt.setString(8, filter.loggedInUserID) //AEND_PERS_NR
      pstmt.setTimestamp(9, DateUtil.utilDateToSqlTimestamp(new Date())) //LETZ_AEND_DAT   
      pstmt.execute()

    }) }catch {
      case sqlE: SQLException => {
        log.error("StkOrdGlue() =>   insSupplierMoq() SQL operation is failed:", sqlE)
        result = -1
        throw sqlE
      }
      case e: Exception => {
        log.error("StkOrdGlue() =>  insSupplierMoq() operation is failed:", e)
        result = -1
        throw e
      }
    } finally {
      /* do finally operations */
      if (pstmt != null) pstmt.close()
      if (con != null) con.close()
    } //end of try
    result

  } // end of 
  def updSuppArtMoq(supMoqList: ListBuffer[StkOrdSuppMoqEntity],filter:StkOrdSelectedFilterEntity): Boolean =
  {
    val con = RootApp.datasource.getConnection()
    var result = true
    var cnt =0
    var pstmt: PreparedStatement = null
    try {   
         log.debug(" qryForUpdateSuppMoqDetails :=>" + qryForUpdateSuppMoqDetails)
         pstmt = con.prepareStatement(qryForUpdateSuppMoqDetails)
          supMoqList.foreach(ele=>{
         pstmt.setFloat(1, ele.moq)
         pstmt.setTimestamp(2, DateUtil.utilDateToSqlTimestamp(new Date()))//LETZ_AEND_DAT
         pstmt.setString(3, filter.loggedInUserID)//AEND_PERS_NR
         pstmt.setInt(4, ele.artNr)
         pstmt.setInt(5, ele.varNr)
         pstmt.setInt(6, ele.gebiNr) 
         pstmt.setInt(7, ele.suppNr) 
         cnt = pstmt.executeUpdate()
         if (cnt <= 0){
           log.error("StkOrdGlue() =>   updSuppArtMoq() Update failed For Article:"+ele.artNr+" Varient: "+ele.varNr+" Gebi Number: "+ele.gebiNr+" Supplier Number: "+ele.suppNr+"")
           result = false
         }})
         
      
    
    }catch {
      case sqlE: SQLException => {
        log.error("StkOrdGlue() =>   updSuppArtMoq() Update failed", sqlE)
        result = false
 
      }
      case e: Exception => {
        log.error("StkOrdGlue() =>   updSuppArtMoq() Update failed", e)
        result = false
        
      }
    } finally {
      /* do finally operations */
      if (pstmt != null) pstmt.close()
      if (con != null) con.close()
    }
    result
  }
  
   def getSupplierArtMoqDetails():ListBuffer[String]=
 {
     val con = RootApp.datasource.getConnection()
    var pStmt: PreparedStatement = null
    var rs: ResultSet = null
    val artSuppList = new ListBuffer[String]
    try {
      pStmt = con.prepareStatement(artSuppMoqQuery)
      log.info("qryForGettingArtSupplierMoqDetails :" + artSuppMoqQuery)
      rs = pStmt.executeQuery()
      while (rs.next()) {
              
                  artSuppList += rs.getInt("ART_NR").toString() + rs.getInt("VAR").toString() + rs.getInt("GEBI_NR").toString() + rs.getInt("LIEF_NR")
   
             }
       } catch {
      case sqlE: SQLException =>{      
        log.info("  SQL EXCEPTION IN getSupplierArtMoqDetails:", sqlE)     
      }  
      case e: Exception => {
              log.info("EXCEPTION IN getSupplierArtMoqDetails:", e)
           }
          } finally {
      if (pStmt != null) pStmt.close()
      if (rs != null) rs.close()
      if (con != null) con.close()
    }
          
    artSuppList
 }
	
  /**
   * To do the data sync operation of a given list of articles 
   */	
   def doSync(hmStkOrdArtEntities: ListBuffer[StkOrdArticleEntity], filter:StkOrdSelectedFilterEntity):Int = {
	   var retResult = 0
		/*
		 * hmAdd -  maintain hash map for  new added article 
		 * hmUpd -  maintain hash map for  updated  articles
		 * hmNone - maintain hash map for  not added/updated articles
		 *
		 */
		var hmAdd =  new  HashMap[String, ListBuffer[StkOrdArticleEntity]]
		var hmUpd =  new  HashMap[String, ListBuffer[StkOrdArticleEntity]]
		var hmNone = new  HashMap[String, ListBuffer[StkOrdArticleEntity]]		
		var key = "" 
		val con = RootApp.datasource.getConnection()
	    val dateFormat = DateUtil.dateFormat
		try {
			 /* To maintain the sync operation of a save in a single transaction */ 
			 con.setAutoCommit(false);
			 
			 /** Load Puar id  */
			 filter.puarId_=(new OMUtilGlue().getEksgId(filter.puar))
		
			/*
			 * Looping each  article and checking for the INSERT/UPDATE Operation
			 */
			 hmStkOrdArtEntities.foreach(eleArt => { 
	  
			/*
			 * checking for modified article
			 */
			 if (eleArt.isModifed()) {

			 /*
			  * supplier and order will be handled based on the index 
			  */
			 var suppIndex = 0
				
			 eleArt.suppEntities.foreach(suppEnt => {
						   suppIndex += 1
  		  					eleArt.dcEntities.foreach(dcEnty => { 
  		  						dcEnty.delDayEntities.foreach(delDayEnty => {

  		  						  /*
  		  						  * Preparing the KEY for the hash map using suppNr,DCNr and DelDay	
  		  						  */
  		  						  key = suppEnt.suppNr+"#"+dcEnty.dcSuppNr+"#"+dateFormat.format(delDayEnty.delDay)+"#"+eleArt.projektId
					   		      val  lbArtEnt = new  ListBuffer[StkOrdArticleEntity]
  					  				var ordIndex = 0
					   		          delDayEnty.ordEntities.foreach(ordEntty => {
  				   		                 ordIndex += 1
					   		             val changeType = ordEntty.getChangeType
					   		             changeType match {
					   		              case StateChangeType.ADD => {   if( ordIndex == suppIndex) {
					   		            	  var artEntity = new StkOrdArticleEntity( eleArt.artNr
														    		 				  ,eleArt.varNr
														    		 				  ,eleArt.gebiNr
														    		 				  ,eleArt.sortGrp
														    		 				  ,eleArt.subSysNr
                                            										  ,eleArt.merchGrp
														    		 				  ,eleArt.cbb
														    		 				  ,eleArt.artDesc
														    		 				  ,eleArt.sortText
																					  ,if(getsortFullText(eleArt.artNr,eleArt.varNr)!=null) getsortFullText(eleArt.artNr,eleArt.varNr) else ""
														    		 				  ,eleArt.sizeText
														    		 				  ,eleArt.isKg			
														    		 				  ,eleArt.projektId
														    		 				  ,eleArt.assortName
														    		 				  ,eleArt.projektartikelId
														    		 				  )
	  									      artEntity.ordQty_= (ordEntty.ordQty)
	  									      
	  									      /*
	  									       * If price not give by default take the bubp price
	  									       */
											 artEntity.ordPrice_= (ordEntty.ufmPrice)
					   		            	  /*qc20975
					   		            	    { if( ordEntty.ordQty > 0 && ordEntty.ufmPrice == 0)  (ordEntty.bubp).toDouble
					   		              	  						else  (ordEntty.ufmPrice)
					   		              						   }
					   		              						   */
					   		            	  
											  artEntity.ordNumber_= (ordEntty.ordNr)
											  artEntity.ordStatus_= (ordEntty.ordStatus)
											  artEntity.tid_= (ordEntty.tid)
											  log.debug(" IN ADD  artEntity TID:"+artEntity.tid+" ordEntty.tid:"+ordEntty.tid)										  
											  if ( hmAdd.contains(key) ) {	
											      lbArtEnt.clear()
												  lbArtEnt.append(artEntity)
								   	      		  hmAdd.get(key).get.append(lbArtEnt.head)							  
								   	      		  
											  }else {
												  lbArtEnt.clear()
												  lbArtEnt.append(artEntity)
												  hmAdd += (key -> lbArtEnt)
											  
							   	      	  }
										} // end of outer if 	
									   } //end of ADD case 
							
					   		              case StateChangeType.UPDATE => {   if( ordIndex == suppIndex ) {
					   		            	  var artEntity = new StkOrdArticleEntity( eleArt.artNr
														    		 				  ,eleArt.varNr
														    		 				  ,eleArt.gebiNr
														    		 				  ,eleArt.sortGrp
														    		 				  ,eleArt.subSysNr
                                            										  ,eleArt.merchGrp
														    		 				  ,eleArt.cbb
														    		 				  ,eleArt.artDesc
														    		 				  ,eleArt.sortText
                                              ,if(getsortFullText(eleArt.artNr,eleArt.varNr)!=null) getsortFullText(eleArt.artNr,eleArt.varNr) else ""
														    		 				  ,eleArt.sizeText
														    		 				  ,eleArt.isKg			
														    		 				  ,eleArt.projektId
														    		 				  ,eleArt.assortName
														    		 				  ,eleArt.projektartikelId
														    		 				  )
					   		            	  
					   		            	  /*
					   		            	   * qunatity is greater than zero and price is 0 , consider the prices as BUBP price
					   		            	   */
					   		            	  artEntity.ordPrice_= (ordEntty.ufmPrice)
					   		            	  /*qc20975
					   		            	    { if( ordEntty.ordQty > 0 && ordEntty.ufmPrice == 0)  (ordEntty.bubp).toDouble
					   		              	  						else  (ordEntty.ufmPrice)
					   		              						   }
					   		              						   */
					   		                
						   		              artEntity.ordQty_= (ordEntty.ordQty)
											  artEntity.ordNumber_= (ordEntty.ordNr)
											  artEntity.ordStatus_= (ordEntty.ordStatus)
											  artEntity.tid_= (ordEntty.tid)
											  
											  log.debug("Order details: ordQty "+ordEntty.ordQty+" ufmPrice:"+ordEntty.ufmPrice)
	  									      log.debug(" IN UPDATE  artEntity TID:"+artEntity.tid+" ordEntty.tid:"+ordEntty.tid) 
											  if ( hmUpd.contains(key) ) {	
											      lbArtEnt.clear()
												  lbArtEnt.append(artEntity)
								   	      		  hmUpd.get(key).get.append(lbArtEnt.head)							  
								   	      		  
											  }else {
												  lbArtEnt.clear()
												  lbArtEnt.append(artEntity)
												  hmUpd += (key -> lbArtEnt)
												  
								   	      	  }
											 }  // end of outer  if 
										}//end of UPDATE case	
									  
					   		              case StateChangeType.NONE => {   if( ordIndex == suppIndex) {
					   		            	  var artEntity = new StkOrdArticleEntity( eleArt.artNr
														    		 				  ,eleArt.varNr
														    		 				  ,eleArt.gebiNr
														    		 				  ,eleArt.sortGrp
														    		 				  ,eleArt.subSysNr
                                             										  ,eleArt.merchGrp
														    		 				  ,eleArt.cbb
														    		 				  ,eleArt.artDesc
														    		 				  ,eleArt.sortText
																					  ,if(getsortFullText(eleArt.artNr,eleArt.varNr)!=null) getsortFullText(eleArt.artNr,eleArt.varNr) else ""
														    		 				  ,eleArt.sizeText
														    		 				  ,eleArt.isKg			
														    		 				  ,eleArt.projektId
														    		 				  ,eleArt.assortName
														    		 				  ,eleArt.projektartikelId
														    		 				  )
	  									      artEntity.ordQty_= (ordEntty.ordQty)
											  artEntity.ordPrice_= (ordEntty.ufmPrice)
											  artEntity.ordNumber_= (ordEntty.ordNr)
											  artEntity.ordStatus_= (ordEntty.ordStatus)
											  artEntity.tid_= (ordEntty.tid)
											  log.debug(" IN NONE  artEntity TID:"+artEntity.tid+" ordEntty.tid:"+ordEntty.tid)										  
											  if ( hmNone.contains(key) ) {	
											      lbArtEnt.clear()
												  lbArtEnt.append(artEntity)
								   	      		  hmNone.get(key).get.append(lbArtEnt.head)							  
								   	      		  
											  }else {
												  lbArtEnt.clear()
												  lbArtEnt.append(artEntity)
												  hmNone += (key -> lbArtEnt)
												  
								   	      	  }
									} // end of if 
								}//end of NONE case	
						
							   }//end of match case
 			   		         })// end of ordEntities
							    
		  					}) // end of delDayEntities
									
  		  				   })// end of dcEntities
							
						  })// end of suppEntities				    
			  		    }// end of isModified check.
			  			else{
			  			 /* If an article is not modified then collect the NONE state orders
					     * supplier and order will be handled based on the index 
					     */
					    var suppIndex = 0
					    eleArt.suppEntities.foreach(suppEnt => {
								   suppIndex += 1
		  		  					eleArt.dcEntities.foreach(dcEnty => { 
		  		  						dcEnty.delDayEntities.foreach(delDayEnty => {
		  		  						 /*
		  		  						  * Preparing the KEY for the hash map using suppNr,DCNr and DelDay	
		  		  						  */
		  		  						  key = suppEnt.suppNr+"#"+dcEnty.dcSuppNr+"#"+dateFormat.format(delDayEnty.delDay)+"#"+eleArt.projektId
							   		      val  lbArtEnt = new  ListBuffer[StkOrdArticleEntity]
							   		                                      
		  					  				var ordIndex = 0
		
							   		          delDayEnty.ordEntities.foreach(ordEntty => {
							   		             ordIndex += 1
							   		             val changeType = ordEntty.getChangeType
							   		             changeType match {
							   		             case StateChangeType.NONE => {   if( ordIndex == suppIndex) {
							         		   									      var artEntity = new StkOrdArticleEntity( eleArt.artNr
																    		 				  ,eleArt.varNr
																    		 				  ,eleArt.gebiNr
																    		 				  ,eleArt.sortGrp
																    		 				  ,eleArt.subSysNr
                                                											  ,eleArt.merchGrp
																    		 				  ,eleArt.cbb
																    		 				  ,eleArt.artDesc
																    		 				  ,eleArt.sortText
																							  ,if(getsortFullText(eleArt.artNr,eleArt.varNr)!=null) getsortFullText(eleArt.artNr,eleArt.varNr) else ""
																    		 				  ,eleArt.sizeText
																    		 				  ,eleArt.isKg			
																    		 				  ,eleArt.projektId
																    		 				  ,eleArt.assortName
																    		 				  ,eleArt.projektartikelId
																    		 				  )
			  									      artEntity.ordQty_= (ordEntty.ordQty)
													  artEntity.ordPrice_= (ordEntty.ufmPrice)
													  artEntity.ordNumber_= (ordEntty.ordNr)
													  artEntity.ordStatus_= (ordEntty.ordStatus)
													  artEntity.tid_= (ordEntty.tid)												  
													  log.debug(" ELSE IN NONE  artEntity TID:"+artEntity.tid+" ordEntty.tid:"+ordEntty.tid)										  
													  if ( hmNone.contains(key) ) {	
													      lbArtEnt.clear()
														  lbArtEnt.append(artEntity)
										   	      		  hmNone.get(key).get.append(lbArtEnt.head)							  
										   	      		  
													  }else {
														  lbArtEnt.clear()
														  lbArtEnt.append(artEntity)
														  hmNone += (key -> lbArtEnt)
														  
										   	      	  }
													}	 // end of if 
										   	}//end of NONE case	
						
  								   }//end of match case
				   		          })// end of ordEntities
							    
  		  						}) // end of delDayEntities
									
  		  					  })// end of dcEntities
							
						 })// end of suppEntities	
			  		   }
					})//end of parent loop

					/*
					 * Setting the ordNr and TID from update list to the same group of assortment,suppl,dc and delday of the add articles 
					 */
					hmUpd.foreach(eleUpd=> {
					  /*
					   * Check the updated key in add article list.IF exists get the TID and OrdNr 
					   */
					  if ( hmAdd.contains(eleUpd._1)) {
					    if ( eleUpd._2.size > 0) {
					     var vOrdNr =  eleUpd._2(0).ordNumber
 					     var vTid   =  eleUpd._2(0).tid
 					     
 					     /*
 					      *   set the tid and ordNr to the add article list
 					      */
 					     hmAdd.get(eleUpd._1).foreach(ele=> {ele.foreach(e => {
 					    	 	e.tid 		= vTid
 					        	e.ordNumber_= (vOrdNr)
  					     	})  
 					     }) 
					    } // end of inner if
					  } // end of outer if
					}) // end of hmUpd

				 /*
				  * Setting the ordNr and TID from NONE list to the same group of assortment,suppl,dc and delday of the add articles 
				  */					
				  hmNone.foreach(eleNone=> {

				   /*
					* Check the NONE key in add article list.If exists get the TID and ordNr
					*/
				    if ( hmAdd.contains(eleNone._1)) {
					    if ( eleNone._2.size > 0 ) {
					     var vOrdNr =  eleNone._2(0).ordNumber
 					     var vTid   =  eleNone._2(0).tid

 					     /*
 					      *   set the tid and ordNr to the add article list
 					      */
 					     hmAdd.get(eleNone._1).foreach(ele=> {ele.foreach(e => {
 					        e.tid 		= vTid
 					        e.ordNumber_= (vOrdNr)
 					       
 					     	})  
 					      }) 
					    } // end of inner if
					  } // end of outer if 
					  
					}) // end of hmUpd
				if (hmAdd!=null && hmAdd.size>0) 	retResult= stkOrdInsUpdGlue.insertHeaderTabRecord(hmAdd,filter,con)
				if (hmUpd!=null && hmUpd.size>0) 	retResult= stkOrdInsUpdGlue.UpdateChildRecords(hmUpd,filter,con)

      /* Update/Insert BUBP Permanent value: UFM-457 */
      if (hmStkOrdArtEntities.filter { artEnty => artEnty.isArtModified }.size > 0) {
        hmStkOrdArtEntities.foreach({ saEnty =>
          if (saEnty.suppEntities.filter { supp => supp.isSupBubpModified }.size > 0) {
            saEnty.suppEntities.foreach({ supEnty =>
              if (supEnty.getBUBPPerm && (supEnty.getSupBubp != supEnty.getOldSupBubp)) {
                stkOrdInsUpdGlue.setValidTillValue(saEnty, supEnty.suppNr, con)
                if (DateUtil.isSameDay(saEnty.validFrom.get, saEnty.validFrom_MD)) {
                  retResult = bubpUtilGlue.updateModifiedBubpInfo(saEnty.artNr, saEnty.varNr, saEnty.validFrom.get, saEnty.validTo.get, supEnty.suppNr, filter.loggedInUserID, supEnty.getSupBubp.toFloat)
                } else { retResult = bubpUtilGlue.terminateProcess(saEnty.artNr, saEnty.varNr, saEnty.validFrom.get, saEnty.validTo.get, supEnty.suppNr, filter.loggedInUserID, supEnty.getSupBubp.toFloat) }
              } // end of innermost if
            }) // end of supplier entities
          } // end of inner if
        }) // end of article entities
      } // end of Outer if
					
			/* Commit the total transaction */
			con.commit()
			
			//	reload data for daily order amount for new/exported orders
			setDailyArticlesQuantities(hmStkOrdArtEntities.toList, filter, con)
			
		} catch {			
			case e:Exception => {
				retResult = -1
				log.error("Data sync operation of Articles is failed:" ,e)
				con.rollback()
				throw e
			}
		} finally {			
			/* do finally operations */
			if (con != null) con.close()
		}//end of try
  	retResult
  } //end of doSync	
   
   
    /*To get DChierlfd */
   
  def getDcHierlfd(dcNr: Int, con: Connection): Int = {
    var dcHierlfd = 0
    var prst: PreparedStatement = null
    try {
      prst = con.prepareStatement(dcHierLfdQury)
      prst.setInt(1, dcNr)
      val rs = prst.executeQuery()
      if (rs.next) {
        dcHierlfd = rs.getInt("hier_lfd_dc")
      }
    } catch {
      case e: Exception       => log.debug("getDcHierlfd failed: ", e)
      case sqle: SQLException => log.debug("getDchierlfd failed: ", sqle)
    } finally {
      if (prst != null) prst.close()
    }
    dcHierlfd
  } // end of getDcHierlfd

  /*
   * set BUBP Permanent Status: UFM-457
   */
  def setBUBPPermValue(puar: Int, hmStkOrdInf: HashMap[ArtVarGeb, ListBuffer[StkOrdArticleEntity]], con: Connection) = {
    var pstmt: PreparedStatement = null
    var rs: ResultSet = null
    try {
      log.debug("Query to set BUBP Permanent Value:" + bubpPermQry)

      pstmt = con.prepareStatement(bubpPermQry)
      pstmt.setInt(1, puar)
      rs = pstmt.executeQuery()
      while (rs.next) {
        val bpp_value = rs.getInt("BUBP_Perm")
        val btc_value = rs.getInt("BUBP_To_CB")
        hmStkOrdInf.foreach(ele => {
          ele._2.foreach(saEnty => {
            saEnty.suppEntities.foreach({ supEnty =>
              bpp_value match {
                case 1 => supEnty.setBUBPPerm_=(true)
                case _ => supEnty.setBUBPPerm_=(false)
              }
              btc_value match {
                case 1 => supEnty.setBUBPToCB_=(true)
                case _ => supEnty.setBUBPToCB_=(false)
              }
            }) // End of supplier enty
          }) // End of article enty
        })
      }
    } catch {
      case sqlE: SQLException => {
        log.error("setBUBPPermValue Failed: ", sqlE)
      }
      case e: Throwable => {
        log.error(" Failed to run setBUBPPermValue ", e)
      }
    } finally {
      if (rs != null) rs.close()
      if (pstmt != null) pstmt.close()
    } //end of finally 
  } //end of setBUBPPermValue
  def histSalesData(params: StkOrdSelectedFilterEntity, hmStkOrdInf: HashMap[ArtVarGeb, ListBuffer[StkOrdArticleEntity]],con: Connection):ListBuffer[StkOrdHistoricalSalesEntity]=
  {
    var pstmt: PreparedStatement = null
    var rs: ResultSet = null
    var histSales = new ListBuffer[StkOrdHistoricalSalesEntity]
    var historicalSalesQueryy = ""
    var dcEnty = new ArrayBuffer[String]
        dcEnty = params.dcList
    val dcs=dcEnty.mkString(",")
     var date =new Date()
     val calender = new GregorianCalendar()
     calender.setFirstDayOfWeek(Calendar.MONDAY)
     calender.setMinimalDaysInFirstWeek(4)
     calender.setTime(params.DelDayUntil)
     var delWeekUntil = calender.get(Calendar.WEEK_OF_YEAR)
     calender.setTime(date)
     var cWeek = calender.get(Calendar.WEEK_OF_YEAR)-1
     calender.setTime(params.DelDayFrom)
     var cw = cWeek
     var delWeekFrom = calender.get(Calendar.WEEK_OF_YEAR)
     var cYear = calender.get(Calendar.YEAR)
    historicalSalesQueryy = """ WITH SALES_DATA AS
(
select a.YR,a.WEEK,a.ART_NR,a.VAR,a.GEBI_NR,a.DC,a.SALES from zb_avg_dc_sales a, ZB_TEMP_ARTVARGEBI b WHERE 1=1
and a.art_nr = b.art_nr
and b.var = a.var
and a.gebi_nr=b.gebi_nr
and YR= ? AND WEEK>= ?
UNION
SELECT a.YR,a.WEEK,a.ART_NR,a.VAR,a.GEBI_NR,a.DC,a.SALES from zb_avg_dc_sales a, ZB_TEMP_ARTVARGEBI b WHERE 1=1
and a.art_nr = b.art_nr
and b.var = a.var
and a.gebi_nr=b.gebi_nr
and a.yr=?
  AND WEEK BETWEEN ? AND ?
  )
  select YR,WEEK,ART_NR,VAR,GEBI_NR,DC,SUM(SALES) SALES
      from SALES_DATA where dc in (""" + dcs + """)
group BY YR,WEEK,ART_NR,VAR,GEBI_NR,DC
order  by 1, 2, 3,6 """
    // })
      try {
      log.debug("Query to get historical sales date:" + historicalSalesQueryy)
      pstmt = con.prepareStatement(historicalSalesQueryy)
      pstmt.setInt(1,cYear)
      pstmt.setInt(2,cWeek-5)
      pstmt.setInt(3,(cYear-1))
      pstmt.setInt(4,delWeekFrom-3)
      pstmt.setInt(5,delWeekUntil+2)
      rs = pstmt.executeQuery()
      while (rs.next) {
        var sales = new StkOrdHistoricalSalesEntity(rs.getInt("yr"),
            rs.getInt("week"),
            rs.getInt("art_nr"),
            rs.getInt("var"),
            rs.getInt("gebi_nr"),
            rs.getInt("dc"),
            rs.getInt("sales")
            )
        histSales.append(sales)
        log.info("fffffffffff3")
        log.info("valuessss"+sales)
       
    }} catch {
      case sqlE: SQLException => {
        log.error("historicalSalesData Failed: ", sqlE)
      }
      case e: Throwable => {
        log.error(" Failed to run historicalSalesData ", e)
      }
    } finally {
      if (rs != null) rs.close()
      if (pstmt != null) pstmt.close()
     // if(con!=null) con.close()
    } //end of finally
       
histSales
  }
  /* SQL Queries */
  
  val bubpPermQry = """ 
                     select nvl(PERM_PREIS_KZ,0) BUBP_Perm, nvl(kz_ek_preis_pflege,0) BUBP_To_CB
                            from zb_eksg_xd 
                            where eksg = ?
                    """
  
  val dcHierLfdQury = "select hier_lfd_dc from LI_HIER_KOND_PFL_REST_DAT  where lief_nr=?"

 /**
  * To get the header query based on the given filter criteria 
  * This is to get the data from the transaction tables. It means,
  * to get the existing orders which are in new status.
  */
  def getDelDayOrdQryHead(filterParams: StkOrdSelectedFilterEntity):String = {  	
			val result = """

										   SELECT
											 zb.tid            as tid			  --- primary key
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
                                            ,trunc(zb.liefer_dat)     as delDay          --Delivery DAy
                                            ---DC entity
                                            ,zb.lager_lief_nr  as dcSuppNr        --DC/Lager Nr
                                            ---supplier entity
                                            ,zb.lief_nr          as suppNr         --supplier 
                                            FROM 
                                                   zb_bestellung zb
                                                   ,zb_lief_bestellung zlb
                                                   ,li_lieferant ll
                                              WHERE 1               = 1   
											  AND	zb.tid          = zlb.tid
                                              ANd  zb.lief_nr       = ll.lief_nr
                                              AND  zb.BESTELL_TYP   = 'STOC' 
                                              AND (UPPER(zlb.artikel_status) != 'CLO' OR zlb.artikel_status IS NULL)
				"""
				
		result
  }//end of getDelDayOrdQryHead

  
   /*
 	*  check  is there an articles exists for an order other than the selected articles in the filer.
 	*  user will be warned if this query return count greater than 0 
 	*/
    def getOrdExistsHeadQuery():String = {  	
			val result = """
                             SELECT  ZLB.ART_NR  as artNr
                                    ,ZLB.VAR     as var 
                                    ,ZLB.GEBI_NR as gebiNr
                                FROM 
                                 ZB_BESTELLUNG ZB
                                ,ZB_LIEF_BESTELLUNG ZLB
                                WHERE 1               = 1   
                                AND   ZB.TID          = ZLB.TID
                                AND   ZB.BESTELL_TYP   = 'STOC'
						        AND   ZB.BESTELL_STATUS in('NEW')
                                AND   ZLB.BESTELL_NR IN 
				"""
 	result
  }//end of getOrdExistsHead  
  
  
 /*
  * Query to get sperr status and artvargebi and supplier and validitity
  */
  val artSuppSperrStatusQryOld =
	  			"""
                             select sperr.art_nr       as artNr
                                   ,sperr.var         as varNr
                                   ,sperr.gebi_nr     as gebiNr
                                   ,sperr.lief_nr     as  suppNr
                                   ,sperr.sperr_stat  as sperrStatus
                                   ,sperr.gueltig_ab  as validFrom
                                   ,sperr.gueltig_bis as validUntil
                            from zb_temp_artvargebi_supp sperr
	  			""" 
  
  
 /*
  * Query to get the sperrStatus
  */
  val artSuppSperrStatusQry =
    					/*
	  					 * consider the hierlfd .IF not exists fall back on group.  
	  					 */
	  					"""
                        select sperrStatus from 
                        (  select sperr.sperr_stat as sperrStatus
                            from zb_temp_artvargebi_supp sperr
                            where   1               = 1  
                            AND sperr.art_nr        = ? 
                            AND sperr.var           = ?
                            AND sperr.gebi_nr       = ?
                            AND sperr.lief_nr       = ?
                            AND trunc( ? ) BETWEEN trunc(sperr.gueltig_ab) AND  trunc(sperr.gueltig_bis)
                            order by hier_lfd desc 
                          )   where  rownum < 2

	  					"""
//			    /*
//			     * remove later 
//			     */
//    
//	  				"""
//                             select sperr.sperr_stat as sperrStatus
//	  						from zb_temp_artvargebi_supp sperr
//                			where   1               = 1  
//                			AND sperr.art_nr        = ? 
//                			AND sperr.var           = ?
//                			AND sperr.gebi_nr       = ?
//                			AND sperr.lief_nr       = ?
//                			AND trunc( ? ) BETWEEN trunc(sperr.gueltig_ab) AND  trunc(sperr.gueltig_bis)
//                			--AND (  sperr.hier_lfd =0 OR  sperr.hier_lfd IN (SELECT zv.hier_lfd FROM zb_vl zv WHERE  zv.kz_aktiv =1  ) ) 
//                		   --  AND sperr.sperr_stat   <=2
//	  			""" 
    
 /*
  * TO get bubp parameter 
  */
   /*
   * to get supplier moq details
   */
  val artSuppMoqQuery = """
    select * from zb_avg_supplier_moq
    """
  val bubpParamQuery = """
						SELECT bew_bubp as bubpParam
	  					FROM li_lts_bewertung_ek_preis
	  					WHERE 1               = 1   
	  					AND lief_nr = ?
	  					AND trunc( ? ) between trunc(gueltig_ab) and trunc(gueltig_bis)
					"""
    
 /*
  * TO get bubp price
  */
  val artSupMOQQuery = """
    
    select moq from zb_avg_supplier_moq where 1=1
    and  art_nr  = ?
		and  var     = ?
		and  gebi_nr = ?
		and  lief_nr = ?
    
    """
   val qryForUpdateSuppMoqDetails = """
    update zb_avg_supplier_moq set moq=?,letz_aend_dat=?,aend_pers_nr=?
                  where ART_NR = ? 
                  and VAR = ?
                  and GEBI_NR =?
                  and LIEF_NR = ?
   """
    val qry4InSupplierMoq = """
    insert into zb_avg_supplier_moq(             
                ART_NR                
               ,VAR                    
               ,GEBI_NR                
               ,LIEF_NR              
               ,MOQ                              
               ,ERST_PERS_NR   
               ,ERST_DAT               
               ,AEND_PERS_NR  
               ,LETZ_AEND_DAT 
               
               )
               
                 values  (
                ?
               ,?
               ,?
               ,?
               ,?
               ,?
               ,?
               ,?
               ,?
               
               )
    """
    
  val bubpPriceQueryOld = """
						select  stgrp_eur  as bubpPrice 
	  					from MA_VAR_LIEF_DAT
	  					where 1               = 1    
	  					and  art_nr  = ?
	  					and  var     = ?
	  					and  lief_nr = ?
	  					and trunc( ? ) between trunc(gueltig_ab) and trunc(gueltig_bis)
		"""

 /*
  * TO get bubp price
  */
  val tempCalcBUBPQuery = """
  			insert all into  zb_temp_calc_bubp 
			select ma.art_nr
			      ,ma.var 
			      ,ma.lief_nr
			      ,ma.stgrp_eur   
			      ,ma.gueltig_ab
			      ,ma.gueltig_bis
			from  ma_var_lief_dat ma ,zb_temp_artvargebi tmp
			where 1               = 1   
	  		and ma.art_nr       = tmp.art_nr
			and ma.var          = tmp.var 
			--and trunc( sysdate ) between ma.gueltig_ab and ma.gueltig_bis    ---QC15384
		"""    
    
    
 /*
  * TO get bubp price
  */
  def  getTempArtVarGebiSuppQuery(): String  = {
    
        val result = """
  				insert  all into  zb_temp_artvargebi_supp 
				select 
				 ma.art_nr
				,ma.var 
				,ma.gebi_nr 
				,ma.lief_nr
				,ma.sperr_stat
				,ma.hier_lfd 
				,ma.gueltig_ab
				,ma.gueltig_bis
				 from ma_hier_var_gebi_lief_dat ma
				      ,zb_temp_artvargebi zta
				where   1               = 1  
	  			AND  ma.art_nr       = zta.art_nr 
				AND ma.var           = zta.var 
				AND ma.gebi_nr       = zta.gebi_nr 
				--AND trunc(sysdate) BETWEEN ma.gueltig_ab AND  ma.gueltig_bis
	  		    AND (  ma.hier_lfd =0 OR  ma.hier_lfd IN (SELECT zv.hier_lfd FROM zb_vl zv WHERE  zv.kz_aktiv =1  ) ) 
	  			AND ma.sperr_stat   <=2
                AND  not exists  (SELECT zl.lief_nr from zb_laeger zl  where zl.lief_nr = ma.lief_nr)
                AND  not exists  (SELECT ats.wert_von  from am_t_steuerung ats  
                                  where to_number(wert_von) = ma.lief_nr
                                    and  upper(dg_name) like '%MDL%'
                                 )
 """   
	 result   			
  } 			

/*
  * insert the available quantity information into temp table "zb_temp_availqty"
  */
  val availQtyInsQuery = """
  				   insert all into zb_temp_availqty 
	  			   select  zlb.art_nr
			       ,zlb.var 
			       ,zlb.gebi_nr
			       ,zb.lager_lief_nr
			       ,zlb.liefer_menge
			       ,zlb.bestell_menge
			       ,zlb.verteilte_menge
			       ,zlb.artikel_status
			       ,zb.liefer_dat
		  		   ,zb.projekt_xd_id     
			       FROM     zb_bestellung zb
			          ,zb_lief_bestellung zlb
			          ,zb_temp_artvargebi zta
			            WHERE 1                = 1   
			            AND zb.tid             = zlb.tid
			            AND zb.bestell_typ     = 'STOC' 
			            AND zb.bestell_status  = 'EXP'
			            and zlb.art_nr         = zta.art_nr
			            and zlb.var            = zta.var
			            and zlb.gebi_nr        = zta.gebi_nr
	  		"""       
    
    
    
    
  /*
  * TO get bubp price
  */
  val bubpPriceQuery = """
					SELECT *
  FROM (SELECT   mvld.stgrp_eur AS bubpprice
            FROM li_lts_bewertung_ek_preis ll,
                 ma_var_lief_dat mvld                  ---ma_var_lief_dat mvld
           WHERE 1 = 1
             AND ll.lief_nr = mvld.lief_nr
             AND mvld.art_nr = ?
             AND mvld.var = ?
             AND mvld.lief_nr = ?
             AND TRUNC (?) BETWEEN TRUNC (ll.gueltig_ab)
                                         AND TRUNC (ll.gueltig_bis)
             AND (CASE
                   WHEN (ll.bew_bubp = 1)
                    THEN TRUNC (?)
                   WHEN (ll.bew_bubp = 2 AND mvld.stgrp_eur IS NOT NULL)
                    THEN TRUNC (?)
                   ELSE TRUNC (?)
                  END
                 ) BETWEEN TRUNC (SYSDATE) AND TRUNC (mvld.gueltig_bis)
        ORDER BY mvld.gueltig_ab)
WHERE 1 = 1 AND ROWNUM < 2
					"""

  /*
  * TO get bubp price
  */
  val defBUBPParamQuery = """
			      	SELECT to_number( text )  as bubpDefParam
			          FROM li_text
			         WHERE module  = 'LM501F11'
			           AND arg1    = 'DEFAULT_BUBP'
			           AND lang_id = 'GER'
			           AND ROWNUM  = 1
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
                          and trunc(sysdate) between trunc(rv.gueltig_ab) and trunc(rv .gueltig_bis) 
                          and ROWNUM < 2 
	  			""" 
//	  				"""
//	  					SELECT hier_lfd as hierLfd
//	  					FROM zb_vl 
//	  					WHERE 1               = 1    
//	  					AND kz_aktiv =1
//	  					ANd  ROWNUM < 2
//
//	  				"""

 /*
  * Query to get "On Order Quantity" for the article and DC
  */
  val onOrdersQtyQuery =
    
	  		"""
	  			select a.onOrdQty1, b.onOrdQty3 from
                (  SELECT nvl(sum ( decode(nvl(zta.LIEFER_MENGE,0), 0, (nvl(zta.BESTELL_MENGE, 0) - nvl(zta.VERTEILTE_MENGE, 0)), (nvl(zta.LIEFER_MENGE, 0) - nvl(zta.VERTEILTE_MENGE, 0))) ),0)
                        as onOrdQty1
                    
                    FROM      zb_temp_availqty zta
                    WHERE 1               = 1   
                    AND  ( zta.artikel_status in ( 'EXP','QU_UPD','PR_UPD','WWS') or zta.artikel_status is null )
                    AND     ( zta.liefer_dat <=  TRUNC(sysdate) ) 
                    AND zta.art_nr        = ? 
                    AND zta.var           = ? 
                    AND zta.gebi_nr       = ? 
                    AND zta.lager_lief_nr  = ?
    				AND zta.projekt_xd_id  = ?	
                )  a,
          
                (  SELECT    nvl(sum ( decode(nvl(zta.LIEFER_MENGE,0), 0, (nvl(zta.BESTELL_MENGE, 0) - nvl(zta.VERTEILTE_MENGE, 0)), (nvl(zta.LIEFER_MENGE, 0) - nvl(zta.VERTEILTE_MENGE, 0))) ),0)
                        as onOrdQty3
                    FROM       zb_temp_availqty zta
                    WHERE 1               = 1   
                    AND  ( zta.artikel_status in ( 'EXP','QU_UPD','PR_UPD','WWS') or zta.artikel_status is null )
                    AND     ( zta.liefer_dat >  TRUNC(sysdate) )  
                    AND zta.art_nr        = ? 
                    AND zta.var           = ? 
                    AND zta.gebi_nr       = ? 
                    AND zta.lager_lief_nr  = ?
    				AND zta.projekt_xd_id  = ?	
    
           		) b 
	  	"""
    
//      /*
//      * This need to be remove later if we  use temp table 
//      */
//	  """
//				select a.onOrdQty1, b.onOrdQty3 from
//	  			(  SELECT /*+ index(zb ZB_BEST_IDX16)  */ nvl(sum ( decode(zlb.LIEFER_MENGE, NULL, (nvl(zlb.BESTELL_MENGE, 0) - nvl(zlb.VERTEILTE_MENGE, 0)), (nvl(zlb.LIEFER_MENGE, 0) - nvl(zlb.VERTEILTE_MENGE, 0))) ),0)
//	  					as onOrdQty1
//           			
//	  				FROM       zb_bestellung zb
//	  						,zb_lief_bestellung zlb
//           			WHERE 1               = 1   
//	  				AND zb.tid           = zlb.tid
//           			AND   zb.BESTELL_TYP   = 'STOC' 
//	  				AND   zb.bestell_status = 'EXP'
//	  				AND  ( ZlB.artikel_status in ( 'EXP','QU_UPD','PR_UPD') or ZlB.artikel_status is null )
//           			AND     ( zb.liefer_dat <=  TRUNC(sysdate) ) 
//           			AND zlb.art_nr        = ? 
//           			AND zlb.var           = ? 
//           			AND zlb.gebi_nr       = ? 
//           			AND zb.lager_lief_nr  = ?
//           		)  a,
//          
//         		(  SELECT   /*+ index(zb ZB_BEST_IDX16 )  */  nvl(sum ( decode(zlb.LIEFER_MENGE, NULL, (nvl(zlb.BESTELL_MENGE, 0) - nvl(zlb.VERTEILTE_MENGE, 0)), (nvl(zlb.LIEFER_MENGE, 0) - nvl(zlb.VERTEILTE_MENGE, 0))) ),0)
//	  					as onOrdQty3
//           			FROM       zb_bestellung zb
//	  						  ,zb_lief_bestellung zlb
//           			WHERE 1               = 1   
//	  				AND zb.tid           = zlb.tid
//           			AND   zb.BESTELL_TYP   = 'STOC' 
//	  				AND   zb.bestell_status = 'EXP'
//	  				AND  ( ZlB.artikel_status in ( 'EXP','QU_UPD','PR_UPD') or ZlB.artikel_status is null )
//           			AND     ( zb.liefer_dat >  TRUNC(sysdate) )  
//           			AND zlb.art_nr        = ? 
//           			AND zlb.var           = ? 
//           			AND zlb.gebi_nr       = ? 
//           			AND zb.lager_lief_nr  = ?
//           ) b 
//	"""

  /*
   * Query to get "Available Quantity" for the article and DC
   */
   val availableQtyQueryOld = 
	   	"""
			SELECT   
	   			 zlb.BESTELL_MENGE   as "OrdQty"
	   			,zlb.LIEFER_MENGE    as "PhyQty"
	   			,zlb.VERTEILTE_MENGE as "distQty"
			FROM       zb_bestellung zb
			        ,zb_lief_bestellung zlb
			WHERE 1               = 1   
	   		AND zb.tid           = zlb.tid
			AND   zb.BESTELL_TYP   = 'STOC' 
	   		AND   zb.bestell_status = 'EXP'
			AND   zlb.artikel_status = 'GRE' 
			AND zlb.art_nr        = ? 
			AND zlb.var           = ? 
			AND zlb.gebi_nr       = ? 
			AND zb.lager_lief_nr  = ?
	   	"""    
    
  /*
   * Query to get "Available Quantity" for the article and DC
   */
   val availableQtyQuery = 
	   		"""
		    SELECT  nvl(sum ( decode(nvl(a.LIEFER_MENGE,0), 0, (nvl(a.LIEFER_MENGE, 0) - nvl(a.VERTEILTE_MENGE, 0)), (nvl(a.LIEFER_MENGE, 0) - nvl(a.VERTEILTE_MENGE, 0))) ),0)
                      as   availQty
            FROM      zb_temp_availqty a 
            WHERE 1               = 1   
            AND a.artikel_status = 'GRE' 
            AND a.art_nr         = ? 
            AND a.var            = ? 
            AND a.gebi_nr        = ? 
            AND a.lager_lief_nr  = ?
      		AND a.projekt_xd_id  = ?	
	   		"""

//     /*
//      * This need to be remove later if we  use temp table 
//      */
//     """
//			SELECT /*+ index(zb ZB_BEST_IDX16) */ nvl(sum ( decode(zlb.LIEFER_MENGE, NULL, (nvl(zlb.BESTELL_MENGE, 0) - nvl(zlb.VERTEILTE_MENGE, 0)), (nvl(zlb.LIEFER_MENGE, 0) - nvl(zlb.VERTEILTE_MENGE, 0))) ),0)
//			          as   availQty
//			FROM       zb_bestellung zb
//			        ,zb_lief_bestellung zlb
//			WHERE 1               = 1   
//	   		AND zb.tid           = zlb.tid
//			AND zb.BESTELL_TYP     = 'STOC' 
//	   		AND zb.bestell_status  = 'EXP'
//			AND zlb.artikel_status = 'GRE' 
//			AND zlb.art_nr         = ? 
//			AND zlb.var            = ? 
//			AND zlb.gebi_nr        = ? 
//			AND zb.lager_lief_nr   = ?
//    """
    
 /*
  * Query tO get MOQ and FACTOR for the  article and DC
  */
  val artDCMOQFactorQuery = """
						SELECT 
	  				 	 miab_menge as moq
       					,vielf_kz as factor 	
	  					FROM ma_hier_var_ek_gebi_lief_dt mh                                                 
						WHERE 1               = 1   
	  					AND	(   mh.hier_lfd =0 OR  
	  							mh.hier_lfd IN (SELECT hier_lfd FROM zb_vl WHERE  kz_aktiv =1  ) 
				      		) 
						AND mh.art_nr        = ?                                                                     
						AND mh.var           = ?                                                                     
						AND mh.gebi_nr       = ?                                                                     
						AND mh.lief_nr       = ?     
	  					AND trunc(sysdate) between trunc(mh.gueltig_ab) and  trunc(mh.gueltig_bis)                                                                 
					"""
 /*
  * Query tO get MOQ and FACTOR for the  article and Supplier
  */
  val artSuppMOQFactorQuery = """
			   select   nvl(mhve.miab_menge,1) AS moq
				         ,nvl( mhve.vielf_kz,1)  AS isMultiple 
				 from ma_hier_var_ek_gebi_lief_dt mhve
				where 1               = 1      
	  			  and	trunc(sysdate) between trunc(mhve.gueltig_ab) and  trunc(mhve.gueltig_bis) 
	  			  and 	(   mhve.hier_lfd =0 OR  
	  							mhve.hier_lfd IN (SELECT hier_lfd FROM zb_vl WHERE  kz_aktiv =1  ) 
				      		) 
				  and  art_nr  = ?
				  and  var     = ?
				  and  gebi_nr = ?
				  and  lief_nr =  ?
          ORDER BY mhve.hier_lfd DESC
			"""  
  val artSuppPalFactorQuery = """
		   select   pal_faktor AS palFactor
				         
				 from zb_palfaktor
				where 1               = 1      
				  and  art_nr  = ?
				  and  var     = ?
				  and  gebi_nr = ?
				  and  lief_nr = ?
			"""  
    
  /**
   * To get the complete Query for transaction tables based on filter criteria.	
   */
    def getDelDayOrdCmplQry(filterParams: StkOrdSelectedFilterEntity, blnRep: Boolean,conWhereClause:String): String = {
  	var resultQuery = ""
  	if(filterParams == null) return resultQuery
  	if(filterParams != null) {  	
  		resultQuery = (getDelDayOrdQryHead(filterParams) + filterParams.getDelDayOrdParamWhereClause(blnRep) +conWhereClause)  	  		
  		
  	} else { 
  	  //resultQuery = (getArtDCStQueryHeaderForReresh(filterParams, saEnty) + filterParams.getParamWhereClause + artDCStFilterQueryTail)
  	}
  	resultQuery
   } //end of getArtDCSuppOrdCmplQry

  def getSixWeeksReportArticlesQuery(filterParams: StkOrdSelectedFilterEntity): String = {
	  val result = new StringBuilder("""
	     SELECT  pa.projektartikel_xd_id ,
           pa.sortierung "S/G",
           pa.art_nr "ART.-No.",
           pa.var "Var",
           pa.ek_gebi_nr "Bdle",
           ma.art_bez "Description",
           mv.sorten_text "SortText",
           mv.groessen_text "SizeText",
           mbb.gebi "CBB",
           TO_CHAR (ma.um4_whg) || '/' || ma.um4_wg || '/' || ma.um4_wug "merchandiseGroup",
           pa.projekt_name "assortment",
           pa.vk_gebi_nr,
           msb.gebi "CSB"
	    FROM (SELECT g.eksg, p.projekt_name,x.projektartikel_xd_id, art_nr, var, gebi_nr ek_gebi_nr,
	                 zb300k01.get_vk_gebi_nr (x.art_nr, x.var, x.gebi_nr) vk_gebi_nr, sortierung
	            FROM zb_projektartikel_xd x, zb_projekte_xd p, zb_eksg_xd g
	           WHERE p.projekt_xd_id = x.projekt_xd_id
	             AND g.eksg_xd_id = p.eksg_xd_id
	             AND TRUNC (SYSDATE) BETWEEN x.gueltig_ab AND x.gueltig_bis
	             AND TRUNC (SYSDATE) BETWEEN p.zeitr_von AND p.zeitr_bis""")
	  /*
		--AND g.eksg = 165
		--AND p.projekt_xd_id = 1000000103
		--AND nvl(x.sortierung,0) = 1240
		--AND x.art_nr = 778002
		*/
  	if(filterParams.puar != 0) {
	  result.append("\nAND g.eksg = ? ")
	}
    if(filterParams.projektID != 0) {
      result.append("\nAND p.projekt_xd_id = ? ")
    }
    if(filterParams.sgNr != null && !filterParams.sgNr.trim().equals("")) {
      result.append("\nAND nvl(x.sortierung,0) in( " + UFMUtils.doSplit(filterParams.sgNr) + " ) ")
    }
    if(filterParams.artNr != null && !filterParams.artNr.trim().equals("")) {
      result.append("\nAND x.art_nr in( " + UFMUtils.doSplit(filterParams.artNr) + " ) ")
    }
	  
	  result.append("""
	         ) pa,
	         ma_ww_dat ma,
	         ma_var_dat mv,
	         ma_gebinde mbb,
	         ma_gebinde msb
	   WHERE 1 = 1
	     AND ma.art_nr = pa.art_nr
	     AND TRUNC (SYSDATE) BETWEEN ma.gueltig_ab AND ma.gueltig_bis
	     AND mv.art_nr = pa.art_nr
	     AND mv.var = pa.var
	     AND TRUNC (SYSDATE) BETWEEN mv.gueltig_ab AND mv.gueltig_bis
	     AND mbb.art_nr = pa.art_nr
	     AND mbb.gebi_nr = pa.ek_gebi_nr
	     AND mbb.kz_ek = 1
	     AND msb.art_nr = pa.art_nr
	     AND msb.gebi_nr = pa.vk_gebi_nr
	     AND msb.kz_vk = 1
	  ORDER BY  pa.projekt_name, pa.art_nr, pa.var, pa.ek_gebi_nr
	  """)
	  result.toString()
  }
  
  def getSixWeeksReportStoreQuantitiesQuery(filterParams: StkOrdSelectedFilterEntity): String = {
  	val result = new StringBuilder("""
		SELECT 
  			lager_lief_nr, 
  			bestell_dat OrderDate, 
  			art_nr, var, 
  			ek_gebi_nr, 
  			projektartikel_xd_id, 
  			subsys_art_nr,
  			SUM (soll_menge_1) "BuyingStoreWish"
		FROM (SELECT  DISTINCT
  					s.lager_lief_nr, 
  					s.hier_lfd, 
  					s.bestell_dat, 
  					s.liefer_dat, 
  					sa.tid,
                    sa.art_nr, 
  					sa.var, 
  					sa.gebi_nr ek_gebi_nr, 
  					sa.projektartikel_xd_id,
                    sa.subsys_art_nr, sa.soll_menge_1
                  FROM zb_bestellung s, zb_bkz_verteilung sa, zb_eksg_xd puar
                    WHERE s.tid = sa.tid
                      AND puar.eksg_xd_id = s.eksg_xd_id
                      AND s.bestell_dat BETWEEN TRUNC (SYSDATE-35)  AND TRUNC (SYSDATE)""")
  	/*
                      --AND puar.eksg = 165
                      --AND s.projekt_xd_id = 1000000103
                      --AND s.lager_lief_nr = 85591
                      --AND sa.art_nr = 778002
                      --AND sa.subsys_art_nr = 76096
   */
	if(filterParams.puar != 0) {
	  result.append("\nAND puar.eksg = ? ")
	}
    if(filterParams.projektID != 0) {
      result.append("\nAND s.projekt_xd_id = ? ")
    }
    if(filterParams.dcNr != null && !filterParams.dcNr.trim().equals("")) {
      result.append("\nAND s.lager_lief_nr in( " + UFMUtils.doSplit(filterParams.dcNr) + " ) ")
    }
    if(filterParams.artNr != null && !filterParams.artNr.trim().equals("")) {
      result.append("\nAND sa.art_nr in( " + UFMUtils.doSplit(filterParams.artNr) + " ) ")
    }
    if(filterParams.subSysNr != null && !filterParams.subSysNr.trim().equals("")) {
      result.append("\nAND sa.subsys_art_nr in( " + UFMUtils.doSplit(filterParams.subSysNr) + " ) ")
    }
  	
    result.append("""              
		AND sa.soll_menge_1 IS NOT NULL)
	GROUP BY 
		lager_lief_nr, bestell_dat, art_nr, var, ek_gebi_nr, projektartikel_xd_id, subsys_art_nr
  	""")
  	
  	result.toString()
  }
  
  
 /**
  * To get the complete Query for transaction tables based on filter criteria.	
  */
  def getArtSuppCmplQry(filterParams: StkOrdSelectedFilterEntity, saEnty: StkOrdSelectedFilterEntity = null): String = {
  	var resultQuery = ""
    var resultQuery1 = ""
  	if(filterParams == null) return ""
  	if(saEnty == null) {  	
  		resultQuery1  = (getArtSuppQryHead(filterParams) + filterParams.getArtSuppParamWhereClause  )  	  		
  	} else { 
  	  //resultQuery = (getArtDCStQueryHeaderForReresh(filterParams, saEnty) + filterParams.getParamWhereClause + artDCStFilterQueryTail)
  	}
  	resultQuery1
  }//end of getArtSuppCmplQry

  /*
   * where clause for generating storereport. Fetches the orders for the past 14 days 
   */
   val storeRepConstantWhereClause = 
	   		"""
	   			and zb.bestell_status = 'EXP'
	   			and   trunc (zb.bestell_dat) between trunc(sysdate-14) and  trunc(sysdate -1)
	   		""" 

 /*
  * where clause for order fetching 
  */
   val DelDayOrdConstantWhereClause = "	 AND zb.BESTELL_STATUS in('NEW') " 

  /*
   * Prepare all valid DC's from the "IN MEMORY DATA"  
   */
   //val validDCList = getValidDCList()
   def getValidDCList():String = {
	     
	       val dcDBList = new StringBuffer()
	       val dcMD = RootApp.proxyMD.getDCInfoMap()
	       dcMD.foreach(eleDC => {
		    	  	dcDBList.append(eleDC._2.dcNr.toString()+",")
		      	})
		      	
		      /* deleting last character "," from the 	orders StringBuffer */
		   if(dcDBList != null && dcDBList.length() > 0  ) {
			 dcDBList.deleteCharAt(dcDBList.lastIndexOf(","))
		   } 	      	
	       log.debug("Valid DC'S List "+dcDBList.toString())
		   dcDBList.toString() 
	   
   }// end of getValidDCList			  
     
 /**
  * Query to get the supplier information for the given articles.
  */
   def getArtSuppQryHead(filterParams: StkOrdSelectedFilterEntity):String = {  	
			val result = 		
						"""
									SELECT   distinct
									lief.art_nr             AS artNr
									,lief.var               AS varNr 
									,lief.gebi_nr           AS gebiNr
									,li.lief_nr             AS suppNr 
									,upper(li.match_name)   AS suppName
									FROM li_lieferant li,  
									li_allg liallg,  
									ma_var_gebi_lief lief,  
									ma_gebinde gebi, 
									zb_temp_artvargebi_supp  sperr, -----ma_hier_var_gebi_lief_dat sperr 
									zb_temp_artvargebi  zta
									WHERE 1               = 1   
									AND   gebi.art_nr        = lief.art_nr 
									AND gebi.gebi_nr       = lief.gebi_nr 
									AND gebi.kz_ek         = 1 
									
									AND lief.lief_nr       = liallg.lief_nr 
									AND lief.lief_nr       = li.lief_nr 
									AND liallg.loesch_kz   = 0 
									
									AND lief.art_nr        = sperr.art_nr 
									AND lief.var           = sperr.var 
									AND lief.gebi_nr       = sperr.gebi_nr 
									AND lief.lief_nr       = sperr.lief_nr 

									AND lief.art_nr        = zta.art_nr 
									AND lief.var           = zta.var 
									AND lief.gebi_nr       = zta.gebi_nr 
									
									AND not exists  (SELECT zl.lief_nr from zb_laeger zl  where zl.lief_nr = li.lief_nr)
									-- AND trunc(sysdate) BETWEEN liallg.gueltig_ab AND liallg.gueltig_bis   ---QC15320
									-- AND trunc(sysdate) BETWEEN sperr.gueltig_ab AND  sperr.gueltig_bis    ---QC15320
									AND sperr.sperr_stat   <=2
									"""
	  result
    }//end of getArtDCSuppQryHead  
  
  /*
   *Group by clause for the suppplier information
   */
    val artSuppGroupByClause = """
				group by     lief.art_nr            
                   ,lief.var               
                   ,lief.gebi_nr           
                   ,li.lief_nr             
                   ,li.match_name          
                   ,mhve.miab_menge        
                   ,mhve.vielf_kz          
                   ,sperr.sperr_stat  
--                   ,price.stgrp_eur  
                   --,liallg.gueltig_ab
                   --,liallg.gueltig_bis 
                   --,sperr.hier_lfd
                   --,liallg.lief_art                                                                   
			"""
	
val query4ArtDCSperrStatus = """
			select null as val  from dual where 1=1 
								and exists ( 	select 1 
								 from ma_hier_zuord_lief_dat ma
				      ,zb_temp_artvargebi zta
				where   1               = 1  
	  			AND  ma.art_nr       = zta.art_nr 
                AND  exists  (SELECT zl.lief_nr from zb_laeger zl  where zl.lief_nr = ma.lief_nr)
  				AND ma.art_nr       			= ?
  				AND to_number(ma.lief_nr)       = ?
  								AND ma.hier_lfd      = ? 
				AND trunc(?) BETWEEN trunc(ma.gueltig_ab) AND  trunc(ma.gueltig_bis)
				  				 
				  ) 
 """        

		var queryDailyArticlesQuantities = """
			SELECT
			    zb.lager_lief_nr, 
			    zb.liefer_dat,
			    zlb.art_nr,
			    zlb.var ,
			    zlb.gebi_nr,
                                                    sum(case when zlb.artikel_status is null then zlb.bestell_menge else 0 end) q_new,
                                                    sum(case when zlb.artikel_status in ('EXP','QU_UPD','PR_UPD', 'ADD', 'PR_QU_UPD','WWS') then zlb.bestell_menge else 0 end) q_ord
			FROM
			    zb_bestellung zb,
			    zb_lief_bestellung zlb
			WHERE 1                = 1   
			    and zb.tid             = zlb.tid
			    and zb.bestell_typ     = 'STOC'
                                                    and (zlb.artikel_status is null
                                                                OR zlb.artikel_status in ('EXP','QU_UPD','PR_UPD', 'ADD', 'PR_QU_UPD','WWS'))
				and zb.liefer_dat between ? and ?
				and zb.lager_lief_nr in(<PLACEHOLDER_LAGER_LIEF_NR>) 
			GROUP BY     
			    zb.lager_lief_nr,
			    zb.liefer_dat,
			    zlb.art_nr,
			    zlb.var ,
			    zlb.gebi_nr
			"""

   /* The method is to log the prepared stock order entities information 
	* Call this method to log complete entity information for debug 
	*/
 	def debugInfo(hmStkOrdArtEntities: HashMap[ArtVarGeb,StkOrdArticleEntity]) = {
	 	hmStkOrdArtEntities.foreach(artEnt => {
	 	  log.debug("==================Start Debug Information=======================================")
	 	  log.debug("Artikel Entity:-"+" art_nr:"+artEnt._2.artNr+" var:"+artEnt._2.varNr+" gebi_nr:"+artEnt._2.gebiNr+" subSysNr:"+artEnt._2.subSysNr+" kgpiece:"+artEnt._2.isKg +" ProjectID:"+artEnt._2.projektId)
	 	  artEnt._2.suppEntities.foreach(suppEnt => {
	 	    log.debug("\t Supplier Entity:-"+" suppNR:"+suppEnt.suppNr+" suppName:"+suppEnt.suppName+" isMultiple:"+suppEnt.isMultiple)
	 	  })
	 	  artEnt._2.dcEntities.foreach(dcEnt => {
	 	    log.debug("\t DC Entity:-"+" dcNR:"+dcEnt.dcSuppNr+" dcName:"+dcEnt.dcName+" moq:"+dcEnt.moq+" remQty:"+dcEnt.remQty+" onOrdQty1:"+dcEnt.onOrdQty1+"onOrdQty3:"+dcEnt.onOrdQty3+" factor:"+dcEnt.factor+" hierLfd:"+dcEnt.hierLfd+" salesLineNr:"+dcEnt.salesLineNr)
	 	    dcEnt.delDayEntities.foreach(delDayEnt => {
	 	    log.debug("\t\t	DelDay Entity:-"+" DelDay:"+delDayEnt.delDay)
	 	     	delDayEnt.ordEntities.foreach(ordEnt =>{
	 	         log.debug("\t\t\t Order Entity:-"+" orderNr:"+ordEnt.ordNr+" DelDay:"+ordEnt.delDay+" ordDay:"+ordEnt.ordDay+
	 	             " Supplier:"+ordEnt.suppNr +" status:"+ordEnt.ordStatus+" ordQty:"+ordEnt.ordQty+" ufmPrice:"+ordEnt.ufmPrice+" BUBP:"+ordEnt.bubp+" TID:"+ordEnt.tid+"sperrStat:"+ordEnt.sperrStat)
	 	             if(ordEnt.suppEnty != null && ordEnt.artEnty != null)
	 	             log.debug(" suppEnty:"+ordEnt.suppEnty.suppNr+" ArtEnt:"+ordEnt.artEnty.artNr+" KG:"+ordEnt.artEnty.isKg)
	 	       })
	 	    })
	 	  })
	 	 log.debug("=====================End Debug Information=======================================")
	 	})
	}//end of debugInfo
  def doDeleteZeroQuantity() {
    val con = RootApp.datasource.getConnection()
    try {
      var stmt = con.createStatement()
      stmt.executeUpdate(querryDeleteZeroQuantity)
    } catch {
      case e: Exception => {
        log.error("Data delete operation of 0 quantity Articles has failed:" ,e)
        throw e
      }
    } finally {
      /* do finally operations */
      if (con != null) con.close()
    } //end of try
  }
  val querryDeleteZeroQuantity = """
	  delete zb_lief_bestellung where bestell_typ = 'STOC' and trunc(erst_dat) = trunc(sysdate) and bestell_menge=0 and NVL(artikel_status, 'NEW') = 'NEW'
	  """
	  
 /*To get STOC_FULLTEXT status */
  def getsortFullText(artNr:Int,varNr:Int): String = {
    val con = RootApp.datasource.getConnection()
    var pstmt: PreparedStatement = null
    var result: String = null
    try {
      getsortTextFull()
      getLangProcTemp()
      if(getsortTextFull()!="" && getLangProcTemp() != ""){
      var sortFullTextQueryforStoc="SELECT "+getsortTextFull()+" FROM ma_hier_var_prs_txt_dat WHERE "+getLangProcTemp()+sortFullTextQuery
      pstmt = con.prepareStatement(sortFullTextQueryforStoc)
      pstmt.setInt(1,artNr)
      pstmt.setInt(2,varNr)
      val rs = pstmt.executeQuery()
      if (rs.next()) {
        result = rs.getString(1)
      }
      if(rs !=null) rs.close()
    }
    }catch {
      case sqlE: SQLException => {
        log.error("getsortFullTextCheck() SQL operation is failed ")
        throw sqlE
      }
      case e: Throwable => {
        log.error("getsortFullTextCheck() operation is failed ")
        throw e
      }

    } finally {
      if (pstmt != null) pstmt.close()
      if (con != null) con.close()
    }
    result
  } // end of STOC_FULLTEXT
  
  var fullsorttext=""
   var processtemplan=""
  
   /*To get text fields required to display full sort text  */
  def getsortTextFull(): String = {
      var fulltextStr=RootApp.sortFullTextCheck(filterEntity)
      var finaltext=""
      if(fulltextStr!=null){
      var splitArray=fulltextStr.split("-")
      if(splitArray.length!=0){
      for(i<-3 until splitArray.length){
        if(i<splitArray.length-1){
         finaltext+=" nvl(text_feld"+splitArray(i)+", 'n.a') || ',' || "
        }
        else{
          finaltext+="nvl(text_feld"+ splitArray(i) +", 'n.a') "
        }
      }
      
         
      }
      
      fullsorttext=finaltext
      }
      
       finaltext
      
  } // end of the method
  
   
  /*To get language,process,template to display sort text  */
  def getLangProcTemp(): String = {
     
      var fulltextStr=RootApp.sortFullTextCheck(filterEntity)
      var finaltext=""
      if(fulltextStr!=null){
      var splitArray=fulltextStr.split("-")
      var language=""
      var process=0
      var template=0
      
      if(splitArray.length!=0 && splitArray.length>=2 ){
          language = splitArray(0)
          process =  splitArray(1).toInt
          template = splitArray(2).toInt
      }
        
          finaltext+=" prozess ="+process+" AND template_nr ="+template+" AND sprach_kz ='"+language.toUpperCase()+"' "
        
         
       processtemplan=finaltext
      }
       finaltext
      
  } // end of the method	 
  
  val sortFullTextQuery=""" 
    
    AND trunc(sysdate) BETWEEN gueltig_ab AND gueltig_bis
    AND ( art_nr, var ) IN (
        SELECT
            art_nr, var
        FROM
            zb_projektartikel_xd
        WHERE
            trunc(sysdate) BETWEEN gueltig_ab AND gueltig_bis
    )
    and art_nr in ( ?) 
    and var in ( ?)
    """

 }//end of class StkOrdGlue