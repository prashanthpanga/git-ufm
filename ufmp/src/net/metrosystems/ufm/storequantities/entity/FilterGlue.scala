
package net.metrosystems.ufm.storequantities.entity

import java.sql.{PreparedStatement, ResultSet, SQLException}

import scala.annotation.serializable
import scala.collection.mutable.ListBuffer

import net.metrosystems.base.persistence.DBGlue
import net.metrosystems.base.util.DateUtil
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.RootApp

@serializable 
class FilterGlue extends DBGlue[FilterDetailsEntity]{
  
 def defaultMapping = (rs: ResultSet) => new FilterDetailsEntity(
		 														 	 rs.getInt("_sl")
									                              
									                                ,Option(rs.getInt("_store"))
									                                ,null
									                                ,null
									                                
															 )
  def loadAll() = _load("",Nil)
  def load(id: Int) = _load("", List(id)).head  
  def save() = {}
  def save(entitiy: FilterDetailsEntity) = {}
  def update(entity: FilterDetailsEntity) = {}  
  val dateFormat = DateUtil.dateFormat
  
  
  
  def getCuttOffTimes ( puar:Int, saleLineNr:Int, storeHierLfd:String ):ListBuffer[String]= {
    val result = new ListBuffer[String]
    val con = RootApp.datasource.getConnection()
    var storePrst:PreparedStatement = null
    var isStoreExistPrst:PreparedStatement = null

    var rs: java.sql.ResultSet = null
    var isRs: java.sql.ResultSet = null
    try {
      
      log.debug(" puar:"+puar+" saleLineNr:"+saleLineNr+ " storeHierLfd:"+storeHierLfd)
	   isStoreExistPrst = con.prepareStatement(isStoreExceptionQuery.toString() )
	 
	   isStoreExistPrst.setInt(1,puar)
	   isStoreExistPrst.setInt(2,saleLineNr)
	   isStoreExistPrst.setInt(3,storeHierLfd.toInt)
       
	   isRs = isStoreExistPrst.executeQuery()
	   
       while (isRs.next()) {
         log.debug(" Count:"+isRs.getInt("cnt"))
	     if (isRs.getInt("cnt")  > 0  ) {
	       
	       
	       storePrst = con.prepareStatement(cutOffTimeWithStoreExceQuery.toString() )
	       
	       storePrst.setInt(1,puar)
	       storePrst.setInt(2,saleLineNr)
	       storePrst.setInt(3,storeHierLfd.toInt)
	       
	       rs = storePrst.executeQuery()
	       while (rs .next()) {
	       	  
	       				val cutOffTime1     = rs.getString("cutOffTime1")
	       				val cutOffTime2    	= rs.getString("cutOffTime2")

	       				result.append(cutOffTime1)
	       				result.append(cutOffTime2)
	       	} // end of while 
	       
	     }else {

	    	   storePrst = con.prepareStatement(cutOffTimeWithOutStoreExceQuery.toString() )

	           storePrst.setInt(1,puar)
		       storePrst.setInt(2,saleLineNr)

	           rs = storePrst.executeQuery()
		       
	           while (rs .next()) {
		       		       	val cutOffTime1     = rs.getString("cutOffTime1")
		       				val cutOffTime2    	= rs.getString("cutOffTime2")

		       				result.append(cutOffTime1)
		       				result.append(cutOffTime2)
	
		       	} // end of while 	       
	     } 
	   }// end of outer while 
   }catch {
    			case sqlE:SQLException => { 
				log.error("getCuttOffTimes() failed:" ,sqlE)
				//throw sqlE
		    	}
		    	case e:Exception => {
		 		log.error("getCuttOffTimes() failed:" ,e)
		    	}	
				//throw e
    }finally{
      if (isRs != null) isRs.close()
      if (rs != null) rs.close()
      if (con != null) con.close()
      if (storePrst != null) storePrst.close()
      if (isStoreExistPrst != null) isStoreExistPrst.close()
    }
    
    
    result
  } // end of getCuttOffTimes 
  
  
  
  
  ///  SQL Queries //
  
  
  
  val isStoreExceptionQuery = """
    
		  				select count(*) as cnt
						 from 
						ZB_EKSG_BEST_ENDE_XD a
						,ZB_EKSG_XD b
						, ( SELECT VL, VL as VL_PK, GUELTIG_AB, GUELTIG_AB as GUELTIG_AB_PK, GUELTIG_BIS, HIER_LFD, 
						                VL_BEZ, KZ_WWS, KZ_APPLIKATION, ERST_DAT, LETZ_AEND_DAT, ERST_PERS_NR, AEND_PERS_NR, LAND_SL, SPRACH_KZ   
						                FROM RT_VL2  WHERE  KZ_WWS != 899 
						                and (trunc(sysdate) between gueltig_ab and gueltig_bis) ) c 
						where 1=1 
						and a.eksg_xd_id =b.eksg_xd_id
						and b.eksg = ?
						and c.vl   = ?
		  				and a.hier_lfd_markt= ? 
    
    """
    
  
  
  
  val cutOffTimeWithStoreExceQuery = """
    
						    select  
						         best_ende_zeit1 as cutOffTime1
						        ,best_ende_zeit2 as cutOffTime2
						        
						 from 
						ZB_EKSG_BEST_ENDE_XD a
						,ZB_EKSG_XD b
						, ( SELECT VL, VL as VL_PK, GUELTIG_AB, GUELTIG_AB as GUELTIG_AB_PK, GUELTIG_BIS, HIER_LFD, 
						                VL_BEZ, KZ_WWS, KZ_APPLIKATION, ERST_DAT, LETZ_AEND_DAT, ERST_PERS_NR, AEND_PERS_NR, LAND_SL, SPRACH_KZ   
						                FROM RT_VL2  WHERE  KZ_WWS != 899 
						                and (trunc(sysdate) between gueltig_ab and gueltig_bis) ) c 
						where 1=1 
						and a.eksg_xd_id =b.eksg_xd_id
						and b.eksg = ?
						and c.vl   = ?
    					and a.hier_lfd_markt= ? 
    
    """
  
  
    
 val cutOffTimeWithOutStoreExceQuery = """
    
						    select 
						         best_ende_zeit1 as cutOffTime1
						        ,best_ende_zeit2 as cutOffTime2
						        
						 from 
						ZB_EKSG_BEST_ENDE_XD a
						,ZB_EKSG_XD b
						, ( SELECT VL, VL as VL_PK, GUELTIG_AB, GUELTIG_AB as GUELTIG_AB_PK, GUELTIG_BIS, HIER_LFD, 
						                VL_BEZ, KZ_WWS, KZ_APPLIKATION, ERST_DAT, LETZ_AEND_DAT, ERST_PERS_NR, AEND_PERS_NR, LAND_SL, SPRACH_KZ   
						                FROM RT_VL2  WHERE  KZ_WWS != 899 
						                and (trunc(sysdate) between gueltig_ab and gueltig_bis) ) c 
						where 1=1 
						and a.eksg_xd_id =b.eksg_xd_id
                        and a.hier_lfd_markt is null
						and b.eksg = ?
						and c.vl   = ?
    
    """    
  
    
}// end of StoreQtyArticleEntity 