package net.metrosystems.ufm.supplierassignment.entity

import java.sql.Connection
import net.metrosystems.ufm.common.calc.ArtVarGeb
import java.sql.CallableStatement
import java.sql.SQLException
import net.metrosystems.base.util.DateUtil
import java.util.Date
import net.metrosystems.base.web.RootApp
import net.metrosystems.base.util.UFMLogger.log
import scala.collection.mutable.ListBuffer
import java.math.BigDecimal
import java.sql.PreparedStatement
import java.sql.ResultSet
import net.metrosystems.base.web.RootAppConstants

@serializable
class SAUtilGlue(con: Connection) {

  val stmt: CallableStatement = con.prepareCall("{call zb020k01.GET_MIAB_MENGE_VIELFACH(?,?,?,?,?,?,?,?)}")
  val pBUBPPriStmt = con.prepareStatement(bubpPriceQuery())
  val pSplitStmt = con.prepareStatement(isSplitAllowedQry())
  val maxSplitPreStmt = con.prepareStatement(maxSplitAtArtLevelQry())
  val pStmt = con.prepareStatement(artSuppMOQFactorQuery())
  val pSuppNameStmt = con.prepareStatement(suppNameQry())
  val pPaxdSuppStmt = con.prepareStatement(paxdSup())

  /**To get the moq and  factor   for that DC and article */
  def getDCMOQAndFactor(avg: ArtVarGeb, dcNo: Int): (Float, Float) = {
    var result: (Float, Float) = (0f, 0f)
    try {
      /* set the input values */
      stmt.setInt(1, avg.artNo)
      stmt.setInt(2, avg.varNo)
      stmt.setInt(3, avg.gebNo)
      stmt.setInt(4, RootApp.vl_HierLfd)
      stmt.setInt(5, dcNo)
      stmt.setDate(6, new java.sql.Date(new java.util.Date().getTime()));

      /* Register the output values */
      stmt.registerOutParameter(7, java.sql.Types.INTEGER)
      stmt.registerOutParameter(8, java.sql.Types.INTEGER)

      /* Execute the procedure call */
      stmt.execute()

      /* Fetch the result from the out parameters */
      result = (stmt.getFloat(7), stmt.getFloat(8))
    } catch {
      case e: Exception => log.error("SAUtilGlue() =>  getDCMOQAndFactor() failed " ,e)
    }

    result
  } //end of getMOQAndFactor

  /**To get the moq and  factor   for that DC and article */
  def getSuppMOQAndFactor(avg: ArtVarGeb, suppNo: Int): (Float, Boolean) = {
    var rs: java.sql.ResultSet = null
    var result: (Float, Boolean) = (1f, false)
    try {
      /* set the input values */
      pStmt.setInt(1, avg.artNo)
      pStmt.setInt(2, avg.varNo)
      pStmt.setInt(3, avg.gebNo)
      pStmt.setInt(4, suppNo)
      rs = pStmt.executeQuery()
      var moq = 1f; var suppFactor = false;
      if (rs.next()) {
        moq = rs.getFloat("moq")
        suppFactor = if (rs.getInt("isMultiple") == 0) false else true
      } //end of while	
      result = (moq, suppFactor)

    } catch {
      case sqlE: SQLException => {
        log.error(" SAUtilGlue() =>getSuppMOQAndFactor()  failed:" ,sqlE)
        throw sqlE
      }
      case e: Exception => {
        log.error(" SAUtilGlue() => getSuppMOQAndFactor()  failed:" ,e)
        throw e
      }
    } finally {
      if (rs != null) rs.close()
    } //end of finally
    result
  } //end of getSuppMOQAndFactor

  /* To get the bubp price value  */
  def getBUBPPrice(avg: ArtVarGeb, suppNr: Int, ordDay: Date, delDay: Date, defBUBPDate: Date): (Float,Long) = {
    var bubp: Float = 0f
    var bubpUkz:Long =0l
    var rs: java.sql.ResultSet = null
    try {
      pBUBPPriStmt.setInt(1, avg.artNo)
      pBUBPPriStmt.setInt(2, avg.varNo)
      pBUBPPriStmt.setInt(3, suppNr)
      pBUBPPriStmt.setDate(4, DateUtil.toSqlDate(delDay))
      pBUBPPriStmt.setDate(5,DateUtil.toSqlDate(DateUtil.calLeadtimeCorrDelDate(RootApp.isSunLeadTimeCorr, Option(RootApp.bbxdLeadTime.toInt), DateUtil.toSqlDate(delDay)))) // if bubp param is 1 then consider delivery  date 
      pBUBPPriStmt.setDate(6, DateUtil.toSqlDate(ordDay)) // if bubp param is 2 then consider order  date
      pBUBPPriStmt.setDate(7, DateUtil.toSqlDate(defBUBPDate)) // if bubp param is null then select default BUBP param then decide ordDay OR DelDay		
      rs = pBUBPPriStmt.executeQuery()
      while (rs.next()) {
        bubp = rs.getFloat("bubpPrice"); bubpUkz = rs.getLong("bubpUkz")
      } //end of while
    } catch {
      case e: Exception => log.error("SAUtilGlue() => getBUBPPrice()  failed:  " ,e)
    } finally {
      if (rs != null) rs.close()
    }
    (bubp,bubpUkz)
  } //end of getBUBPPrice  

  /*To get    the split information at store level  */
  def getIsSplitAllowed(storeHierLfd: Int): Int = {
    var rs: java.sql.ResultSet = null
    var kz_liefersplit = 0
    try {
      pSplitStmt.setInt(1, storeHierLfd)
      rs = pSplitStmt.executeQuery()
      while (rs.next()) {
        kz_liefersplit = rs.getInt("kz_liefersplit")
      } //end of while
    } catch {
      case e: Exception =>
        log.error(" SAUtilGlue() =>  getisSplitAllowed() falied " ,e)
        throw e
    } finally {
      if (rs != null) rs.close()
    }
    //liResult.append(1) --For testing
    kz_liefersplit
  } //end of getisSplitAllowed    

  /*get the maximu split aat article level*/
  def getMaxSplitAllowed(avg: ArtVarGeb): Int = {
    var maxSplit = 0
    var rs: java.sql.ResultSet = null
    try {
      maxSplitPreStmt.setInt(1, avg.artNo)
      maxSplitPreStmt.setInt(2, avg.varNo)
      rs = maxSplitPreStmt.executeQuery()
      while (rs.next()) {
        maxSplit = rs.getInt("maxSplit")
        if (rs.wasNull()) maxSplit = 0
      } //end of while
    } catch {
      case e: Exception =>
        log.error("SAUtilGlue() =>  getMaxSplitAllowed() falied " ,e)
        throw e
    } finally {
      if (rs != null) rs.close()
    }
    maxSplit
  } //end of getisSplitAllowed 

  /**To get the moq and  factor   for that DC and article */
  def getSuppName(suppNo: Int): String = {
    var rs: java.sql.ResultSet = null
    var suppName = ""
    try {
      /* set the input values */
      pSuppNameStmt.setInt(1, suppNo)
      rs = pSuppNameStmt.executeQuery()
      while (rs.next()) {
        suppName = rs.getString("suppName")
      } //end of while	

    } catch {
      case sqlE: SQLException => {
        log.error(" SAUtilGlue() =>getSuppName()  failed:" ,sqlE)
        throw sqlE
      }
      case e: Exception => {
        log.error(" SAUtilGlue() => getSuppName()  failed:" ,e)
        throw e
      }
    } finally {
      if (rs != null) rs.close()
    } //end of finally
    suppName
  } //end of getSuppMOQAndFactor 

  def setBubpForSuplrs(artNo: Int, varNo: Int, supList: ListBuffer[SASuppSrchRsltEntity], defBUBPDate: Date) = {
    var rs: java.sql.ResultSet = null
    var suplrsParam = ""
    supList.foreach(enty => suplrsParam += (enty.supNo.toString + ","))
    suplrsParam = suplrsParam.substring(0, suplrsParam.length() - 1)
    val pStmtBUBPPri = con.prepareStatement(setBubpForSuplrsQry(suplrsParam))
    try {
      pStmtBUBPPri.setInt(1, artNo.toInt)
      pStmtBUBPPri.setInt(2, varNo)
      pStmtBUBPPri.setDate(3, DateUtil.toSqlDate(defBUBPDate)) // if bubp param is null then select default BUBP param then decide ordDay OR DelDay		
      rs = pStmtBUBPPri.executeQuery()
      while (rs.next()) {
        supList.filter(enty => enty.supNo == rs.getInt(1)).head.buyingPrice_=(rs.getBigDecimal(2).doubleValue())
      } //end of while
    } catch {
      case e: Exception => log.error("SAUtilGlue() => getBUBPPrice()  failed:  " ,e)
    } finally {
      if (rs != null) rs.close()
      if (pStmtBUBPPri != null) pStmtBUBPPri.close()
    }
  }

  /**To get the PAXD supplier list */
  def getPaxdSupplierList(): ListBuffer[Long] = {
    var rs: java.sql.ResultSet = null
    val paxdSupLb = ListBuffer[Long]()
    try {
      rs = pPaxdSuppStmt.executeQuery()
      while (rs.next()) {
        paxdSupLb.+=(rs.getLong("suppNo"))
      } //end of while	
    } catch {
      case sqlE: SQLException => {
        log.error(" SAUtilGlue() =>getPaxdSupplierList()  failed:" ,sqlE)
        throw sqlE
      }
      case e: Exception => {
        log.error(" SAUtilGlue() => getPaxdSupplierList()  failed:" ,e)
        throw e
      }
    } finally {
      if (rs != null) rs.close()
    } //end of finally
    paxdSupLb
  } //end of getPaxdSupplierList
  
  /*close all the statements which are open by this connection*/
  def closeStatements: Unit = {
    (stmt != null) match { case true => stmt.close(); case _ => /* Nothing to do*/ }
    (pStmt != null) match { case true => pStmt.close(); case _ => /* Nothing to do*/ }
    (pBUBPPriStmt != null) match { case true => pBUBPPriStmt.close(); case _ => /* Nothing to do*/ }
    (maxSplitPreStmt != null) match { case true => maxSplitPreStmt.close(); case _ => /* Nothing to do*/ }
    (pSplitStmt != null) match { case true => pSplitStmt.close(); case _ => /* Nothing to do*/ }
    (pSuppNameStmt != null) match { case true => pSuppNameStmt.close(); case _ => /* Nothing to do*/ }

  }

  /**
   * To get all ILAND stores hier_lfd list
   */
  def getIslandStores: ListBuffer[( Int,Int) ] = {
    var result: ListBuffer[( Int,Int)] = new ListBuffer ()
    var pstmt: PreparedStatement = null
    var rs: ResultSet = null
    try {
      log.debug(" qry4StCatagory=> " + qry4StCatagory)
      pstmt = con.prepareStatement(qry4StCatagory)
      pstmt.setString(1, RootAppConstants.STATUS_ILAND)
      val rs = pstmt.executeQuery()
      while (rs.next()) {
        result.append(( rs.getInt("grId"),rs.getInt("stHierLfd") ) )
      } //end of while
    } catch {
      case sqlE: SQLException => {
        log.error(" OMXDREADGlue() => getIslandStores () failed :" ,sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("OMXDREADGlue() =>  getIslandStores ()   failed :" ,e)
        throw e
      }
    } finally {
      if (rs != null) rs.close()
      if (pstmt != null) pstmt.close()
  
    } //end of try  
    result
  } // end of setStCatagory 

  def setBubpForSuplrsQry(suplrsParam: String) = {
    """
    SELECT mvld.lief_nr,mvld.stgrp_eur
    	 FROM ma_var_lief_dat mvld
    	 WHERE mvld.art_nr = ?
    	 AND mvld.var = ?
    	 AND ? BETWEEN mvld.gueltig_ab AND mvld.gueltig_bis
    	 AND mvld.lief_nr in(""" + suplrsParam + """)
    """
  }

  ////////  SQL Statements ////////

  /* Query tO get MOQ and FACTOR for the  article and Supplier  */
  def artSuppMOQFactorQuery(): String = {
    val suppMoqQry = """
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
    suppMoqQry
  }
  /* TO get bubp price */
  def bubpPriceQuery(): String = {
    val bubpQry = """
					select   mvld.init_param_4  as bubpPrice  , mvld.init_param_5 as bubpUkz 
					from  li_lts_bewertung_ek_preis ll                                            
				         ,  zb_t_temp_common  mvld  ---ma_var_lief_dat mvld
					where 1              = 1  
	  				and    ll.lief_nr = mvld.init_param_3
				  	and    mvld.init_param_1  = ?  --artNr
				  	and    mvld.init_param_2     = ?  --var
				  	and    mvld.init_param_3 = ?	--suplNr
				 	and    trunc( ? ) between trunc(ll.gueltig_ab) and trunc(ll.gueltig_bis)
				  	and    trunc (  decode (ll.bew_bubp, 1, ?
				                                       , 2, ?
				                                          ,?
				                          )      
				                ) 
				        between trunc(mvld.DAT_PARAM_1) and trunc(mvld.DAT_PARAM_2)
	
    """
    bubpQry
  }
  
  /*
  * Query to get split allowed at store level
  */
  def isSplitAllowedQry(): String = {
    val splitQry = """   select rb.kz_liefersplit  as kz_liefersplit 
								from zb_rt_bkz2_view rb
								where 1=1
								and trunc(sysdate) between trunc(rb.gueltig_ab) and trunc(rb.gueltig_bis)
								and hier_lfd   = ?
  			
    """
    splitQry
  }
  /*Query to get maximum splits at article level  */
  def maxSplitAtArtLevelQry(): String = {

    val maxSplitQry = """ 		select 
							nvl(anz_teil_lief,0) as maxSplit
							from ma_var_log_dat mv 
	  					    where 1=1
							and trunc(sysdate) between trunc(mv.gueltig_ab) and trunc(mv.gueltig_bis)
							and art_nr =   ?
							and var    =   ?
  			
    """
    maxSplitQry
  }

  /*Query to get maximum splits at article level  */
  def suppNameQry(): String = {

    val suppNameQry = """ 		
							select  li.match_name as suppName 
							from li_allg liallg , li_lieferant li 
							where 1=1 
							and trunc(sysdate) between trunc(liallg.gueltig_ab) and trunc(liallg.gueltig_bis)
							and li.lief_nr = liallg.lief_nr 
							and li.lief_nr = ?  
  			
    """
    suppNameQry
  }

  def paxdSup(): String = {
    val suppQry = """  select lifno.LIEF_NR as suppNo from ZB_T_PAXD_LIEFERANTEN_XD lifno """
    suppQry
  }
  
    val qry4StCatagory = """
						  select a.bkz_grp_xd_id as grId,  hier_lfd as  stHierLfd  from  
						 zb_bkz_grp_xd a
						 ,zb_bkz_grp_zuord_xd b 
						 where 1=1 
						 and a.bkz_grp_xd_id    = b.bkz_grp_xd_id     
						 and bkz_grp_typ        = ?
  """
  
  //calculates price in DM from Price in EURO
  def euroPrice(price: Float): BigDecimal = {
    if (price != 0f) new BigDecimal(new BigDecimal(price).doubleValue() * 1.95583).setScale(4, BigDecimal.ROUND_HALF_UP) else null
  }
  
}