package net.metrosystems.ufm.pricemaintenance.entity

import java.math.BigDecimal
import java.sql.{CallableStatement,Connection,PreparedStatement,ResultSet,SQLException}
import java.util.Date
import scala.annotation.serializable
import net.metrosystems.base.persistence.DBGlue
import net.metrosystems.base.util.DateUtil.toSqlDate
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.RootApp
import net.metrosystems.base.util.DateUtil
import net.metrosystems.base.web.RootAppConstants
import scala.collection.mutable.ListBuffer
import net.metrosystems.ufm.common.masterdata.ArticleInfoEntity
import net.metrosystems.ufm.common.util.storeadlinfo.entity.PromotionInfoGlue

@serializable
class PMGlue(filterEnty: Option[PMSelFilterEntity]) extends DBGlue[PMEntity] {

  log.debug("call PMGlue")

  def defaultMapping = (rs: ResultSet) => PMEntity(rs.getInt("artNo"),
    rs.getString("art_bez"),
    rs.getInt("varNo"),
    rs.getString("var_bez"),
    rs.getInt("gebiNo"),
    rs.getInt("supNo"),
    rs.getString("supName"),
    rs.getBigDecimal("bubp"),
    rs.getDate("validFrom"),
    rs.getDate("validTo"),
    rs.getString("promotion"))

  def load(id: Int) = _load("", List(id)).head
  def save(entitiy: PMEntity) = {}
  def update(entity: PMEntity) = {}
  def loadAll = _load("", Nil)

  def getPmInfo() = {
    var artFilterQuery = ""
    var pmParentInfo = List[PMEntity]()
    val con = RootApp.datasource.getConnection()
    try {
      con.setAutoCommit(false)

      filterEnty.get.currValidFrom_=(DateUtil.getQueryDate((RootApp.articleOnline.equalsIgnoreCase(RootAppConstants.OPTION_YES)) match {
        case true => {
          /**Based on this article online active or not*/
          // filterEnty.get.isArticleOnlineActive_=(true)
          filterEnty.get.validFrom.compareTo(DateUtil.today) match {
            case 1 => filterEnty.get.validFrom
            case 0 => DateUtil.getShiftedDay(filterEnty.get.validFrom, 1)
            case -1 => DateUtil.getShiftedDay(filterEnty.get.validFrom, 1)
          }
        }
        case false => filterEnty.get.validFrom
      }))

      artFilterQuery = (getPiceMaintenanceQuery() + filterEnty.get.getClause() + piceMaintenanceQueryOrderBy)
      log.debug(" getPmInfo Search Query" + artFilterQuery)
      /*get all the first 1000 price entities */
      pmParentInfo = _load(artFilterQuery, Nil)

      /**Insert the temp data*/
      if (insertTempRecords(pmParentInfo, con) == 0) {
        pmParentInfo = getPmInfoWithPrice(con)
      } else log.error("Temp data not inserted in Pm Query")

      con.commit()
      log.debug("End getPmInfo Search Query Search Query")
      
      setArticleInfo(pmParentInfo, con)
      
      
    } catch {
      case sqlE: SQLException => {
        //log.error("Load all Articles failed (SQL), Query:" + artFilterQuery)
        throw sqlE
      }
      case e: Exception => {
        //log.error("Load all Articles failed ,Query:" + artFilterQuery)
        throw e
      }
    } finally {
      if (con != null) con.close()
    } //end of try	  
    var pmPrntGrpByArtList = List[PMEntity]()
    if(pmParentInfo.size>0){
      pmParentInfo.groupBy(artVarTime => (artVarTime.artNr,artVarTime.varNr,artVarTime.validFrom,artVarTime.validTo,artVarTime.supNo)).values.foreach(grpList => pmPrntGrpByArtList = pmPrntGrpByArtList.:+(grpList.head))
      pmPrntGrpByArtList = pmPrntGrpByArtList.sortWith((art, art2) => (art.validFrom.before(art2.validFrom)))
    }
    pmPrntGrpByArtList
  } //end of loadFilter

  def setArticleInfo(artLi: List[PMEntity], con: Connection): Unit = {
    var prst: PreparedStatement = null
    var rs: ResultSet = null
    var artMD = ListBuffer[ArticleInfoEntity]()
    /* Get the In Memory Article Information */
    try {
      artMD = getMDArticleList()
    } catch {
      case e: Exception => {
        log.error("In memory data problem when seting the article information")
        throw e
      }
    }
    try {
      val artPromoList = new PromotionInfoGlue().getArtListPromoInfo(DateUtil.toSqlDate(DateUtil.today), null, false)

      artLi.foreach(artEle => {
        val ele = artMD.filter(_.avg == artEle.avg)
        if (!ele.isEmpty) {
          artEle.sgNr_=(if (!ele.head.sgNr.equals(null)) ele.head.sgNr.toString else null)
          artEle.cbb_=(ele.head.cntBundle)
          artEle.artDesc_=(ele.head.articleDescription)
          artEle.sorten_text_=(ele.head.sortText)
          artEle.sizeText_=(ele.head.sizeText)
          artEle.subSys_=(ele.head.subSysNr)

        } else {
          val refDate = if(filterEnty.get.validFrom != null && DateUtil.isFutureDate(filterEnty.get.validFrom))filterEnty.get.validFrom else DateUtil.getNextDayDate()
          prst = con.prepareStatement(artInfoQry.toString())
          prst.setDate(1, DateUtil.toSqlDate(refDate))
          prst.setInt(2, artEle.artNr)
          prst.setInt(3, artEle.varNr)
          prst.setInt(4, artEle.gebiNr)
          prst.setDate(5, DateUtil.toSqlDate(refDate))
          prst.setDate(6, DateUtil.toSqlDate(refDate))
          prst.setDate(7, DateUtil.toSqlDate(refDate))
          rs = prst.executeQuery()
          while (rs.next()) {
            artEle.artDesc = (rs.getString("artDesc"))
            artEle.sgNr_=(rs.getString("sgNr"))
            artEle.cbb_=(rs.getInt("content_bundle"))
            artEle.sorten_text_=(rs.getString("sorttext"))
            artEle.sizeText_=(rs.getString("sizetext"))
            artEle.subSys_=(rs.getInt("subsys"))
          } // end of while loop
        }
        val PromoArtEntity = artPromoList.filter(_.avg == artEle.avg)
        artEle.promotion = (if (!PromoArtEntity.isEmpty) PromoArtEntity.head.promotionId.toString() else "")
      })
    } catch {
      case e: Exception => {
        log.error("setArticleInfo failed :", e)
      }
    } finally {
      if (prst != null) prst.close
      if (rs != null) rs.close
    }
  } // end  setArticleInfo

  
  /**get article list from In memory */
  def getMDArticleList(validityDate: Date = new Date()) = {
    /** Get the In Memory Article Information */
    var mdArtList = ListBuffer[ArticleInfoEntity]()
    try {
      mdArtList = ListBuffer().++=(RootApp.proxyMD.getArticleInfoMap(validityDate).values.toList)
    } catch {
      case e: Exception => {
        log.debug("In Memory Article  Failed:" , e)
        throw new Exception("In memory data not loaded.Please contact Administrator...")
      }
    }
    log.debug(" In Memory Article  size:" + mdArtList.size)
    mdArtList
  } //end of getMDArticleList

  /**
   * Performs terminate functionality
   */
  def terminateProcess(editPmEnty: PMEntity): Int = {
    var stmt: CallableStatement = null
    var result = 0
    val con = RootApp.datasource.getConnection()
    try {
      log.debug("Start terminateProcess ...")
      con.setAutoCommit(false)
      val timestamp = String.format("%1$te.%1$tm.%1$tY %1$TH:%1$TM:%1$TS", new Date());
      val queryString = new StringBuffer();
      queryString.append("{call BD002K00.termin( ");
      queryString.append("?, "); //	01. po_fret            in out number,  
      queryString.append("?, "); //	02. pi_solve_conflict  in     number,  
      queryString.append("?, "); //	03. pi_visible         in     varchar2,  
      queryString.append("?, "); //	04. pi_gap             in     varchar2,
      queryString.append("?, "); //	05. pi_export          in     varchar2,
      queryString.append("?, "); //	06. pi_history         in     varchar2,
      queryString.append("?, "); //	07. pi_ident           in     varchar2,
      queryString.append("?, "); //	08. pi_art             in     number,	    	
      queryString.append("?, "); //	09. pi_rec_status      in     varchar2,
      queryString.append("?, "); //	10. pi_table           in     varchar2,
      queryString.append("?, "); //	11. pi_gueltig_ab      in     date,
      queryString.append("?, "); //	12. pi_gueltig_bis     in     date,
      queryString.append("?, "); //	13. pi_gueltig_ab_alt  in     date,
      queryString.append("?, "); //	14. pi_gueltig_bis_alt in     date,
      queryString.append("?, "); //	15. pi_timestamp       in     varchar2,
      queryString.append("?, "); //	16. pi_keycount        in     number,
      queryString.append("?, "); //	17. pi_key_name1       in     varchar2,
      queryString.append("?, "); //	18. pi_key_name2       in     varchar2,
      queryString.append("?, "); //	19. pi_key_name3       in     varchar2,
      queryString.append("?, "); //	20. pi_key_name4       in     varchar2,
      queryString.append("?, "); //	21. pi_key_name5       in     varchar2,
      queryString.append("?, "); //	22. pi_key_name6       in     varchar2,
      queryString.append("?, "); //	23. pi_key_name7       in     varchar2,
      queryString.append("?, "); //	24. pi_key_name8       in     varchar2,
      queryString.append("?, "); //	25. pi_key_name9       in     varchar2,
      queryString.append("?, "); //	26. pi_key_name10      in     varchar2,
      queryString.append("?, "); //	27. pi_key_value1      in     varchar2,
      queryString.append("?, "); //	28. pi_key_value2      in     varchar2,
      queryString.append("?, "); //	29. pi_key_value3      in     varchar2,
      queryString.append("?, "); //  30. pi_key_value4      in     varchar2,
      queryString.append("?, "); //  31. pi_key_value5      in     varchar2,
      queryString.append("?, "); //  32. pi_key_value6      in     varchar2,
      queryString.append("?, "); //  33. pi_key_value7      in     varchar2,
      queryString.append("?, "); //  34. pi_key_value8      in     varchar2,
      queryString.append("?, "); //  35. pi_key_value9      in     varchar2,
      queryString.append("?, "); //  36. pi_key_value10     in     varchar2,
      queryString.append("?  "); //	37. pi_filter_key      in     varchar2 default null);
      queryString.append(")} ");

      stmt = con.prepareCall(queryString.toString());

      stmt.registerOutParameter(1, java.sql.Types.DECIMAL); //	01. po_fret            in out number,
      stmt.setBigDecimal(2, new BigDecimal(2)); //	02. pi_solve_conflict  in     number,
      stmt.setString(3, "FALSE"); //	03. pi_visible         in     varchar2,
      stmt.setString(4, "TRUE"); //	04. pi_gap             in     varchar2,
      stmt.setString(5, "TRUE"); //	05. pi_export          in     varchar2,
      stmt.setString(6, "FALSE"); //	06. pi_history         in     varchar2,
      stmt.setString(7, "MA"); //	07. pi_ident           in     varchar2,
      stmt.setBigDecimal(8, new BigDecimal(2)); //	08. pi_art             in     number,	-- pi_verarb
      stmt.setString(9, "BATCH"); //	09. pi_rec_status      in     varchar2,
      stmt.setString(10, "MA_VAR_LIEF_DAT"); //	10. pi_table           in     varchar2,
      stmt.setDate(11, toSqlDate(editPmEnty.validFrom)); //	11. pi_gueltig_ab      in     date,
      
      stmt.setDate(12, toSqlDate(editPmEnty.validTo)); //	12. pi_gueltig_bis     in     date,
      stmt.setDate(13, null); //	13. pi_gueltig_ab_alt  in     date,
      stmt.setDate(14, null); //	14. pi_gueltig_bis_alt in     date,
      stmt.setString(15, timestamp); //	15. pi_timestamp       in     varchar2,
      stmt.setBigDecimal(16, new BigDecimal(3)); //	16. pi_keycount        in     number,
      stmt.setString(17, "ART_NR"); //	17. pi_key_name1       in     varchar2,
      stmt.setString(18, "VAR"); //	18. pi_key_name2       in     varchar2,
      stmt.setString(19, "LIEF_NR"); //	19. pi_key_name3       in     varchar2,
      stmt.setString(20, null); //	20. pi_key_name4       in     varchar2,
      stmt.setString(21, null); //	21. pi_key_name5       in     varchar2,
      stmt.setString(22, null); //	22. pi_key_name6       in     varchar2,
      stmt.setString(23, null); //	23. pi_key_name7       in     varchar2,
      stmt.setString(24, null); //	24. pi_key_name8       in     varchar2,
      stmt.setString(25, null); //	25. pi_key_name9       in     varchar2,
      stmt.setString(26, null); //	26. pi_key_name10      in     varchar2,
      stmt.setString(27, editPmEnty.artNr.toString()); //	27. pi_key_value1      in     varchar2,					
      stmt.setString(28, editPmEnty.varNr.toString()); //	28. pi_key_value2      in     varchar2,					
      stmt.setString(29, editPmEnty.supNo.toString()); //	29. pi_key_value3      in     varchar2,					
      stmt.setString(30, null); //  30. pi_key_value4      in     varchar2,
      stmt.setString(31, null); //  31. pi_key_value5      in     varchar2,
      stmt.setString(32, null); //  32. pi_key_value6      in     varchar2,
      stmt.setString(33, null); //  33. pi_key_value7      in     varchar2,
      stmt.setString(34, null); //  34. pi_key_value8      in     varchar2,
      stmt.setString(35, null); //  35. pi_key_value9      in     varchar2,
      stmt.setString(36, null); //  36. pi_key_value10     in     varchar2,
      stmt.setString(37, null); //	37. pi_filter_key      in     varchar2 default null);
      stmt.execute();
      val longResult = stmt.getBigDecimal(1).longValue();
     
      if (!(longResult == 0 || longResult == 1 || longResult == 99)) {
        val firstParam = editPmEnty.artNr.toString();
      }
      if (insertModifiedPMInfo(editPmEnty,timestamp , con)) result = 1
      con.commit()
    } catch {
      case sqlE: SQLException => {
        log.error("terminateProcess() operation isfailed")
        con.rollback()
        throw sqlE
      }
      case e: Exception => {
        log.error("terminateProcess() operation is failed")
        con.rollback()
        throw e
      }
    } finally {
      if (stmt != null) stmt.close()
      if (con != null) con.close()
    } //end of finally
    result
  } //end of terminateProcess

  /**
   * To insert the records with given BUBP to DB
   */
  def insertModifiedPMInfo(editPmEnty: PMEntity, date:String, con: Connection): Boolean = {
    var result = false
    var pStmt: PreparedStatement = null
    try {
      log.debug("insertModifiedPMInfo Query " + insertPiceMaintenanceQuery)
      pStmt = con.prepareStatement(insertPiceMaintenanceQuery)
      pStmt.setInt(1, editPmEnty.artNr)
      pStmt.setInt(2, editPmEnty.varNr)
      pStmt.setInt(3, editPmEnty.supNo)
      pStmt.setDate(4, toSqlDate(editPmEnty.validFrom))
      pStmt.setDate(5, toSqlDate(editPmEnty.validTo))
      pStmt.setString(6, date)
      pStmt.setString(7, filterEnty.get.userID) //aend_pers_nr
      pStmt.setBigDecimal(8, filterEnty.get.euroPrice(editPmEnty.bubp.toString()))
      pStmt.setBigDecimal(9, new BigDecimal(editPmEnty.bubp.toString()))
      pStmt.setInt(10, Integer.valueOf(2))
      pStmt.execute()
      result = true
    } catch {
      case sqlE: SQLException => {
        log.error("insertModifiedPMInfo def is failed")
        throw sqlE
      }
      case e: Throwable => {
        log.error("insertModifiedPMInfo def is failed")
        throw e
      }
    } finally {
      if (pStmt != null) pStmt.close()
    } //end of try
     result
  } //insertModifiedPMInfo

  /**
   * To update the given BUBP to DB
   */
  def updateModifiedPMInfo(editPmEnty: PMEntity): Int = {
    var result = 0
    var pStmt: PreparedStatement = null
    val con = RootApp.datasource.getConnection()
    try {
      log.debug(" updateModifiedPMInfo statement prepared" + updatePiceMaintenanceQuery)
      con.setAutoCommit(false)
      pStmt = con.prepareStatement(updatePiceMaintenanceQuery)
      /* To set the price maintenance fields */
      pStmt.setBigDecimal(1, filterEnty.get.euroPrice(editPmEnty.bubp.toString()))
      pStmt.setBigDecimal(2, new BigDecimal(editPmEnty.bubp.toString()))
      //pStmt.setDate(3, toSqlDate())
      pStmt.setString(3, filterEnty.get.userID) //aend_pers_nr
      /* ** where Clause **  */
      pStmt.setInt(4, editPmEnty.artNr)
      pStmt.setInt(5, editPmEnty.varNr)
      pStmt.setInt(6, editPmEnty.supNo)
      pStmt.setDate(7, toSqlDate(editPmEnty.validFrom))
      pStmt.setDate(8, toSqlDate(editPmEnty.validTo))
      pStmt.executeUpdate()
      con.commit()
      result = 1
    } catch {
      case sqlE: SQLException => {
        log.error("updateModifiedPMInfo def is failed")
        con.rollback()
        throw sqlE
      }
      case e: Throwable => {
        log.error("updateModifiedPMInfo def is failed")
        con.rollback()
        throw e
      }
    } finally {
      if (pStmt != null) pStmt.close()
      if (con != null) con.close()
    } //end of try

     result
  } //updateModifiedPMInfo

  def getBubpToCBValue(puar: Int): Boolean = {
    val con = RootApp.datasource.getConnection()
    val pStmt = con.prepareStatement("select kz_ek_preis_pflege from ZB_EKSG_XD  where eksg =? ")
    var rs: ResultSet = null
    var eksgId = 0
    try {
      log.debug("getBubpToCBValue() :select kz_ek_preis_pflege from ZB_EKSG_XD  where eksg =?")
      pStmt.setInt(1, puar)
      rs = pStmt.executeQuery()
      while (rs.next()) {
        eksgId = rs.getInt("kz_ek_preis_pflege")
      } //end of while       
    } catch {
      case sqlE: SQLException => {
        log.error("getBubpToCBValue() operation is  failed :" ,sqlE)
      }
      case e: Exception => {
        log.error("getBubpToCBValue() operation is failed :" ,e)
      }
    } finally {
      if (pStmt != null) pStmt.close()
      if (rs != null) rs.close()
      if (con != null) con.close()
    } //end of finally
    if (eksgId == 1) true else false
  }

  def insertTempRecords(pmLb: List[PMEntity], con: Connection): Int = {
    var result = 1
    var pstmt: PreparedStatement = null
    try {
      pstmt = con.prepareStatement(tempInsertQuery)
      log.debug(" Temp Query:" + tempInsertQuery)
      pmLb.foreach(ele => {
        pstmt.setInt(1, ele.artNr) //art_nr
        pstmt.setInt(2, ele.varNr) //var_nr
        pstmt.setInt(3, ele.gebiNr) //gebi_nr
        pstmt.setInt(4, ele.supNo) //sup no
        pstmt.setBigDecimal(5, new BigDecimal(ele.bubp.toString())) //var no 
        pstmt.setString(6, ele.supName) //sup name
        pstmt.setDate(7, toSqlDate(ele.validFrom)) //validTo
        pstmt.setDate(8, toSqlDate(ele.validTo)) //validto
        pstmt.addBatch()
      })
      /** To execute the query to temp records*/
      val k = pstmt.executeBatch()
      result = 0
    } catch {
      case sqlE: SQLException => {
        log.error("insertTempRecords(),insertArtOrdRecord is failed ")
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("insertTempRecords(),insertArtOrdRecord is failed ")
        result = -1
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close()
    }
    result
  } //end of insertTempRecords

  def getPmInfoWithPrice(con: Connection): List[PMEntity] = {
    val pmInfo = ListBuffer[PMEntity]()
    var rs: ResultSet = null
    val artWithDescQuery = artWithDesc + filterEnty.get.getArtDesClause()
    log.debug(" getPmInfo Search Query with description" + artWithDescQuery)
    val pStmt = con.prepareStatement(artWithDescQuery)
    try {
      rs = pStmt.executeQuery()
      while (rs.next()) {
        pmInfo.+=(PMEntity(rs.getInt("artNo"), rs.getString("art_bez"), rs.getInt("varNo"), rs.getString("var_bez"), rs.getInt("gebiNo"), rs.getInt("supNo"), rs.getString("supName"), rs.getBigDecimal("bubp"), rs.getDate("validFrom"), rs.getDate("validTo")))
      } //end of while 
    } catch {
      case sqlE: SQLException => {
        log.error("getPmInfoWithPrice(),pm info with artilce description is failed ")
        throw sqlE
      }
      case e: Throwable => {
        log.error("getPmInfoWithPrice(),pm info with artilce description is failed ")
        throw e
      }
    }
    pmInfo.toList
  }

  def getPiceMaintenanceQuery(): String = {
    val result = """
		    	SELECT  
		    	  artNo, 							 
		    	  null as art_bez,      						
		    	  varNo,               					
		    	  null as var_bez, 
    			  gebiNo,
		    	  supNo,          					
		    	  supName, 							
		    	  bubp,        				
		    	  validFrom,
		          validTo,
    			  promotion 
              from 
    			(SELECT DISTINCT 
		    	 art.art_nr as artNo, 							 
		    	 null, --art.art_bez as art_bez,      						
		    	 var.var  as varNo,               					
		    	 null, --var.sorten_text || var.groessen_text as var_bez, 
    			 gebi.gebi_nr as gebiNo,
		    	 li.lief_nr as supNo,          					
		    	 li.match_name as supName, 							
		    	 preis.stgrp_eur as bubp,        				
		    	 --preis.stgrp_ukz as  bubp,
		    	 preis.gueltig_ab as validFrom,
		         preis.gueltig_bis as validTo
		    	,pa.werbe_info as promotion 
		    	 FROM 
		    			li_lieferant li, 
		    			li_allg liallg, 
		    			ma_var_gebi_lief lief,
		    			ma_ww_dat art, 
		    			ma_gebinde gebi,
		    			ma_var_lief_dat preis,
		    			ma_var_dat var, 
		    			ma_hier_var_gebi_lief_dat sperr ,
    					ZB_PROJEKTARTIKEL_XD pa 
		      
		    	 WHERE 
		      
		    	 var.art_nr 		= lief.art_nr 
		    	 AND art.art_nr 		= lief.art_nr 
		    	 AND gebi.art_nr 		= lief.art_nr 
		    	 AND preis.art_nr 		= lief.art_nr 
		    	 AND sperr.art_nr 		= lief.art_nr 
		    	 AND var.var 			= lief.var 
		    	 AND preis.var 			= lief.var 
		    	 AND sperr.var 			= lief.var 
		    	 AND gebi.gebi_nr 		= lief.gebi_nr 
		    	 AND sperr.gebi_nr 		= lief.gebi_nr 
		    	 AND lief.lief_nr 		= liallg.lief_nr 
		    	 AND lief.lief_nr 		= li.lief_nr 
		    	 AND preis.lief_nr 		= lief.lief_nr 
		    	 AND lief.lief_nr 		= sperr.lief_nr 
    				and pa.art_nr = art.art_nr   
            		and pa.var = var.var  
            		and pa.gebi_nr = gebi.gebi_nr  
		    	 AND sperr.hier_lfd 	= 0 
		    	 AND sperr.sperr_stat IN (0,2) 
		    	 AND liallg.lief_art 	!= 'I' 
		    	 AND liallg.loesch_kz 	= 0 
		    	 AND gebi.kz_ek 		= 1 
		    	 AND NOT EXISTS ( SELECT TO_NUMBER(steuer.wert_von) lief_nr 
		    	 	FROM am_t_steuerung steuer 
		    	 	WHERE UPPER(steuer.dg_name) = 'LAGERLIEFERANT_MDL' 
		    	 	AND nvl(TO_NUMBER(steuer.wert_von),0) = TO_NUMBER(li.lief_nr) 
      
      	 )
      """
    result
  } //end of getPiceMaintenanceQuery

  //And ROWNUM < 1001 
  val piceMaintenanceQueryOrderBy = """  
		  								ORDER BY art.art_nr, var.var, li.lief_nr, li.match_name, preis.gueltig_ab  )   where ROWNUM < 1002 
		  							"""

  //InsertPiceMaintenanceQuery 
  val insertPiceMaintenanceQuery = """ 
    									insert into ma_var_lief_dat 
    																(ART_NR,VAR,
    																 LIEF_NR,
    																 GUELTIG_AB,
    																 GUELTIG_BIS,
    																 LETZ_AEND_DAT,
    																 AEND_PERS_NR,
    																 STGRP,
    																 STGRP_EUR,
    																 STGRP_UKZ) 
    																	values 
    																	(?,?,?,?,?,TO_TIMESTAMP(?,'DD.MM.YYYY HH24:MI:SS'),?,?,?,?)
    								"""

  //UpadtePiceMaintenanceQuery 
  val updatePiceMaintenanceQuery = """  
		   									update ma_var_lief_dat set STGRP = ? , 
		   														    STGRP_EUR = ?, 
		   															LETZ_AEND_DAT=sysdate, 
		   															AEND_PERS_NR=? 
		   														where 1=1
		   														and art_nr = ? 
		   														and var = ? 
		   														and LIEF_NR=? 
		   														and GUELTIG_AB = ? 
		   														and GUELTIG_BIS = ? 
		   							"""

  val tempInsertQuery = """
    				insert into ZB_T_TEMP_COMMON
  						(
  						 INIT_PARAM_1											
  						,INIT_PARAM_2
    					,INIT_PARAM_3 						
  						,INIT_PARAM_4
    					,INIT_PARAM_5
    					,T_PARAMETER_1
    					,DAT_PARAM_1
    					,DAT_PARAM_2				
  						)
  						values
  							(
  							?	---art_nr
  					 		,?	---var_nr
  							,?	---gebi_nr
  							,?	---supNo
  							,?	---bubp
    						,?  ---supName
    						,?  --validFrom
  							,?	---validTo
  					  )
  		"""

  val artWithDesc = """
      					select 
              			INIT_PARAM_1 as artNo											
  						,INIT_PARAM_2 as varNo
    					,INIT_PARAM_3 as gebiNo						
  						,INIT_PARAM_4 as supNo
    					,INIT_PARAM_5 as bubp
    					,T_PARAMETER_1 as supName
    					,DAT_PARAM_1 as validFrom
    					,DAT_PARAM_2 as validTo
              			,art.art_bez as art_bez
		              	,var.sorten_text || var.groessen_text as var_bez
		              	from 
		              ZB_T_TEMP_COMMON temp,
		              ma_ww_dat art,
		              ma_var_dat var
		              where 1=1
    					 AND art.art_nr 		= temp.INIT_PARAM_1
			             AND var.art_nr 		= temp.INIT_PARAM_1 
			             AND var.var 			= temp.INIT_PARAM_2											
      
		   							"""
  val artInfoQry = """
                        select 
						art.art_bez as artDesc 
    					,art.sg_nummer  sgNr
    					,art.gebi content_bundle 
						,art.sorten_text sorttext
			            ,art.groessen_text sizetext 
		  				,ZB150K01.getSubsysNr(art.art_nr, art.var, art.gebi_nr,?, vl.hier_lfd)  subsys 
						from zb_artikel_view  art, zb_vl vl 
						where  1=1
						and rownum  = 1 
		  			and vl.kz_aktiv = 1 and vl.sub_in_hier_lfd is null 
						and art.art_nr  = ?
						and art.var     = ?
						and art.gebi_nr = ?
    					and trunc(?) BETWEEN art.maj_gueltig_ab AND art.maj_gueltig_bis
          				and trunc(?) BETWEEN art.mam_gueltig_ab AND art.mam_gueltig_bis
          				and trunc(?) BETWEEN art.max_gueltig_ab AND art.max_gueltig_bis
	  				"""

}//end of PMGlue