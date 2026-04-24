package net.metrosystems.ufm.common.util.storeadlinfo.entity

import java.sql.Connection
import java.sql.Date
import java.sql.PreparedStatement
import java.sql.ResultSet
import java.sql.SQLException
import scala.annotation.serializable
import scala.collection.mutable.HashMap
import scala.collection.mutable.ListBuffer
import net.metrosystems.base.persistence.DBGlue
import net.metrosystems.base.util.DateUtil
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.RootApp
import net.metrosystems.ufm.common.calc.ArtVarGeb
import net.metrosystems.ufm.common.util.ArticlePromotionEntity
import net.metrosystems.ufm.storequantities.entity.StoreQtyGlue
import scala.collection.mutable.HashMap
import net.metrosystems.ufm.storequantities.entity.StoreQtyArticleEntity
import scala.concurrent._
import ExecutionContext.Implicits.global


@serializable
class PromotionInfoGlue extends DBGlue[StoreAdlInfoEntity] {
  def defaultMapping = (rs: ResultSet) => StoreAdlInfoEntity("", rs.getInt("WERB_ID"), rs.getFloat("VK_PREIS_EUR"), rs.getFloat("NWW_VK_PREIS"))
  def commentMapping = (rs: ResultSet) => StoreAdlInfoEntity(rs.getString("kommentar"), -1, -1f, -1f)

  def loadAll() = _load("", Nil)

  def load(art_nr: Int) = _load("", List(art_nr)).head

  def save() = {}
  def save(entitiy: StoreAdlInfoEntity) = {}

  def loadAllPrices(avg: ArtVarGeb, delDay: Date, bkz: Int) = {
    _load(promoPriceQry, List(avg.artNo, avg.varNo, avg.gebNo, bkz, delDay, avg.artNo, avg.varNo, avg.gebNo, delDay, bkz, delDay, delDay))
  }
  def loadSalesPrices(avg: ArtVarGeb, delDay: Date, bkz: Int) = _load(salesPriceQry, List(avg.artNo, avg.varNo, avg.gebNo, bkz, delDay))

  def loadComment(avg: ArtVarGeb, delDay: Date, bkz: Int) = getComment(avg, delDay, bkz)
   var storeQtyGlue = new StoreQtyGlue()
  /**
   * To fetch getComment for given store.
   */
  def getComment(avg: ArtVarGeb, delDay: Date, bkz: Int): ListBuffer[StoreAdlInfoEntity] = {
    var result = new ListBuffer[StoreAdlInfoEntity]()
    val con = RootApp.datasource.getConnection()
    try {
      val stmnt = con.prepareStatement(commentQry)
      stmnt.setInt(1, avg.artNo)
      stmnt.setInt(2, avg.varNo)
      stmnt.setInt(3, avg.gebNo)
      stmnt.setDate(4, delDay)
      stmnt.setDate(5, delDay)
      stmnt.setInt(6, bkz)
      stmnt.setDate(7, delDay)
      val rs = stmnt.executeQuery()
      while (rs.next()) { result.append(commentMapping(rs)) } //end of while

      if (rs != null) rs.close()
    } catch {
      case sqlE: SQLException => {
        log.error("getComment for given params failed:(" + avg + ", " + delDay + ", " + bkz + ")"  , sqlE )
        throw sqlE
      }
      case e: Throwable => {
        log.error("getComment for given params failed:(" + avg + ", " + delDay + ", " + bkz + ")" , e )
        throw e
      }
    } finally {
      if (con != null) con.close()
    } //end of try

    return result
  } //end of getComment for given store.
  
  /**
   * To get promotion  Info of articles,
   * As part of  CZ_SK_GAP29 UFO_attributes demand isOnlySqArt is introduced in UFO_attributes,based on this parameter storeqtyscreen articles promo information is displayed*/
  def getArtListPromoInfo(promoDate: java.util.Date, avg: ArtVarGeb, isNextDayConsider: Boolean, sqlCon: Connection = null, stHierLfd: Int = 0,isReq14DaysPromo:Boolean= false, isOnlySqArt:Boolean=false) = {
    val result = ListBuffer[ArticlePromotionEntity]()
    var artListPrst: PreparedStatement = null
    var rs: java.sql.ResultSet = null
    var isTransactional = true
    var pStmtSaleInfo: PreparedStatement = null
    var pStmtPromoYr: PreparedStatement = null
    var prstIns: PreparedStatement = null
    val con = if (sqlCon != null) sqlCon else { isTransactional = false; RootApp.datasource.getConnection() }
    try {
      
      prstIns = con.prepareStatement("insert into ZB_TEMP_ARTVARGEBI_SUPP (art_nr,var ,gebi_nr,LIEF_NR ) values( ?,?,?,? )")
      val artPromoQry = artPromoQuery(avg, isNextDayConsider,isReq14DaysPromo,isOnlySqArt).toString()
      log.debug(" getArtListPromoInfo Query " + artPromoQry)
      artListPrst = con.prepareStatement(artPromoQry)
      var index = 1
      if (isReq14DaysPromo) { artListPrst.setInt(index, stHierLfd); index = index + 1 }
      artListPrst.setDate(index, DateUtil.toSqlDate(promoDate)); index = index + 1
      if (isNextDayConsider) { artListPrst.setDate(index, DateUtil.toSqlDate(promoDate)); index = index + 1 }
      artListPrst.setDate(index, DateUtil.toSqlDate(promoDate)); index = index + 1
      if (avg != null) {
        artListPrst.setInt(index, avg.artNo); index = index + 1
        artListPrst.setInt(index, avg.varNo); index = index + 1
      }
      artListPrst.setInt(index, RootApp.vl_HierLfd)
      rs = artListPrst.executeQuery()
      while (rs.next()) {
        if(stHierLfd != 0){
          prstIns.setInt(1, rs.getInt("art_nr"))
		    prstIns.setInt(2, rs.getInt("var"))
		    prstIns.setInt(3, rs.getInt("vkGebiNr"))
		    prstIns.setLong(4, rs.getLong("promoId"))
		    prstIns.addBatch()
        }
        if (avg != null && avg == ArtVarGeb(rs.getInt("art_nr"), rs.getInt("var"), rs.getInt("ekGebiNr"))) {
          result.+=(ArticlePromotionEntity(
            rs.getInt("art_nr"),
            rs.getInt("var"),
            rs.getInt("ekGebiNr"),
            rs.getInt("vkGebiNr"),
            rs.getLong("promoId"),
            rs.getFloat("promoPrice"),
            rs.getDate("validFrom"),
            rs.getDate("validTo"),
            0l,
            salesPrice = rs.getFloat("salesprice"),
            promoType = rs.getString("promoType")))
        } else result.+=(ArticlePromotionEntity(
          rs.getInt("art_nr"),
          rs.getInt("var"),
          rs.getInt("ekGebiNr"),
          rs.getInt("vkGebiNr"),
          rs.getLong("promoId"),
          rs.getFloat("promoPrice"),
          rs.getDate("validFrom"),
          rs.getDate("validTo"), 0l,
          salesPrice = rs.getFloat("salesprice"),
          promoType = rs.getString("promoType")))
      }

      /** get the sales(abgang) information for articles,  articles are inserted into temp table and get abgang only to that articles */
      if (result.size > 0 && stHierLfd != 0) {
        prstIns.executeBatch()
        getPromoSalesInfo4ArtList(stHierLfd, result, con)
      }

    } catch {
      case sqlE: SQLException => {
        log.error("getArtListPromoInfo() operation isfailed" , sqlE )
      }
      case e: Exception => {
        log.error("getArtListPromoInfo() operation is failed" , e )
      }
    } finally {
      if (artListPrst != null) artListPrst.close()
      if (rs != null) rs.close()
      if(prstIns != null) prstIns.close
      if (!isTransactional) con.close()
    } //end of finally
    result
  } // end of getArtListPromoInfo
 
  /*IM22116318 promotion will be shown in promotion list while promotion is not active .. code changes*/
  
   def getArtPormoListSQ(stHierLfd: Int = 0, artList:List[StoreQtyArticleEntity],eksgID: Int, sqlCon: Connection = null) = {
    val result = ListBuffer[ArticlePromotionEntity]()
    var artListPrst: PreparedStatement = null
    var rs: java.sql.ResultSet = null
    var isTransactional = true
    var pStmtSaleInfo: PreparedStatement = null
    var pStmtPromoYr: PreparedStatement = null
    var prstIns: PreparedStatement = null
    var prstInsAbang: PreparedStatement = null
    val con = if (sqlCon != null) sqlCon else { isTransactional = false; RootApp.datasource.getConnection() }
    val eksgXdID = storeQtyGlue.getEksgId(eksgID, con)
    try {
      con.setAutoCommit(false)
      prstIns = con.prepareStatement("insert into ZB_TEMP_ARTVARGEBI_SUPP (art_nr,var ,gebi_nr,LIEF_NR ) values( ?,?,?,? )")
      artList.foreach( ele =>{
        val artNr = ele.artNr
        val varNr = ele.varNr
        val gebiNr=ele.gebiNr
        val vkgebiNr = ele.salesBdl
        prstIns.setInt(1, artNr)
        prstIns.setInt(2, varNr)
        prstIns.setInt(3, gebiNr)
        prstIns.setInt(4, vkgebiNr)
        prstIns.addBatch()
      })
      prstIns.executeBatch()  
      log.debug(" isPromoAllowedQry Query " + PromoArtStoreLevelQry)
      artListPrst = con.prepareStatement(PromoArtStoreLevelQry)
      artListPrst.setInt(1, stHierLfd)
      artListPrst.setDate(2,DateUtil.getCurrentDate())
      artListPrst.setInt(3, stHierLfd)
     // artListPrst.setInt(4, eksgXdID)
      rs = artListPrst.executeQuery()
      con.commit()
      while (rs.next()) {
        if(stHierLfd != 0){
        prstIns.setInt(1, rs.getInt("art_nr"))
        prstIns.setInt(2, rs.getInt("var"))
        prstIns.setInt(3, rs.getInt("vkGebiNr"))
        prstIns.setLong(4, rs.getLong("promoId"))
        prstIns.addBatch()
        }
        result.+=(ArticlePromotionEntity(
          rs.getInt("art_nr"),
          rs.getInt("var"),
          rs.getInt("ekGebiNr"),
          rs.getInt("vkGebiNr"),
          rs.getLong("promoId"),
          rs.getFloat("promoPrice"),
          rs.getDate("validFrom"),
          rs.getDate("validTo"),
          0l,
          salesPrice = rs.getFloat("salesprice"),
          promoType = rs.getString("promoType")))
      }
    
       
  /** get the sales(abgang) information for articles,  articles are inserted into temp table and get abgang only to that articles */
      if (result.size > 0 && stHierLfd != 0) {
        prstIns.executeBatch()
        getPromoSalesInfo4ArtList(stHierLfd, result, con)
      }
  } catch {
      case sqlE: SQLException => {
        log.error("getArtPormoListSQ() operation isfailed" , sqlE )
      }
      case e: Exception => {
        log.error("getArtPormoListSQ() operation is failed" , e )
      }
    } finally {
      if (artListPrst != null) artListPrst.close()
      if (rs != null) rs.close()
       if(prstIns != null) prstIns.close
       if (!isTransactional) con.close()
    } //end of finally
    result
  } // end of getArtPormoListSQ


   /**
  * To get stores promotion  Info for an article
   */
  def getArtStorePromoInfo(promoDate: Date, avg: ArtVarGeb, sqlCon: Connection = null) = {
    val result = ListBuffer[Int]()
    var pStmt: PreparedStatement = null
    var rs: java.sql.ResultSet = null
    var isTransactional = true
    val con = if (sqlCon != null) sqlCon else { isTransactional = false; RootApp.datasource.getConnection() }
    try {
      log.debug(" getArtStorePromoInfo Query " + storePromoListQry)
      pStmt = con.prepareStatement(storePromoListQry)
      pStmt.setInt(1, avg.artNo)
      pStmt.setInt(2, avg.varNo)
      pStmt.setInt(3, getVKGebiNr(avg))
      pStmt.setDate(4, DateUtil.toSqlDate(promoDate))
      pStmt.setDate(5, DateUtil.toSqlDate(promoDate))
      pStmt.setDate(6, DateUtil.toSqlDate(promoDate))

      rs = pStmt.executeQuery()
      while (rs.next()) {
        result.+=(rs.getInt("sid"))
      }

    } catch {
      case sqlE: SQLException => {
        log.error("getArtListPromoInfo() operation isfailed" , sqlE)
      }
      case e: Exception => {
        log.error("getArtListPromoInfo() operation is failed" , e)
      }
    } finally {
      if (pStmt != null) pStmt.close()
      if (rs != null) rs.close()
      if (!isTransactional) con.close()
    } //end of finally
    result
  } // end of getArtListPromoInfo
  
  /**To get sales bundle number to article .*/
  def getVKGebiNr(avg:ArtVarGeb): Int = {
    var vkGebiNr = avg.gebNo
    try{
    val artDcStInfoMap = RootApp.proxyMD.getArtDCStoreInfoMap()
    val artDcStResultMap = artDcStInfoMap.filter(ele => (ele.projStatus.equalsIgnoreCase("IWO") && ele.bkCode <= 2)).groupBy(_.avg)
     vkGebiNr =  artDcStResultMap.contains(avg) match {
        case true =>artDcStResultMap(avg).head.vkBdlNr
        case false => avg.gebNo 
      }
    }catch{
      case ex:Exception => log.error("getVKGebiNr() operation is failed" , ex) 
    }
    vkGebiNr
  }

  /*get the sales(abgang) information  for promotiion....old method */
 /* private def getPromoSalesInfo(promoId: Long, promoYr: Int, stHiefLfd: Int, promoEntity: ArticlePromotionEntity, con: Connection): Float = {
    var salesInfo = 0f
    var rs: java.sql.ResultSet = null
    var isExistPromoYr = false
    var pStmtSaleInfo: PreparedStatement = null
    try {
      pStmtSaleInfo = con.prepareStatement(qry4SaleInfo.toString())
      log.debug(" qry4SaleInfo:" + qry4SaleInfo.toString())
      pStmtSaleInfo.setLong(1, promoYr)
      pStmtSaleInfo.setInt(2, promoEntity.artNr)
      pStmtSaleInfo.setInt(3, promoEntity.varNr)
      pStmtSaleInfo.setInt(4, promoEntity.vkGebiNr)
      pStmtSaleInfo.setLong(5, promoEntity.promotionId)
      pStmtSaleInfo.setInt(6, stHiefLfd)
      rs = pStmtSaleInfo.executeQuery()
      while (rs.next()) {
        salesInfo = rs.getFloat("sales")
      } //end of while
    } catch {
      case e: Exception =>
        log.error(" getPromoSalesInfo() falied " , e)
        throw e
    } finally {
      if (pStmtSaleInfo != null) pStmtSaleInfo.close()
      if (rs != null) rs.close()
    }
    salesInfo
  } *///end of getsalesInfo 
  
  /*get the sales(abgang) information  for promotion added in CZ_SK_GAP29_enhance_store_quantity_screen_by_UFO_attributes demand*/
  private def getPromoSalesInfo4ArtList( stHiefLfd: Int, promoEntityList: ListBuffer[ArticlePromotionEntity], con: Connection): Float = {
    var salesInfo = 0f 
    var rs: java.sql.ResultSet = null
    var isExistPromoYr = false
    var pStmtSaleInfo: PreparedStatement = null
    val salesMap = HashMap[(Int,Int,Int,Long),Float]()
    try {
      pStmtSaleInfo = con.prepareStatement(salesInfoQry.toString())
      log.debug(" salesInfoQry:" + salesInfoQry.toString())
      
      pStmtSaleInfo.setInt(1, stHiefLfd)
      rs = pStmtSaleInfo.executeQuery()
      while (rs.next()) {
        salesMap.+=((rs.getInt("art_nr"),rs.getInt("var"),rs.getInt("vk_gebi_nr"),rs.getLong("werb_id")) -> rs.getFloat("sales"))
      } //end of while
      promoEntityList.map(ele => {
        salesMap.contains((ele.artNr, ele.varNr, ele.vkGebiNr, ele.promotionId)) match {
          case true  => ele.abgang = salesMap.get((ele.artNr, ele.varNr, ele.vkGebiNr, ele.promotionId)).get
          case false => /*nothing to do*/ }
      })
    } catch {
      case e: Exception =>
        log.error(" getPromoSalesInfo4ArtList() falied " , e)
        throw e
    } finally {
      if (pStmtSaleInfo != null) pStmtSaleInfo.close()
      if (rs != null) rs.close()
    }
    salesInfo
  } //end of getsalesInfo 

  /*get promotion year information  for promotiion*/
  def getPromoYear(promoId: Long, con: Connection): Int = {
    var promoYr = 0
    var rs: java.sql.ResultSet = null
    var isExistPromoYr = false
    var pStmtDefPromoYr: PreparedStatement = null
    var pStmtPromoYr: PreparedStatement = null
    try {
      pStmtPromoYr = con.prepareStatement(qry4PromoYear.toString())
      pStmtDefPromoYr = con.prepareStatement(qry4DefaultPromoYear.toString())
      pStmtPromoYr.setLong(1, promoId)
      rs = pStmtPromoYr.executeQuery()
      while (rs.next()) {
        promoYr = rs.getInt("promoYr")
        isExistPromoYr = true
      } //end of while

      isExistPromoYr match {
        case false => promoYr = getDefPromoYear(con, pStmtDefPromoYr)
        case _     => /**/
      }
    } catch {
      case e: Exception =>
        log.error(" getPromoYear() falied " , e)
        throw e
    } finally {
      if (rs != null) rs.close()
      if (pStmtPromoYr != null) pStmtPromoYr.close()
      if (pStmtDefPromoYr != null) pStmtDefPromoYr.close()

    }
    promoYr
  } //end of getPromoYear     

  /*get default promotion year information  for promotiion*/
  def getDefPromoYear(con: Connection, pStmt: PreparedStatement): Int = {
    var defPromoYr = 0
    var rs: java.sql.ResultSet = null
    try {
      rs = pStmt.executeQuery()
      while (rs.next()) defPromoYr = rs.getInt("yr")

    } catch {
      case e: Exception =>
        log.error(" getDefPromoYear() falied " , e )
        throw e
    } finally {
      if (rs != null) rs.close()
    }
    defPromoYr
  } //end of getDefPromoYear  
  
   /**
   *     UFM-496 Performance bottle neck on navigation from Article to store panel in STAS/SA/OM ..etc processes
   * */
   def getPromoStoreIds(artList: Set[ArtVarGeb], ddSid: java.util.Date) = future {
    var result = Set[(ArtVarGeb, Int)]()
    var con: Connection = null
    var prstIns: PreparedStatement = null
    try {
        con = RootApp.datasource.getConnection()
        con.setAutoCommit(false)
        prstIns = con.prepareStatement("insert into ZB_TEMP_ARTVARGEBI (art_nr,var ,gebi_nr ) values( ?,?,? )")
        artList.foreach(ele => {
        prstIns.setInt(1, ele.artNo)
        prstIns.setInt(2, ele.varNo)
        prstIns.setInt(3, ele.gebNo)
        prstIns.addBatch()
      }) // end of foreach loop
      prstIns.executeBatch()
      
     result =  getPromoStores(ddSid, con)
      
       if (con != null) con.commit
    } catch {
      case e: Exception => log.error("getPromoStoreIds failed", e)
    } finally {
      if (con != null) con.close
      if (prstIns != null) prstIns.close
    }
    result
  }
  
   /**
   *     UFM-496 Performance bottle neck on navigation from Article to store panel in STAS/SA/OM ..etc processes
   * */

  def getPromoStores(promoDate: java.util.Date, sqlCon: Connection = null): Set[(ArtVarGeb, Int)] = {
    var result = Set[(ArtVarGeb, Int)]()
    var prst: PreparedStatement = null
    var rs: ResultSet = null
    var isTransactional = true
    val con = if (sqlCon != null) sqlCon else { isTransactional = false; RootApp.datasource.getConnection() }
    try {
      prst = con.prepareStatement(listOfPromotionStoresQry)
      prst.setDate(1, DateUtil.toSqlDate(promoDate))
      prst.setDate(2, DateUtil.toSqlDate(promoDate))
      prst.setDate(3, DateUtil.toSqlDate(promoDate))
      rs = prst.executeQuery()
      while (rs.next()) {

        result.+=((ArtVarGeb(rs.getInt("artNr"), rs.getInt("var"), rs.getInt("gebiNr")), rs.getInt("sid")))
      }

    } catch {
      case sqlE: SQLException => {
        log.error("getPromoStores() operation isfailed", sqlE)
      }
      case e: Exception => {
        log.error("getPromoStores() operation is failed", e)
      }
    } finally {
      if (prst != null) prst.close()
      if (rs != null) rs.close()
      if (!isTransactional) con.close()
    }
    result
  }

  val salesPriceQry = """
			select null werb_id, null vk_preis_eur, NB003K01.NB003P05_GET_VK (?,?,?,(SELECT hier_lfd FROM zb_vl WHERE kz_aktiv = 1 AND kz_mgl = 0 AND sub_in_hier_lfd IS NULL),?,?) NWW_VK_PREIS from dual 
	 """

  val promoPriceQry = """
	  SELECT zuo.werb_id, 
	         zuo.vk_preis_eur, 
	         NB003K01.NB003P05_GET_VK (?,?,?,(SELECT hier_lfd FROM zb_vl WHERE kz_aktiv = 1 AND kz_mgl = 0 and sub_in_hier_lfd is null),?,?) NWW_VK_PREIS
	  FROM nb_werb_art_vk_preis_bkz_view zuo
	  WHERE (zuo.art_nr, zuo.var, zuo.gebi_nr) in ((?,?,?))
	    AND zuo.hier_lfd_bkz in (select hier_lfd from zb_rt_bkz2_view
	                                WHERE trunc(?) between gueltig_ab and gueltig_bis
	                                  AND bkz = ?)
	    AND (trunc(?) between zuo.zeitr_von and zuo.zeitr_bis
	        or trunc(?+1) between zuo.zeitr_von and zuo.zeitr_bis)
	 """

  val commentQry = """
		SELECT mbta.kommentar
		FROM zb_t_markt_best_temp_art_xd mbta,
		     zb_projektartikel_xd proj,
		     zb_t_markt_best_temp_xd mbt
		WHERE proj.art_nr = ?
		    AND proj.var = ?
		    AND proj.gebi_nr = ?
		    AND trunc(?) between proj.gueltig_ab and proj.gueltig_bis
		    AND proj.projektartikel_xd_id = mbta.projektartikel_xd_id
		    AND mbta.markt_best_temp_xd_id = mbt.markt_best_temp_xd_id
		    AND mbta.liefer_dat = ?
		    AND mbt.hier_lfd = (SELECT hier_lfd 
		                          FROM zb_rt_bkz2_view 
		                          WHERE bkz = ? 
		                            AND trunc(?) between gueltig_ab and gueltig_bis)
			  """
  /**
   * To get promotion  Info of articles
   */
  def artPromoQuery(avg: ArtVarGeb, isNextDayConsider: Boolean, isReq14DaysPromo:Boolean,isOnlySqArt:Boolean=false) = {
    val qry = new StringBuffer("")
    qry.append(""" select distinct   nw.werb_id as promoId, 
            nwa.art_nr,nwa.var,nwa.gebi_nr vkGebiNr, proart.gebi_nr ekGebiNr
                    ,nwz.zeitr_von as validFrom
                    ,nwz.zeitr_bis as validTo
                    ,rtw.werbetraeger_bez as promoType
                    ,nwa.vk_preis_eur as promoPrice""")
                    if(isReq14DaysPromo)qry.append(""", zb450k01.get_sales_price(nwa.art_nr,nwa.var,nwa.gebi_nr, ?,trunc(nwz.zeitr_von-1)) salesprice """) 
                    else  qry.append(""", 0 salesprice """)
            qry.append("""from  
            nb_werb_zeitraeume  nwz
            ,nb_werbungen nw
            ,rt_werbetraeger rtw
            ,nb_werb_artikel nwa
            , zb_projektartikel_xd proart""")
           if(isOnlySqArt) qry.append(""",ZB_TEMP_ARTVARGEBI avg""")
           qry.append(""" where 1          =   1 
            and nwz.zeitr_id = nw.zeitr_id
            and nw.werb_id   = nwa.werb_id
              """)
    if (isReq14DaysPromo) qry.append("""and ( trunc(nwz.zeitr_von)  <= trunc( ? + 14)  """) 
    else qry.append(""" and (trunc(?) between trunc(nwz.zeitr_von) and trunc(nwz.zeitr_bis)""")
    if (isNextDayConsider) qry.append("""or trunc(? +1) between trunc(nwz.zeitr_von) and trunc(nwz.zeitr_bis)""")
    qry.append(""") and trunc(?) between trunc(proart.gueltig_ab) and trunc(proart.gueltig_bis)""")
    if (avg != null) qry.append("""   and nwa.art_nr   = ?  and nwa.var      = ?  """)
    qry.append(""" and nwa.art_nr = proart.art_nr  and nwa.var = proart.var """)
    qry.append(""" and nw.werbetraeger = rtw.werbetraeger and trunc(sysdate) between rtw.gueltig_ab and rtw.gueltig_bis """)
    if(isOnlySqArt)qry.append(""" and avg.art_nr = proart.art_nr  and avg.var = proart.var """)
    qry.append("""
             and nwz.hier_lfd  =?
             AND nw.kz_abwicklung not in (0,2)
             order by nwz.zeitr_bis desc """)

  }

  val qry4PromoYear = """
                      select werb_jahr  as promoYr
                                         FROM  nb_werb_ausgaben_view
                                        WHERE  werb_id = ? 
   
   """

  val qry4DefaultPromoYear = """ select TO_NUMBER( TO_CHAR (SYSDATE, 'YYYY')) as yr from dual """

  val qry4SaleInfo = """
      SELECT   
            NVL(SUM(menge_kolli), 0) as sales
            FROM nw_bewegung_art_werb
           WHERE  1=1 
          AND bewegungs_sl = 2
              AND werb_jahr   = ?
             AND art_nr       = ?
             AND var          = ?
             AND vk_gebi_nr   = ?
             AND werb_id      = ?
             AND hier_lfd     = ? 
  """

  val storePromoListQry = """
    SELECT bkz.bkz As sid
        FROM nb_werb_artikel_bkz_view nwa, zb_rt_bkz2_view bkz
        WHERE
            (art_nr, var, gebi_nr) in ((?, ?, ?))
      AND nwa.hier_lfd_bkz = bkz.hier_lfd
      AND trunc(?) between bkz.gueltig_ab and bkz.gueltig_bis
      AND nwa.werb_id in 
            (SELECT nw.werb_id
             FROM nb_werbungen nw
             WHERE   nw.kz_abwicklung not in (0,2)
             AND EXISTS (SELECT * 
                           FROM nb_werb_zeitraeume nwz
                           WHERE nw.zeitr_id = nwz.zeitr_id
                            AND (? BETWEEN nwz.zeitr_von AND nwz.zeitr_bis
                              OR ?+1 BETWEEN nwz.zeitr_von AND nwz.zeitr_bis))) """  
  val salesInfoQry = """
    SELECT distinct s.art_nr,s.var,s.vk_gebi_nr,s.werb_id, NVL(SUM(menge_kolli), 0) as sales
            FROM nw_bewegung_art_werb s,nb_werb_ausgaben_view y, ZB_TEMP_ARTVARGEBI_SUPP art
           WHERE  1=1 
          AND bewegungs_sl = 2
              AND s.werb_jahr   = (y.werb_jahr)
              and  y.werb_id = s.werb_id
             AND s.art_nr       = art.art_nr
             AND s.var          = art.var
             AND s.vk_gebi_nr   =art.gebi_nr
             AND s.werb_id      = art.lief_nr
             AND s.hier_lfd     = ? 
             group by s.art_nr,s.var,s.vk_gebi_nr,s.werb_id """

  
   /*
  * Query to get article promotions at store level for the past and  next 14 days
  */
  val PromoArtStoreLevelQry ="""
             select distinct stpromo.werb_id as promoId, stpromo.art_nr as art_nr, stpromo.var as var,
                sale.gebi_nr as ekGebiNr,sale.LIEF_NR as vkGebiNr,
                stpromo.zeitr_von as validFrom, stpromo.zeitr_bis as validTo ,
                stpromo.vk_preis_eur as promoPrice
                , zb450k01.get_sales_price(stpromo.art_nr,stpromo.var,stpromo.gebi_nr,?,trunc(stpromo.zeitr_von-1)) salesprice
                , rtw.werbetraeger_bez as promoType
                from nb_werb_art_vk_preis_bkz_view stpromo, nb_werbungen promo, rt_werbetraeger rtw
                , ZB_TEMP_ARTVARGEBI_SUPP sale
                where 1 = 1
                and ( trunc(stpromo.zeitr_von)  <= trunc( ? + 14) )
                and promo.werb_id = stpromo.werb_id
                and stpromo.art_nr = sale.art_nr
                and stpromo.var = sale.var
                and stpromo.gebi_nr=sale.lief_nr
                and promo.werbetraeger = rtw.werbetraeger
                and trunc(sysdate) between rtw.gueltig_ab and rtw.gueltig_bis
                and promo.kz_abwicklung not in (0,2)
                and stpromo.hier_lfd_bkz = ?
    """ 
  
  /**
   *     UFM-496 Performance bottle neck on navigation from Article to store panel in STAS/SA/OM ..etc processes
   * */
  
   val listOfPromotionStoresQry = """
     
   SELECT temp.art_nr artNr,
  temp.var var,
  temp.gebi_nr gebiNr,
  bkz.bkz sid
FROM nb_werb_artikel_bkz_view nwa,
  zb_rt_bkz2_view bkz,
  zb_temp_artvargebi temp
WHERE 1              =1
AND nwa.art_nr       =temp.art_nr
AND nwa.var          =temp.var
AND nwa.gebi_nr      =zb300k01.get_vk_gebi_nr (temp.art_nr,temp.var,temp.gebi_nr)
AND nwa.hier_lfd_bkz = bkz.hier_lfd
AND TRUNC(?) BETWEEN bkz.gueltig_ab AND bkz.gueltig_bis
AND nwa.werb_id IN
  (SELECT nw.werb_id
  FROM nb_werbungen nw
  WHERE nw.kz_abwicklung NOT IN (0,2)
  AND EXISTS
    (SELECT *
    FROM nb_werb_zeitraeume nwz
    WHERE nw.zeitr_id = nwz.zeitr_id
    AND (? BETWEEN nwz.zeitr_von AND nwz.zeitr_bis
    OR ?+1 BETWEEN nwz.zeitr_von AND nwz.zeitr_bis)
    )
  )
   
    """

}