package net.metrosystems.ufm.common.masterdata

import java.sql.{ ResultSet, SQLException }
import java.util.Date
import scala.annotation.serializable
import scala.collection.mutable.ListBuffer
import net.metrosystems.base.persistence.DBGlue
import net.metrosystems.base.util.DateUtil
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.RootApp
import net.metrosystems.ufm.common.calc.ArtVarGeb
import net.metrosystems.ufm.common.util.UFMUtils
import net.metrosystems.base.web.RootAppConstants
import scala.concurrent._
import ExecutionContext.Implicits.global
import scala.util.Success
import scala.util.Failure

@serializable
class ArtDCStoreInfoGlue extends DBGlue[ArtDCStoreInfoEntity] {
  def defaultMapping = (rs: ResultSet) => new ArtDCStoreInfoEntity(
    rs.getLong("proj_id"),
    rs.getDate("from_dt"),
    rs.getDate("to_dt"),
    rs.getInt("art_nr"),
    rs.getInt("var_nr"),
    rs.getInt("gebi_nr"),
    rs.getInt("vk_gb_nr"),
    rs.getInt("dc_nr"),
    rs.getInt("hier_lfd"),
    rs.getByte("bk_code"),
    rs.getString("proj_status"))
  val artDCStoreQry = """
    SELECT zpx.projekt_xd_id proj_id,
     greatest(zmnad.gueltig_ab, zpx.gueltig_ab) from_dt, 
     least(zmnad.gueltig_bis, zpx.gueltig_bis)  to_dt, 
     zmnad.art_nr art_nr, 
     zmnad.var var_nr, 
     zmnad.ek_gebi_nr gebi_nr, 
     zmnad.vk_gebi_nr vk_gb_nr, 
     zmnad.lief_nr dc_nr, 
     zmnad.hier_lfd hier_lfd, 
     zmnad.sperr_stat bk_code,
     zpax.status proj_status
      FROM  ZB_PROJEKTARTIKEL_XD zpx, ZB_LAEGER zl, ZB_MA_NWW_AUFL_DAT zmnad, zb_projekte_xd zpax
      WHERE exists (
      SELECT rt2.hier_lfd  FROM zb_rt_bkz2_view rt2, zb_vl zv, rt_vl2 rv 
     """ + StoreInfoGlue.storeWhereClause + """   and zmnad.hier_lfd  = rt2.hier_lfd
       )       
      AND (TRUNC( ? ) BETWEEN zmnad.GUELTIG_AB AND zmnad.GUELTIG_BIS OR TRUNC( ? ) < zmnad.GUELTIG_AB)
      AND zpx.art_nr = zmnad.art_nr
      AND zpx.var = zmnad.var
      AND zpx.gebi_nr = zmnad.ek_gebi_nr
      AND (TRUNC( ? ) BETWEEN zpx.GUELTIG_AB AND zpx.GUELTIG_BIS   OR TRUNC( ? ) < zpx.GUELTIG_AB)
      AND zmnad.LIEF_NR = zl.LIEF_NR
      AND AKTIV_STATUS = 0
      AND GUELTIG_KZ = 1
      AND zmnad.sperr_stat <= 2 
      AND zpx.projekt_xd_id = zpax.projekt_xd_id
      AND zpax.status != 'CLO'
    """

   val artDCStoreQry_allStores = """
    SELECT zpx.projekt_xd_id proj_id,
     greatest(zmnad.gueltig_ab, zpx.gueltig_ab) from_dt, 
     least(zmnad.gueltig_bis, zpx.gueltig_bis)  to_dt,  
     zmnad.art_nr art_nr, 
     zmnad.var var_nr, 
     zmnad.ek_gebi_nr gebi_nr, 
     zmnad.vk_gebi_nr vk_gb_nr, 
     zmnad.lief_nr dc_nr, 
     zmnad.hier_lfd hier_lfd, 
     zmnad.sperr_stat bk_code,
     zpax.status proj_status
      FROM  ZB_PROJEKTARTIKEL_XD zpx, ZB_LAEGER zl, ZB_MA_NWW_AUFL_DAT zmnad, zb_projekte_xd zpax
      WHERE exists (
      SELECT rt2.hier_lfd  FROM rt_bkz2 rt2, zb_vl zv, rt_vl2 rv
   	WHERE TRUNC( ? ) BETWEEN rt2.GUELTIG_AB AND rt2.GUELTIG_BIS 
       AND rt2.BKZ != c02k01.C02P02_GET_PAR_N('ZB', 'SIEBEL_STORE',555 )
       AND rt2.KZ_WWS != 899
       AND NVL(rt2.kz_bkz_art,0) = 0
       AND rt2.vl = rv.vl
       AND rv.hier_lfd = zv.hier_lfd
       AND zv.kz_aktiv = 1
       AND TRUNC( ? ) BETWEEN rv.GUELTIG_AB AND rv.GUELTIG_BIS
     and zmnad.hier_lfd  = rt2.hier_lfd
       )       
      AND (TRUNC( ? ) BETWEEN zmnad.GUELTIG_AB AND zmnad.GUELTIG_BIS OR TRUNC( ? ) < zmnad.GUELTIG_AB)
      AND zpx.art_nr = zmnad.art_nr
      AND zpx.var = zmnad.var
      AND zpx.gebi_nr = zmnad.ek_gebi_nr
      AND (TRUNC( ? ) BETWEEN zpx.GUELTIG_AB AND zpx.GUELTIG_BIS   OR TRUNC( ? ) < zpx.GUELTIG_AB)
      AND zmnad.LIEF_NR = zl.LIEF_NR
      AND AKTIV_STATUS = 0
      AND GUELTIG_KZ = 1
      AND zmnad.sperr_stat <= 2 
      AND zpx.projekt_xd_id = zpax.projekt_xd_id
      AND zpax.status != 'CLO'
"""
val artDCStoreQry_allStores_delta = " AND not exists(" + artDCStoreQry + ")"

  var appendArticleClause = """
    AND zpx.art_nr = ? 
    AND zpx.var = ?
    AND zpx.gebi_nr = ?
   """

  var refreshQuery = """
   select distinct art_nr, var, gebi_nr from (
       -- changed Activation Values
       select distinct a.art_nr, a.var, b.gebi_nr 
        from ma_nww_hier_var_aktiv_dat_jn a
           , zb_projektartikel_xd b
           , zb_projekte_xd c
       where a.art_nr = b.art_nr
         and a.var = b.var
         and jn_datetime  between (sysdate - (? / 86400)) and sysdate
         and jn_operation in ('DEL', 'UPD')
         and (trunc(sysdate) between b.gueltig_ab and b.gueltig_bis or sysdate < b.gueltig_ab)
         and b.projekt_xd_id = c.projekt_xd_id
         and trunc(sysdate) between c.zeitr_von and c.zeitr_bis
         and c.status != 'CLO'
      union all
        -- changed Blocking status Values   
        select distinct a.art_nr, a.var, a.ek_gebi_nr gebi_nr
          from ma_nww_hier_liefweg_dat_jn  a 
             , zb_projektartikel_xd b
             , zb_laeger  c
             , zb_projekte_xd d
          where jn_datetime  between (sysdate - (? / 86400)) and sysdate 
          and (trunc(sysdate) between b.gueltig_ab and b.gueltig_bis or sysdate < b.gueltig_ab)
          and a.art_nr = b.art_nr 
          and a.var = b.var 
          and a.ek_gebi_nr = b.gebi_nr
          and c.lief_nr = a.lief_nr  
          and d.projekt_xd_id = b.projekt_xd_id
          and trunc(sysdate) between zeitr_von and zeitr_bis
          and d.status != 'CLO'
      union all 
        -- UFM Article Definition changed
        select distinct a.art_nr, a.var, a.gebi_nr 
          from zb_projektartikel_xd a
             , zb_projekte_xd b
         where a.letz_aend_dat  between (sysdate - (? / 86400)) and sysdate
           and a.projekt_xd_id = b.projekt_xd_id
           and b.status != 'CLO'
           and trunc(sysdate) between b.zeitr_von and b.zeitr_bis
       )
"""

  //  def load(artNr: ArtVarGeb) = RootApp.glue.articleInfo.get(artNr)
  def load(id: Int) = _load("", List(id)).head
  def loadAll() = _load("", Nil)

  def save() = {}
  def save(entitiy: ArtDCStoreInfoEntity) = {}
  def update(entity: ArtDCStoreInfoEntity) = {}

  private var artDCStoreInfoCurrentAndFuture: List[ArtDCStoreTreeEntity] = List()
  doReload()

  private var temp: List[ArtDCStoreTreeEntity] = null

  private var artList: List[ArtVarGeb] = null

  private var singleArtDCSt: List[ArtDCStoreTreeEntity] = null

  def getArtDCStoreInfoMap(validDate: Date = new Date(), artVG: ArtVarGeb = null, isRefreshReq: Boolean = true): List[ArtDCStoreTreeEntity] = {
    //The refresh is called first in order to get latest information even though
    //the in-memory will be refreshed for every 10 min because any change in 
    //project article should be available immediately

    if (isRefreshReq) doRefresh()

    /*20130930:Narendra:IM20833893: comparison to be done without time stamp*/
    val validityDate = DateUtil.getShiftedDay(validDate, 0)
    var artDCStoreList = if (DateUtil.isCurrDateMinus30(validityDate)) {
      loadArtDCStoreInfoSync(validityDate, artVG).filter(artDCSt =>
        validityDate.compareTo(artDCSt.fromDt) >= 0 && validityDate.compareTo(artDCSt.toDt) <= 0)
    } else {
      artDCStoreInfoCurrentAndFuture.filter(artDCSt =>
        validityDate.compareTo(artDCSt.fromDt) >= 0 && validityDate.compareTo(artDCSt.toDt) <= 0)
    }
    if (artVG != null) {
      artDCStoreList = artDCStoreList.filter(p => p.avg == artVG)
      if (artDCStoreList.isEmpty) {
        artDCStoreList = loadArtDCStoreInfoSync(validityDate, artVG).filter(artDCSt =>
          validityDate.compareTo(artDCSt.fromDt) >= 0 && validityDate.compareTo(artDCSt.toDt) <= 0)
      }
    }
    return artDCStoreList
  }

  def getArtDCStoreInfoMap_allStores(validDate: Date = new Date(), artVG: ArtVarGeb = null): List[ArtDCStoreTreeEntity] = {
    //The refresh is called first in order to get latest information even though
    //the in-memory will be refreshed for every 10 min because any change in 
    //project article should be available immediately
    val refDate = if (DateUtil.isCurrDateMinus30(validDate)) validDate else DateUtil.getShiftedDay(validDate,-30)
    if(DateUtil.isCurrDateMinus30(validDate)) {
      temp = loadArtDCStoreInfoSync_allStores(refDate, artVG,validDate)
    } else {
    temp = artDCStoreInfoCurrentAndFuture ++ loadArtDCStoreInfoSync_allStores(refDate,null,validDate)
    artList = getUpdatedArticles()
    if (artList.size > 0) {
      artList.foreach(art => {
        singleArtDCSt = loadArtDCStoreInfoSync_allStores(refDate, art,validDate)
        temp = temp.filterNot(_.avg == art) ++ singleArtDCSt
        //            temp = (temp diff  singleArtDCSt) ++ singleArtDCSt
      })
//!!!!danger!!!! Once this is done the base in-memory is filled with non operative stores !!!!danger!!!!      
//      artDCStoreInfoCurrentAndFuture = temp
    }      
    }

    var artDCStoreList = temp.filter(artDCSt => validDate.compareTo(artDCSt.fromDt) >= 0 && validDate.compareTo(artDCSt.toDt) <= 0)
    if (artVG != null) {
      artDCStoreList = artDCStoreList.filter(p => p.avg == artVG)
      if (artDCStoreList.isEmpty) {
        artDCStoreList = loadArtDCStoreInfoSync_allStores(refDate, artVG,validDate).filter(artDCSt =>
          validDate.compareTo(artDCSt.fromDt) >= 0 && validDate.compareTo(artDCSt.toDt) <= 0)
      }
    }
    return artDCStoreList
  }

  private def loadArtDCStoreInfo(validityDate: Date = new Date(), artVG: ArtVarGeb = null) = future {
    loadArtDCStoreInfoSync(validityDate, artVG)
  }
  
  private def loadArtDCStoreInfoSync(validityDate: Date = new Date(), artVG: ArtVarGeb = null): List[ArtDCStoreTreeEntity] = {
    var queryToExecute = artDCStoreQry //+ " AND zmnad.hier_lfd IN ( " + listOfStores +" )"
    var artDCStoreList = ListBuffer[ArtDCStoreTreeEntity]()
    var artInfoEntityList = List[ArtDCStoreInfoEntity]()
    val validFromMinus30 = DateUtil.getShiftedDay(validityDate, -30)
    var paramList:List[Any] = List.fill(2)(validityDate):::List.fill(4)(validFromMinus30)
    if (artVG != null) {
      paramList = paramList ++ List(artVG.artNo, artVG.varNo, artVG.gebNo)
      queryToExecute = queryToExecute + " " + appendArticleClause
    }

    /**
     * Read Article DC and Store info from local file system first if available
     */
    if (RootApp.isLocal) {
      log.debug("@@@@Local server on Windows machine......")
      artInfoEntityList = UFMUtils.readArticleInfoFromFile(RootAppConstants.ART_DC_STORE_INFO).asInstanceOf[List[ArtDCStoreInfoEntity]]
      if (artInfoEntityList.size == 0) {
        artInfoEntityList = _load(queryToExecute, paramList)
        /**
         * The below method call is to write the Article information
         * into the local file system.
         */
        UFMUtils.wirteAfticleInfoToFile(artInfoEntityList)
      }
    } else {
      artInfoEntityList = _load(queryToExecute, paramList)
      log.debug("@@@@In-memory Master Aricle DC Store Data loaded")
    }
    artInfoEntityList.foreach(ele => {
      artDCStoreList.append(ArtDCStoreTreeEntity(ArtVarGeb(ele.artNr, ele.varNr, ele.gebiNr),
        ele.projId, ele.fromDt, ele.toDt, ele.vkBdlNr, ele.dcId, ele.hierLfd, ele.bkCode, ele.projStatus))
    })

    log.debug("@@@@In-memory Aricle DC Store relation loaded")
    return artDCStoreList.toList
  }

  private def loadArtDCStoreInfoSync_allStores(validityDate: Date = new Date(), artVG: ArtVarGeb = null, orgDate:Date =new Date()): List[ArtDCStoreTreeEntity] = {
    var queryToExecute = artDCStoreQry_allStores //+ " AND zmnad.hier_lfd IN ( " + listOfStores +" )"
    var artDCStoreList = ListBuffer[ArtDCStoreTreeEntity]()
    var artInfoEntityList = List[ArtDCStoreInfoEntity]()
//    val validFromMinus30 = DateUtil.getShiftedDay(validityDate, -30)
    var paramList:List[Any] = List.fill(2)(orgDate) ::: List.fill(4)(validityDate)
    if(!DateUtil.isCurrDateMinus30(orgDate)) {
      queryToExecute = queryToExecute + artDCStoreQry_allStores_delta
      paramList = List.fill(2)(orgDate) ::: List.fill(4)(validityDate):::List.fill(2)(orgDate) ::: List.fill(4)(validityDate)
    }     
    if (artVG != null) {
      paramList = paramList ++ List(artVG.artNo, artVG.varNo, artVG.gebNo)
      queryToExecute = queryToExecute + " " + appendArticleClause
    }
    
    artInfoEntityList = _load(queryToExecute, paramList)
    
    artInfoEntityList.foreach(ele => {
      artDCStoreList.append(ArtDCStoreTreeEntity(ArtVarGeb(ele.artNr, ele.varNr, ele.gebiNr),
        ele.projId, ele.fromDt, ele.toDt, ele.vkBdlNr, ele.dcId, ele.hierLfd, ele.bkCode, ele.projStatus))
    })

    log.debug("@@@@ In-memory Aricle DC Store relation loaded for all stores")
    return artDCStoreList.toList
  }

  /*
   * This method is used to refresh the in memory data
   */
  def doRefresh() {
    artList = getUpdatedArticles()
    if (artList.size > 0) {
      temp = artDCStoreInfoCurrentAndFuture
      artList.foreach(art => {
        singleArtDCSt = loadArtDCStoreInfoSync(new Date(), art)
        temp = temp.filterNot(_.avg == art) ++ singleArtDCSt
        //            temp = (temp diff  singleArtDCSt) ++ singleArtDCSt
      })
      artDCStoreInfoCurrentAndFuture = temp
    }
    log.debug("@@@@In-memory Aricle DC Store relation refreshed")
  }

  /*
   * This method is used to reload the in memory data
   */
  def doReload() {
   loadArtDCStoreInfo().onComplete {
      case Success(temp) =>{ artDCStoreInfoCurrentAndFuture = temp; log.debug("@@@@In-memory Aricle DC Store relation reloaded")}
      case Failure(list) =>
    }
  }

  /*
   * This method is used to run the refresh query to get the modified article list
   */
  def getUpdatedArticles() = {
    var resultList = new ListBuffer[ArtVarGeb]()
    val con = RootApp.datasource.getConnection()
    val delay = ProxyMD.IMDRefreshIntervalOverlap * 60
    try {
      val pstmt = con.prepareStatement(refreshQuery)
      pstmt.setInt(1, delay)
      pstmt.setInt(2, delay)
      pstmt.setInt(3, delay)
      val rs = pstmt.executeQuery()
      while (rs.next()) {
        val art_nr = rs.getInt("art_nr")
        val var_nr = rs.getInt("var")
        val gebi_nr = rs.getInt("gebi_nr")
        resultList.append(ArtVarGeb(art_nr, var_nr, gebi_nr))
      }
      if (rs != null) rs.close()
    } catch {
      case sqlE: SQLException => {
        log.error("Database error, Unable refresh the data", sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("Unable refresh the data " , e)
        throw e
      }
    } finally {
      log.debug("Articles to Refresh " + resultList.toList)
      if (con != null) con.close()
    } //end of try

    resultList.toList
  }

}

@serializable
case class ArtDCStoreInfoEntity(
  var projId: Long,
  var fromDt: Date,
  var toDt: Date,
  var artNr: Int,
  var varNr: Int,
  var gebiNr: Int,
  var vkBdlNr: Int,
  var dcId: Int,
  var hierLfd: Int,
  var bkCode: Byte,
  var projStatus: String)

@serializable
case class ArtDCStoreTreeEntity(
  var avg: ArtVarGeb,
  var projId: Long,
  var fromDt: Date,
  var toDt: Date,
  var vkBdlNr: Int,
  var dcId: Int,
  var hierLfd: Int,
  var bkCode: Byte,
  var projStatus: String)  
