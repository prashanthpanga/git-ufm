package net.metrosystems.ufm.common.masterdata

import java.io.File
import java.sql.ResultSet
import java.sql.SQLException
import java.util.Date
import scala.annotation.serializable
import scala.collection.immutable.HashMap
import scala.collection.mutable.ListBuffer
import net.metrosystems.ufm.common.util.UFMUtils
import net.metrosystems.base.persistence.DBGlue
import net.metrosystems.base.persistence.Persistable
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.util.DateUtil
import net.metrosystems.base.web.RootApp
import net.metrosystems.base.web.RootAppConstants
import net.metrosystems.ufm.common.calc.ArtVarGeb
import java.sql.Connection

import scala.concurrent._
import ExecutionContext.Implicits.global
import scala.util.Success
import scala.util.Failure


@serializable
class ArticleInfoGlue extends DBGlue[ArticleInfoEntity] {
  //Added additional entity for Article Online Description
  def defaultMapping = (rs: ResultSet) => new ArticleInfoEntity(
    rs.getInt("sg_nr"),
    rs.getInt("art_nr"),
    rs.getInt("var_number"),
    rs.getInt("bundle_number"),
    rs.getString("article_description"),
    rs.getString("var_description"),
    rs.getInt("content_bundle"),
    rs.getString("sorttext"),
    rs.getString("sizetext"),
    rs.getInt("eksg"),
    rs.getLong("proj_id"),
    rs.getString("web_info"),
    rs.getString("info"),
    rs.getDate("valid_from"),
    rs.getDate("valid_to"),
    rs.getInt("kgpiece"), // 20120430:BSR:kg/piece info          
    rs.getInt("projektartikelId"), // 20120529:BSR:projektartikelId info requires for flexible order adaption
    rs.getInt("vl_hier_lfd"),
    rs.getInt("subsys"),
    rs.getString("merchandiseGroup"),
    rs.getInt("CFANumber"),
    AdditionalArtInfoEntity(rs.getDate("mms_valid_from"), rs.getDate("mms_valid_to"), rs.getInt("projArtVLId"), rs.getInt("projVLId"), rs.getInt("exportKz"),rs.getBoolean("isSplitAllowed") ,rs.getInt("assortType"),rs.getString("projStatus"), rs.getInt("vkgebinr"))
    )
  //All UFM articles and IWO status is articles which are in work
  //Query is modified for Article Online Description, included MMSvalidity in such a way the greatest of valid from and least of valid to is taken
  var articleInfoWithValidityQry = """
          SELECT art.sg_nummer sg_nr,
            art.art_nr art_nr,
            art.var var_number,
            art.gebi_nr bundle_number,
            art.art_bez article_description,
            art.var_bez var_description,
            art.gebi content_bundle,
            art.sorten_text sorttext,
            art.groessen_text sizetext,
            art.eksg eksg,
            --art.kz_ek is_buy_bundle,
            --art.kz_vk is_sales_bundle,
            zpax.projekt_xd_id proj_id,
            zpax.werbe_info web_info,
            zpax.sonstige_info info,
            zpax.gueltig_ab valid_from,
            zpax.gueltig_bis valid_to,
            art.kgpiece     kgpiece, 
            art.cfa   CFANumber, 
            zpax.projektartikel_xd_id  projektartikelId,
            zv.hier_lfd vl_hier_lfd,
            ZB150K01.getSubsysNr(art.art_nr, art.var, art.gebi_nr, ?, zv.hier_lfd)  subsys,
    		art.merchandiseGroup as merchandiseGroup,
      		greatest(zpax.gueltig_ab, art.maj_gueltig_ab,art.mam_gueltig_ab, art.max_gueltig_ab) mms_valid_from,
    		least(zpax.gueltig_bis, art.maj_gueltig_bis, art.mam_gueltig_bis, art.max_gueltig_bis) mms_valid_to,
    		zpavx.projekt_art_vl_xd_id projArtVLId,
    		zpvx.projekt_vl_xd_id projVLId,
    		zpavx.export_kz exportKz,
    		zpx.is_split_allowed 	as isSplitAllowed,
    		zpx.kz_sortiment_typ	as assortType,
    		zpx.status	as projStatus,
        zb300k01.get_vk_gebi_nr(art.art_nr, art.var, art.gebi_nr,?) vkgebinr
          FROM zb_artikel_view art,
            zb_projektartikel_xd zpax,
            zb_projekte_xd zpx,
            zb_vl zv,
            ZB_PROJEKTE_VL_XD zpvx,
    		zb_projekt_art_vl_xd zpavx
          WHERE art.art_nr    = zpax.art_nr
          AND art.gebi_nr     = zpax.gebi_nr
          AND art.var         = zpax.var
          AND zpax.projekt_xd_id = zpx.projekt_xd_id
          AND zpvx.projekt_vl_xd_id=zpavx.projekt_vl_xd_id
          AND zpavx.projektartikel_xd_id = zpax.projektartikel_xd_id
          AND zv.vl_id = zpvx.vl_id 
          AND zpvx.projekt_xd_id=zpax.projekt_xd_id
    	  AND least(zpax.gueltig_bis, art.maj_gueltig_bis, art.mam_gueltig_bis, art.max_gueltig_bis) - greatest(zpax.gueltig_ab, art.maj_gueltig_ab,art.mam_gueltig_ab, art.max_gueltig_ab) >= 0
    	  AND zpx.status != ?
    	  AND zv.kz_aktiv = ?
        AND zv.sub_in_hier_lfd is null 
    """
    val singleDateClause = """
          AND (trunc(?) BETWEEN art.maj_gueltig_ab AND art.maj_gueltig_bis)
          AND (trunc(?) BETWEEN art.mam_gueltig_ab AND art.mam_gueltig_bis)
          AND (trunc(?) BETWEEN art.max_gueltig_ab AND art.max_gueltig_bis)
          AND (trunc(?) BETWEEN zpax.gueltig_ab AND zpax.gueltig_bis)
    	  AND (trunc(?) BETWEEN zpavx.gueltig_ab AND zpavx.gueltig_bis)
          AND (trunc(?) BETWEEN zpx.zeitr_von AND zpx.zeitr_bis)    
    """
    val currFutureDateClause = """
          AND (trunc(?) BETWEEN art.maj_gueltig_ab AND art.maj_gueltig_bis or trunc(?) < art.maj_gueltig_ab)
          AND (trunc(?) BETWEEN art.mam_gueltig_ab AND art.mam_gueltig_bis or trunc(?) < art.mam_gueltig_ab)
          AND (trunc(?) BETWEEN art.max_gueltig_ab AND art.max_gueltig_bis or trunc(?) < art.max_gueltig_ab)
          AND (trunc(?) BETWEEN zpax.gueltig_ab AND zpax.gueltig_bis or trunc(?) <  zpax.gueltig_ab)
    	  AND (trunc(?) BETWEEN zpavx.gueltig_ab AND zpavx.gueltig_bis or trunc(?) <  zpavx.gueltig_ab)
          AND (trunc(?) BETWEEN zpx.zeitr_von AND zpx.zeitr_bis or trunc(?) < zpx.zeitr_von)    
    """
//    val dateRangeClause = """
//          AND (trunc(?, ?) OVERLAPS (art.maj_gueltig_ab,art.maj_gueltig_bis)
//          AND trunc(?, ?) OVERLAPS (art.mam_gueltig_ab, art.mam_gueltig_bis)
//          AND trunc(?, ?) OVERLAPS (art.max_gueltig_ab,art.max_gueltig_bis)
//          AND trunc(?, ?) OVERLAPS (zpax.gueltig_ab, zpax.gueltig_bis)
//    	  AND trunc(?, ?) OVERLAPS (zpavx.gueltig_ab, zpavx.gueltig_bis)
//          AND trunc(?, ?) OVERLAPS (zpx.zeitr_von,zpx.zeitr_bis))    
//    """    

  var appendArticleClause = """
    AND art.art_nr = ? 
    AND art.var = ?
    AND art.gebi_nr = ?
  """

  var refreshQuery = """
    select distinct art_nr, var, gebi_nr from (
      -- changed e.g. Article Description
      select a.art_nr, b.var, b.gebi_nr
        from ma_ww_dat_jn a
           , zb_projektartikel_xd b
           , zb_projekte_xd c
        where 1 = 1
          and a.art_nr = b.art_nr
          and jn_datetime between (sysdate - (? / 86400)) and sysdate 
          and (trunc(sysdate) between b.gueltig_ab and b.gueltig_bis or trunc(sysdate) < b.gueltig_bis)
          and c.projekt_xd_id = b.projekt_xd_id
          and (trunc(sysdate) between zeitr_von and zeitr_bis or trunc(sysdate) < zeitr_von) 
          and status != ?
        union all
        -- changed e.g. Variants
        select a.art_nr, a.VAR,  b.gebi_nr
        from ma_var_dat_Jn a
           , zb_projektartikel_xd b
           , zb_projekte_xd c
        where 1 = 1
          and a.art_nr = b.art_nr
          and a.var = b.var 
          and jn_datetime between (sysdate - (? / 86400)) and sysdate 
          and (trunc(sysdate) between b.gueltig_ab and b.gueltig_bis or trunc(sysdate) < b.gueltig_bis)  
          and c.projekt_xd_id = b.projekt_xd_id
          and (trunc(sysdate) between zeitr_von and zeitr_bis or trunc(sysdate) < zeitr_von) 
          and status != ?
        union all
        -- changed e.g. bundles
        select a.art_nr, b.var, a.gebi_nr
         from ma_gebinde_jn a
           , zb_projektartikel_xd b
           , zb_projekte_xd c
        where 1 = 1
          and a.art_nr = b.art_nr
          and a.gebi_nr = b.gebi_nr
          and jn_datetime between (sysdate - (? / 86400)) and sysdate 
          and (trunc(sysdate) between b.gueltig_ab and b.gueltig_bis or trunc(sysdate) < b.gueltig_bis) 
          and c.projekt_xd_id = b.projekt_xd_id
          and (trunc(sysdate) between zeitr_von and zeitr_bis or trunc(sysdate) < zeitr_von) 
          and status != ?
        union all
        -- new added UFM Article 
        select distinct a.art_nr, a.var, a.gebi_nr 
          from zb_projektartikel_xd a
             , zb_projekte_xd b
         where ((a.erst_dat  between (sysdate - (? / 86400)) and sysdate) or (a.letz_aend_dat  between (sysdate - (? / 86400)) and sysdate))
           AND (trunc(a.erst_dat) = TRUNC(sysdate) OR trunc(a.letz_aend_dat)=TRUNC(sysdate))
           and a.projekt_xd_id = b.projekt_xd_id
           and b.status != ?
           and (trunc(sysdate) between b.zeitr_von and b.zeitr_bis or trunc(sysdate) < b.zeitr_von)
  )
"""

  //  def load(artNr: ArtVarGeb) = RootApp.glue.articleInfo.get(artNr)
  def load(id: Int) = _load("", List(id)).head
  def loadAll() = _load("", Nil)

  def save() = {}
  def save(entitiy: ArticleInfoEntity) = {}
  def update(entity: ArticleInfoEntity) = {}

  private val localCacheFileName = scala.util.Properties.envOrElse("OS_DEFAULT", "V:" )+File.separator+ RootApp.dbName + "_Art_Info.ser"
  
  //This variable holds the data for current and future valid article as List[ArticleInfoEntity]
  private var artInfoCurrentAndFuture:List[ArticleInfoEntity] = List() 
  doReload()
  //The below are used for refresh of data
  private var temp = List[ArticleInfoEntity]()
  private var artList: List[ArtVarGeb] = null
  private var singleArtList = List[ArticleInfoEntity]()

/*
 * Public method for getting article information. This is used to give the article information 
 * for the given date, if no date is passed then the current date is considered. The ArtVarGeb 
 * parameter if passed returns the data for that article term.
 * If the data passed is < current date then the data is fetched from data base.
 */
  def getArticleInfoMap(validityDate: Date = new Date(), artVG: ArtVarGeb = null, con: Connection = null,  isRefreshReq: Boolean = true) = {
    //The refresh is called first in order to get latest information even though
    //the in-memory will be refreshed for every 10 min because any change in 
    //project article should be available immediately 
    /* Article master  data Refresh check  is introduced after De performance issue in STAS*/
    if(isRefreshReq) doRefresh(false)
    val currentFutureInfo = if(artVG!=null) artInfoCurrentAndFuture.filter(a=>ArtVarGeb(a.artno, a.varno,a.gbno)==artVG) else artInfoCurrentAndFuture
    var hmArtInfo = if(DateUtil.isCurrDateMinus30(validityDate)) filterListAsMapForDate(loadArticleInfoSync(validityDate, avg=artVG, qTyp=2,con=con), validityDate, artVG) 
    				else  filterListAsMapForDate(currentFutureInfo, validityDate, artVG)
    hmArtInfo
  }

  /*
 * Public method for getting article information list. An article may contain with multiple validity periods. 
 * This method is used to return HashMap[ArtVarGeb, List[ArticleInfoEntity]] between the given from and to date.
 * While a date range is used it is difficult to determine the data from memory because either one of the 
 * date can be in past, so we check the valid from date and if it is in past then the data is loaded from database   
 */
  def getArticleInfoListMap(validFrom: Date, validTo: Date, artVG: ArtVarGeb = null) = {
    val artList = if (DateUtil.isCurrDateMinus30(validFrom)) loadArticleInfoSync(validFrom, validTo, artVG, qTyp = 3)
    else {
      doRefresh(false)
      artInfoCurrentAndFuture
    }
    filterListAsMapForValidity(artList, validFrom, validTo, artVG)
  }
  
    
  /*
   *This method is used to convert the given list based on the validity date passed.
   *It uses filterListAsMapForValidity method to get filtered list as HashMap by passing 
   *the valid from and to date's as same. 
   */
  
  private def filterListAsMapForDate(artList: List[ArticleInfoEntity], validityDate: Date, avg:ArtVarGeb) = {
    var resultMap = new HashMap[ArtVarGeb, ArticleInfoEntity]()
    val hmArtListMap = filterListAsMapForValidity(artList, validityDate, validityDate, avg)
    hmArtListMap.foreach(art => {
      resultMap += art._1 -> art._2.head
    })
    resultMap
  }

  /*
   * This method is used to filter the given list using valid from and valid to dates.
   * A function is used to create the key as ArtVarGeb  
   */
  //Validity check is done on MMS validity for Article Online Description.
  //In case of range of dates no exchange of article information is done just it returns 
  //the records from database matching the range.
  private def filterListAsMapForValidity(artList: List[ArticleInfoEntity], validFromParam: Date, validToParam: Date, avg:ArtVarGeb) = {
    var resultMap = new HashMap[ArtVarGeb, List[ArticleInfoEntity]]
    var filterList = if(avg != null) artList.filter(a=>ArtVarGeb(a.artno, a.varno, a.gbno) == avg) else artList
    /*20130315:BSR:QC18390*/
    val validFrom = DateUtil.getShiftedDay(validFromParam, 0)
    val validTo = DateUtil.getShiftedDay(validToParam, 0)

    val artFilterList = {
      if (validFrom.compareTo(validTo) == 0)
        //Make filter for single data
        filterList.filter(a => validFrom.compareTo(a.additionalArtInfo.validFromMMS) >= 0 && validFrom.compareTo(a.additionalArtInfo.validToMMS) <= 0)
      else 
        //Make filter for given date range
        filterList.filter(a => {
        (validFrom.compareTo(a.additionalArtInfo.validFromMMS) >= 0 && validFrom.compareTo(a.additionalArtInfo.validToMMS) <= 0) || //Start recording matching
          (validFrom.compareTo(a.additionalArtInfo.validFromMMS) < 0 && validTo.compareTo(a.additionalArtInfo.validToMMS) > 0) || //between records matching
          (validTo.compareTo(a.additionalArtInfo.validFromMMS) >= 0 && validTo.compareTo(a.additionalArtInfo.validToMMS) <= 0) //End record matching
      })
    }
    if (artFilterList.size > 0)
      //QC 18909 In-memory data throwing exception when ther is only data for one article
      resultMap ++= artFilterList.groupBy((art: ArticleInfoEntity) => ArtVarGeb(art.artno, art.varno, art.gbno)) //.asInstanceOf[HashMap[ArtVarGeb, List[ArticleInfoEntity]]]
    resultMap
  }
  
  private def loadArticleInfo(validFrom: Date = new Date(), validTo: Date = null, avg: ArtVarGeb = null, qTyp: Int = 1, con: Connection = null ) = future {
	   loadArticleInfoSync(validFrom, validTo, avg, qTyp, con)
  }

  /*
 * This method loads article information from database for the given date and ArtVarGeb object.
 * For local development the data is written when first accessed and will be accessed from the 
 * file itself if accessed further. The qTyp is used to determine the kind of validation clause
 * should be used, if 1 then it considers current and future if 2 then it is for a single date
 * clause and if 3 then it is also single date clause but from refresh method.
 */
  private def loadArticleInfoSync(validFrom: Date = new Date(), validTo: Date = null, avg: ArtVarGeb = null, qTyp: Int = 1, con: Connection = null ) = {
    // default for qrtTyp=1 current and future will be loaded
    var dateClause = currFutureDateClause
    val refDate = if (DateUtil.isCurrDateMinus30(validFrom)) validFrom else DateUtil.getShiftedDay(validFrom,-30)
    var paramList: List[Any] = List(validFrom,validFrom) ++ List(RootAppConstants.STATUS_CLO, RootAppConstants.KZ_AKTIV) ++ List.fill(12)(refDate)
    if(qTyp==2) {
        dateClause = singleDateClause
        paramList = List(validFrom,validFrom) ++ List(RootAppConstants.STATUS_CLO, RootAppConstants.KZ_AKTIV) ++ List.fill(6)(refDate)
    }
    var queryToExecute = articleInfoWithValidityQry + dateClause
    var lstArtInfo = List[ArticleInfoEntity]()
    //    paramList = List(validFrom) ++ List(RootAppConstants.STATUS_CLO, RootAppConstants.KZ_AKTIV) ++ paramList 
    if (avg != null) {
      paramList = paramList ++ List(avg.artNo, avg.varNo, avg.gebNo)
      queryToExecute = queryToExecute + " " + appendArticleClause
    }

    /**
     * Read Article info from local file system first if available
     */
    //History data must be loaded from database
    if (RootApp.isLocal && !DateUtil.isCurrDateMinus30(validFrom)) {
      log.debug("@@@@Local server on Windows machine......")
      lstArtInfo = UFMUtils.readArticleInfoFromFile(RootAppConstants.ART_INFO).asInstanceOf[List[ArticleInfoEntity]]
      if (lstArtInfo.size == 0) {
        lstArtInfo = _load(queryToExecute, paramList)
        /*set the SubSysNr for each Article */
        /**
         *  @Todo- Enable the below method call to set the subSysNr.
         *  This will take around 6 minutes to load.
         */
        //       Removed all methods related setting the sub sys number separately included in the query it self        
        //        setSubSysNr(hmArtInfo)
        /**
         * The below method call is to write the Article information
         * into the local file system.
         */
        UFMUtils.wirteAfticleInfoToFile(lstArtInfo)
        log.debug("@@@@Local server on Windows machine Article info done.....")
      }
    } else {
       (con != null) match {
         case true =>  lstArtInfo = _loadAndStayOpen(queryToExecute, paramList,con)
         case _    => lstArtInfo = _load(queryToExecute, paramList)
         
       } 
      log.debug("@@@@In-memory Aricle Master Data loaded")
    }
    if (RootApp.articleOnline.equalsIgnoreCase(RootAppConstants.OPTION_YES)) {
      //In case of history also the article information of given date + 1 should be updated for the given date
      if (qTyp == 2 && DateUtil.isHistoryDate(validFrom)) {
        val tomorrow = DateUtil.getNextDayDate(validFrom)
        dateClause = singleDateClause
        paramList = List(tomorrow,tomorrow) ++ List(RootAppConstants.STATUS_CLO, RootAppConstants.KZ_AKTIV) ++ List.fill(6)(tomorrow)
        queryToExecute = articleInfoWithValidityQry + dateClause
        if (avg != null) {
          paramList = paramList ++ List(avg.artNo, avg.varNo, avg.gebNo)
          queryToExecute = queryToExecute + " " + appendArticleClause
        }
        lstArtInfo = lstArtInfo ++ _load(queryToExecute, paramList)
      }
      //if qTyp is 3 means it is sent from refresh method as we already exchange the article info in
      // refresh method it self no need for additional exchange.
      if(qTyp != 3) lstArtInfo = doMergeArticleOnlineInfo(lstArtInfo, validFrom, validTo)
    }
    lstArtInfo
  } // end of loadArticleInfo

  /*
   * The below Method is used for merge the article information to get online article description.
   * the data for current day is merged with tomorrow valid article information like description, 
   * sort text, size text and so on. The log2db is used to determine whether to log to database or not.
   */

  private def doMergeArticleOnlineInfo(artInfo: List[ArticleInfoEntity], validFrom: Date, validTo: Date, log2db: Boolean = true): List[ArticleInfoEntity] = {
    var resultArtList = artInfo
    var fromDate = DateUtil.getShiftedDay(validFrom, 0)
//    val toDate = if (validTo == null) validFrom else validTo 
    val today = fromDate
    val tomorrow = DateUtil.getShiftedDay(fromDate, 1)
//    if(fromDate.compareTo(toDate) < 0) {
      var artListToday = artInfo.filter(art => (today.compareTo(art.additionalArtInfo.validFromMMS) >= 0 && today.compareTo(art.additionalArtInfo.validToMMS) <= 0))
      val artListTomorrow = artInfo.filter(art => (tomorrow.compareTo(art.additionalArtInfo.validFromMMS) >= 0 && tomorrow.compareTo(art.additionalArtInfo.validToMMS) <= 0))
      val modList = artListToday diff (artListToday intersect artListTomorrow)
      modList.foreach(art => {
        val newArtFilter = artListTomorrow.filter(a => ArtVarGeb(a.artno, a.varno, a.gbno) == ArtVarGeb(art.artno, art.varno, art.gbno))
        if (newArtFilter.size > 0) {
          artListToday = artListToday.filterNot(a => ArtVarGeb(a.artno, a.varno, a.gbno) == ArtVarGeb(art.artno, art.varno, art.gbno)) :+ (doMergeArticleOnlineInfo(art, newArtFilter.head, today, log2db))
        }
      })
      resultArtList = resultArtList.filterNot(art => (today.compareTo(art.additionalArtInfo.validFromMMS) >= 0 && today.compareTo(art.additionalArtInfo.validToMMS) <= 0)) ++ artListToday
//      fromDate = DateUtil.getShiftedDay(fromDate, 1)
//      resultArtList = doMergeArticleOnlineInfo(resultArtList, fromDate, toDate)
//    }
    resultArtList
  }
  
  /*
   * The below method is used to merge two article entities entities
   * The log2db is used to determine whether to log to database or not.
   */
   private def doMergeArticleOnlineInfo(currentInfo: ArticleInfoEntity, futureInfo: ArticleInfoEntity, validityDate:Date, log2db: Boolean) = {
    val artInfo = new StringBuffer("Date : "+RootApp.dateFormat.format(validityDate)+" AVG: " + ArtVarGeb(currentInfo.artno, currentInfo.varno, currentInfo.gbno))
    artInfo.append(" Description: "+currentInfo.articleDescription+"=>"+futureInfo.articleDescription)
    artInfo.append(" Var Description: "+currentInfo.varDescription+"=>"+futureInfo.varDescription)
    artInfo.append(" Sort Text: "+currentInfo.sortText+"=>"+futureInfo.varDescription)
    artInfo.append(" Size Text: "+currentInfo.sizeText+"=>"+futureInfo.varDescription)
    artInfo.append(" Web Info: "+currentInfo.webinfo+"=>"+futureInfo.webinfo)
    artInfo.append(" Info: "+currentInfo.info+"=>"+futureInfo.info)
    if(log2db) {
    	if(RootApp.isLocal) log.info(artInfo.toString()) else UFMUtils.log2db(RootAppConstants.ARTICLE_ONLINE, artInfo.toString(), RootAppConstants.DB_LEVEL_INF, null)
    }
    currentInfo.copy(
        articleDescription = futureInfo.articleDescription,
        varDescription = futureInfo.varDescription,
        cntBundle = futureInfo.cntBundle,
        sortText = futureInfo.sortText,
        sizeText = futureInfo.sizeText,
        webinfo = futureInfo.webinfo,
        info = futureInfo.info,
        kgpiece = futureInfo.kgpiece,
        merchandiseGroup = futureInfo.merchandiseGroup
    )
  }  
  
  /* Writing the serializable objects to file system */
 /* def wirteAfticleInfoToFile(artList: List[ArticleInfoEntity]): Unit = {
    try {
      val file: OutputStream = new FileOutputStream(localCacheFileName)
      val buffer: OutputStream = new BufferedOutputStream(file)
      val output: ObjectOutput = new ObjectOutputStream(buffer)
      try {
        output.writeObject(artList)
      } finally {
        output.close()
      }
    } catch {
      case io: IOException => log.error("Cannot perform wirte operation." , io)
      case _:Throwable => log.debug("Cannot perform wirte operation.")
    }

  }*/ //end of wirteAfticleInfoToFile
 //read the serialized objects from file
 /* def readArticleInfoFromFile(): List[ArticleInfoEntity] = {
    var artList = List[ArticleInfoEntity]()
     Deserialize the C:\\INIT\\ArticleInfo.ser file 
    try {
      val file: InputStream = new FileInputStream(localCacheFileName)
      val buffer: InputStream = new BufferedInputStream(file)
      val input: ObjectInput = new ObjectInputStream(buffer)
      log.debug("Reading Article info from local file: " + localCacheFileName)
      try {
        //Deserialize the hashmap
        artList = input.readObject().asInstanceOf[List[ArticleInfoEntity]]

      } finally {
        input.close()
      }
    } catch {
      case ex: ClassNotFoundException => log.error("Cannot perform file reading. Class not found." , ex)
      case fn: FileNotFoundException => log.error("File not exists ..... ")
      case io: IOException => log.error("Cannot perform file reading." , io)
      case e: Exception => log.error("Cannot perform file reading." ,e)
      case _:Throwable => log.debug("Cannot perform input.")
    }
    artList
  } *///end of readArticleInfoFromFile

  /*
   * This method will run the refresh query to get the changed article list
   */
  def getUpdatedArticles() = {
    var resultList = new ListBuffer[ArtVarGeb]()
    val con = RootApp.datasource.getConnection()
    val delay = ProxyMD.IMDRefreshIntervalOverlap * 60
    try {
      val pstmt = con.prepareStatement(refreshQuery)
      pstmt.setInt(1, delay)
      pstmt.setString(2, RootAppConstants.STATUS_CLO)
      pstmt.setInt(3, delay)
      pstmt.setString(4, RootAppConstants.STATUS_CLO)
      pstmt.setInt(5, delay)
      pstmt.setString(6, RootAppConstants.STATUS_CLO)
      pstmt.setInt(7, delay)
      pstmt.setInt(8, delay)
      pstmt.setString(9, RootAppConstants.STATUS_CLO)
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
        log.error("Database error, Unable refresh the data" , sqlE)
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

  /*
   * This method is used to refresh the in memory data. The refresh is also called when ever in-memory 
   * is accessed so the exchange is done as many times we call and the info is logged, so this is controlled
   *  with log2db flag so the logging will happen only the normal refresh cycle.
   */
  def doRefresh(log2db: Boolean = true) {
    artList = getUpdatedArticles()
    //refresh only if changes are available
    if (artList.size > 0) {
      temp = artInfoCurrentAndFuture
      artList.foreach(art => {
	  val today = DateUtil.getShiftedDay(new Date(), 0)
        singleArtList = loadArticleInfoSync(today, avg=art, qTyp=3)
        
        //Merge the article information for Article online description
        if(RootApp.articleOnline.equalsIgnoreCase(RootAppConstants.OPTION_YES)) {
          singleArtList = doMergeArticleOnlineInfo(singleArtList, today, null, log2db)
        }
        //add or update the refreshed article
        temp = temp.filterNot(a => ArtVarGeb(a.artno, a.varno, a.gbno) == ArtVarGeb(art.artNo, art.varNo, art.gebNo)) ++ singleArtList
      })
      artInfoCurrentAndFuture = temp
    }
    log.debug("@@@@In-memory Aricle data refreshed")
  }
  
  

  /*
   * This method is used to reload the in memory data
   */
  def doReload() {
    loadArticleInfo().onComplete {
      case Success(temp) =>{ artInfoCurrentAndFuture = temp; log.debug("@@@@In-memory Aricle Data reloaded")}
      case Failure(list) =>
    }
  }

} //end of class

@serializable
case class AdditionalArtInfoEntity(
  var validFromMMS: Date,
  var validToMMS: Date,
  var projektArtVLId: Int,
  var projektVLId: Int,
  var exportKz: Int,
  var isSplitAllowed:Boolean,
  var assortType: Int,
  var status:String,
  var vkGebiNr:Int
  ) extends Persistable[ArticleInfoEntity] {
  val tablename = "zb_artikel_view"

}//end of AdditionalArtInfoEntity

@serializable
case class ArticleInfoEntity(
  var sgNr: Int,
  var artno: Int,
  var varno: Int,
  var gbno: Int,
  var articleDescription: String,
  var varDescription: String,
  var cntBundle: Int,
  var sortText: String,
  var sizeText: String,
  var eksg: Int,
  var projId: Long,
  var webinfo: String,
  var info: String,
  var fromDate: Date,
  var toDate: Date,
  var kgpiece: Int,
  var projektartikelId: Int,
  var vlHierLfd: Int,
  var subSysNr: Int,
  var merchandiseGroup: String,
  var cfaNumber: Int ,
  var additionalArtInfo: AdditionalArtInfoEntity 
  ) extends Persistable[ArticleInfoEntity] {
  val tablename = "zb_artikel_view"

 def avg = ArtVarGeb(artno, varno, gbno)
 
}//end of ArticleInfoEntity
 
