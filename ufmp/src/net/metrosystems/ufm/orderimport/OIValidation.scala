package net.metrosystems.ufm.orderimport

import scala.annotation.serializable
import net.metrosystems.base.web.session.RootSession
import net.metrosystems.ufm.common.user.UserRole
import scala.collection.mutable.ListBuffer
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.RootAppConstants._
import net.metrosystems.ufm.common.masterdata.AssortmentEntity
import net.metrosystems.ufm.orderimport.entity.OIFilterEntity
import net.metrosystems.ufm.orderimport.entity.OIEntity
import net.metrosystems.ufm.common.masterdata.ArticleInfoEntity
import net.metrosystems.base.web.RootApp
import scala.collection.immutable.HashMap
import net.metrosystems.ufm.common.calc.ArtVarGeb
import java.util.Date
import net.metrosystems.ufm.common.masterdata.ArtDCStoreTreeEntity
import net.metrosystems.base.web.RootApp
import net.metrosystems.base.web.RootAppConstants
import net.metrosystems.ufm.common.util.UFMUtils
import net.metrosystems.ufm.orderimport.entity.ExportedProjEntity
import java.text.SimpleDateFormat
import net.metrosystems.ufm.suppliercommunication.entity.common.SCCommonUtil
import net.metrosystems.base.util.DateUtil
import scala.collection.mutable.ArrayBuffer
import net.metrosystems.base.util.DateUtil


/**
 * A util class which holds all the validations related to Order Maintenance.
 */
@serializable
class OIValidation(ms: OIScreen) {

  lazy val actualParamConfig = SCCommonUtil.getSteeringAndOrdRptsParams()
  val realholidays = RootApp.holidayList
  var filterEntityOpt: Option[OIFilterEntity] = None
  def setFilterEntity(param: Option[OIFilterEntity]) = {
    this.filterEntityOpt_=(param)
  }
  
  var dcSatSunHoliMap = new scala.collection.mutable.HashMap[Int,(Int, Int, Int)] 
  val dcDBList = new ListBuffer[String]
  val dcMD = RootApp.proxyMD.getDCInfoMap()
  
  dcMD.foreach(eleDC => {
    dcDBList.append(eleDC._2.dcNr.toString())
  })
  
  if(!dcDBList.isEmpty){
  dcSatSunHoliMap =RootApp.dcHolidayFlagMap(dcDBList.mkString(",")) 
  }

  /**
   * To check whether the given PUAR is valid or not
   */
  def isValidPuarCriteria(filterEnty: OIFilterEntity): StringBuffer = {
    var sb: StringBuffer = null
    if ((filterEnty.puar == 0 || filterEnty.puar.toString().trim().equals(""))) {
      sb = new StringBuffer(ms.getKeyVal("puarMustSel"))
    } else sb = null
    sb
  } //end of isValidPuarCriteria

  /**
   * To check whether the given additional filter criteria is valid or not
   * for
   */
  def isEmptyOrdDelDay(): StringBuffer = {
    val filterEnty = filterEntityOpt.get
    var sb = new StringBuffer()
    if (filterEnty.loadedDate == null) {
      sb.append(ms.getKeyVal("omOrdDelMSg"))
    }
    sb
  } //end of isValidAdlFilterCriteria  

  /**
   * to check correctness of given supplier criteria
   */
  def isValidFilterCriteria(): StringBuffer = {
    var sb: StringBuffer = new StringBuffer()
    /* Check valid filter criteria */
    sb
  } //end of isValidSupCriteria

  /**
   * To know whether the logged in user capable of read and write operations or only read or no access
   * In no access case we should not give the menu item itself.
   */
  def getOMUserRole(ms: OIScreen): Int = {
    var lbUsrRoles: ListBuffer[Int] = new ListBuffer()
    var usrRole = UserRole.READ
    try {
      val optUsrEnty = ms.getSession().asInstanceOf[RootSession].userRoles
      optUsrEnty.foreach(ue => lbUsrRoles.append(ue.funcID))
      if (lbUsrRoles.contains(UserRole.ADMIN) || lbUsrRoles.contains(UserRole.SC) || lbUsrRoles.contains(UserRole.CM)) {
        usrRole = UserRole.FULLACCESS
      } else if (lbUsrRoles.contains(UserRole.READ)) {
        usrRole = UserRole.READ
      } else if (lbUsrRoles.contains(UserRole.STORE) || lbUsrRoles.contains(UserRole.STORE2)) {
        usrRole = UserRole.NOACCESS
      }
    } catch {
      case e: Throwable => log.error("getStkOrdUserRole operation is failed:", e)
    } finally { log.info("getStkOrdUserRole status:" + usrRole) }

    usrRole
  } //end of getStkOrdUserRole

  def userId = ms.getLoggedInUserID

  /**
   * Get the selected article list from art search dialog
   */
  def isReadOnlyMode(): Boolean = {
    var result = false

    /* Do history data check here */

    result
  } // isReadOnlyMode

  /**
   * check user role is full access or read access, and is it history.
   */
  def isFullAccess: Boolean = {
    var result = if (ms.oiUserRole == UserRole.FULLACCESS) true else false
    log.debug(" USER access rights result:" + result)
    //    val filterEnty = ms.getFilterEntity
    //    if(result && filterEnty != None) { result = !filterEnty.get.isHistoryDate; log.debug(" IsHistoryDate result:" + result) }
    //    if(result) { result = !isReadOnlyMode }

    log.debug(" IsReadOnlyMode result:" + result)
    result
  }

  /**
   * Check the user whether he is having full access permission or not..
   */
  def isValidUser: Boolean = (ms.oiUserRole == UserRole.FULLACCESS)

  def getPuarAssortment(puar: Int, assrtdbList: List[AssortmentEntity], sessionAssort: String = ""): String = {
    var result = ""
    val assortList = assrtdbList.filter(elePuar => elePuar.puar == puar).map(_.assrtName)
    assortList.nonEmpty match {
      case true => {
        if (sessionAssort.nonEmpty && assortList.contains(sessionAssort)) result = sessionAssort
        else result = assortList.head
      }
      case false => /* Do nothing */
    }
    result
  }
  
  /**
   * To check whether the given filter criteria is valid or not
   */
  def doValidation(lstEnty: ListBuffer[OIEntity]): ListBuffer[OIEntity] = {
    val filterEnty = filterEntityOpt.get
    var mdResultMap = scala.collection.mutable.HashMap[Date, List[ArtDCStoreTreeEntity]]()
    try {
      //Article info map to fetch valid articles for the current day to process the distributions
      val artInfoMap4CurrDay = RootApp.proxyMD.getArticleInfoMap().filter(ele => (filterEnty.loadedDate.compareTo(ele._2.fromDate) >= 0 && filterEnty.loadedDate.compareTo(ele._2.toDate) <= 0))
      //if (artInfoMap4CurrDay.size > 0) mdResult = buildArtDcStRelation(filterEnty)
      val exportedProjInfo = ms.getOIReadGlue.getAllExportedProjInfo
      val dcDBList = RootApp.proxyMD.getDCInfoMap().keys.toList.map(s => s.toString())
      lstEnty.foreach(enty => {
        var artInfoMap = HashMap[ArtVarGeb, ArticleInfoEntity]()
        enty.processType match {
          //here we are not allowing process type=2.In case if we want to add than add 2 in case.
          case 0 | 3 | 5 | 6 | 2 | 90 | 70  =>
            enty.isStockType = false; artInfoMap = artInfoMap4CurrDay
          case 4 =>
            enty.isStockType = false; artInfoMap = RootApp.proxyMD.getArticleInfoMap(enty.delDay, enty.avg)
          case 1 => {
            enty.isStockType = true
            artInfoMap = RootApp.proxyMD.getArticleInfoMap(enty.delDay, enty.avg)
          }
          case 71 | 77 => {
            artInfoMap = RootApp.proxyMD.getArticleInfoMap(DateUtil.today, enty.avg)
          }
          case 81 => {
            enty.isStockTypewithRemarks = true
            artInfoMap = RootApp.proxyMD.getArticleInfoMap(enty.delDay, enty.avg)
          }
          case _ => enty.liErrorCode.append(OIErrors.INV_PROCESS_TYPE_014); artInfoMap = artInfoMap4CurrDay
        }
        /**To check the given delivery date is in the past or not*/
        if ((enty.isStockType) || (enty.isStockTypewithRemarks) || (enty.isOMStockDist) || (enty.isOMBBXDRushDist) || (enty.isDsd)) isDelDateInPast(enty)

        /*set the additional  article information */
        if (artInfoMap.get(enty.avg) != None) setArticleInfo(artInfoMap, enty)

        isArtBelongsToSelPuar(enty, filterEnty, artInfoMap)
        
        if(!enty.isPriceUpload){
        isVaildAssrtStatus(enty, filterEnty, artInfoMap)}
         
        if(!enty.isPriceUpload && (!enty.isStockOrderCorr && enty.liErrorCode.isEmpty) && !enty.isSupplierMoq && !enty.isFamilyUpload){
        isValidArtOrderDate(enty, filterEnty, artInfoMap)}
        
        if(!enty.isPriceUpload  && (!enty.isStockOrderCorr && enty.liErrorCode.isEmpty) && !enty.isSupplierMoq && !enty.isFamilyUpload){
          isValidArtDelDate(enty, filterEnty, artInfoMap)}
        
        if ((enty.isDistType) || (enty.isOMStockDist) || (enty.isOMBBXDRushDist) || (enty.isDsd)) isValidSID(enty, artInfoMap, mdResult = buildArtDcStRelation(enty.delDay))
        
        enty.processType match {
          case 1 | 81 => {
            enty.ProposedDate = null
            enty.osCalDate = null
            isDcDeliveryDate(enty, filterEnty)
          }
          case 2 | 3 => {
            isHolidayDeliveryDate(enty, filterEnty)
            enty.osCalDate = null
            enty.dcCalDate = null
//            isDcDeliveryDate(enty, filterEnty)
          }
          case 4 => {
            isHolidayDeliveryDate(enty, filterEnty)
            osDelday(enty, filterEnty)
            dcCalDelday(enty, filterEnty)
          }
          case 5 => {
            isHolidayDeliveryDate(enty, filterEnty)
            
            val dsdExistingArtList = ms.getOIReadGlue.getExistingSmplDSDOrdInfo(enty.puar, enty.hier_lfd, enty.suppNo, enty.delDay)
            
            if(dsdExistingArtList != null && !dsdExistingArtList.isEmpty){
              osDelday(enty, filterEnty)
            } else enty.osCalDate = null 
            
            enty.dcCalDate = null
          }
          case _ =>
        }

        if (enty.isStockType || enty.isStockTypewithRemarks) isValidDC4Stock(enty, dcDBList)
        (enty.isDistType && enty.suppNo != None) match {
          case true  => isValidSuplr(enty, filterEnty, artInfoMap)
          case false => {}
        }
        
        if(enty.isStockOrderCorr) isValidDC4Stock(enty, dcDBList)
        
        (enty.isSupplierMoq && enty.suppNo != None) match {
          case true  => isValidSuplr(enty, filterEnty, artInfoMap)
          case false => {}
        }
        
        isValidArt(enty, artInfoMap)
        ((enty.isSTAS || enty.isOMStockDist) && enty.suppNo.isDefined && !enty.isOMBBXDRushDist) match {
          case true  => isSuplrExistForSTAS(enty, filterEnty, artInfoMap)
          case false => /* do Nothing */
        }
      })

      /**Check Article var gebi  Supplier relation is valid or not for this given rush orders*/
      lstEnty.filter(_.isOMBBXDRushDist).groupBy { ele => (ele.avg, ele.suppNo, ele.delDay) }.foreach(liEle => {
        liEle._1._2 match {
          case Some(x) => {
            ms.getOIReadGlue.checkArtSuppRelation4OMXD(liEle._2.head) match {
              case false => { liEle._2 map (_.liErrorCode.append(OIErrors.SUPP_NOT_EXIST_FOR_OM_BBXD_RUSH_DEFAULT_015)) }
              case true  => // do nothing
            }
          }
          case None => liEle._2 map (_.liErrorCode.append(OIErrors.SUPP_NOT_EXIST_FOR_OM_BBXD_RUSH_DEFAULT_015))
        }

      })
      
      lstEnty.filter(_.isPriceUpload).groupBy { ele => (ele.avg, ele.suppNo) }.foreach(liEle => {
        liEle._1._2 match {
          case Some(x) => {
            ms.getOIReadGlue.checkArtSuppRelation4OMXD(liEle._2.head) match {
              case false => { liEle._2 map (_.liErrorCode.append(OIErrors.INV_SUPP_005)) }
              case true  => // do nothing
            }
          }
          case None => liEle._2 map (_.liErrorCode.append(OIErrors.INV_SUPP_005))
        }

      })
      
       lstEnty.filter(_.isPriceUpload).groupBy { ele => (ele.avg, ele.suppNo) }.foreach(liEle => {       
              if(liEle._2.head.ordPrice <= 0f) {
               (liEle._2.head.liErrorCode.append(OIErrors.PRICE_MAINTAINED_INCONSISTENTLY_016)) }            
      })

      lstEnty.filter(_.processType == 5).groupBy { ele => (ele.avg, ele.suppNo) }.foreach(liEle => {
        liEle._1._2 match {
          case Some(x) => {
            ms.getOIReadGlue.getSupplierListforDsd(liEle._2.head) match {
              case false => { liEle._2 map (_.liErrorCode.append(OIErrors.INV_SUPP_005)) }
              case true  => // do nothing
            }
          }
          case None => liEle._2 map (_.liErrorCode.append(OIErrors.INV_SUPP_005))
        }

      })

      /**Check Article DC Supplier relation is valid or not for this given stock records*/
      ms.getOIReadGlue.checkArtDCSuppRelation4Stock(lstEnty.filter(_.liErrorCode.isEmpty).filter(_.isStockType))
      ms.getOIReadGlue.checkArtDCSuppRelation4Stock(lstEnty.filter(_.liErrorCode.isEmpty).filter(_.isStockTypewithRemarks))

      /* Get the distribution tid for the given store which is already prepared by "NIGHT RUN"  */
      isDistExists(lstEnty.filter(ele => (ele.isDistType)))

      /*Check the project is already exported or not, to avoid processing of file upload for exported projects */
      isExpProject(lstEnty.filter(_.isDistType), exportedProjInfo)
      setMOQandFactor(lstEnty.filter(_.liErrorCode.isEmpty).filter(ele => (ele.isStockType || ele.isDsd || ele.isStockTypewithRemarks)))

      /*  preparing the store list from article ,DC and store relation and assigning to article*/
      def buildArtDcStRelation(maxDelday: Date): List[ArtDCStoreTreeEntity] = {
        /* Get the art, dc, st info from in memory data */
        mdResultMap.get(maxDelday) match {
          case Some(artDcStLst) => artDcStLst
          case None => {
            val mdResult = RootApp.proxyMD.getArtDCStoreInfoMap(maxDelday).filter(ele => (ele.projStatus.equalsIgnoreCase("IWO") && ele.bkCode <= 2 &&
              (maxDelday.compareTo(ele.fromDt) >= 0 && maxDelday.compareTo(ele.toDt) <= 0))); mdResultMap.+=(maxDelday -> mdResult); mdResult
          }
        }
      }

    } catch {
      case e: Exception => {
        log.error("doValidation of OI process is failed:", e)
      }
    } finally {
    } //end of try

    lstEnty
  } //end of isValidFilterCriteria

  def isDistExists(lbIOEnty: ListBuffer[OIEntity]) = {
    try {
      ms.getOIReadGlue.isDistExists(lbIOEnty)
    } catch {
      case e: Exception => {
        log.error("setArticleInfo  failed:", e)
        throw e
      }
    } finally {
    } //end of try
  }

  /**
   * set the article information like article projID_ , projektartikelId_, subSysNr etc..from "In Memory Data"
   */
  def setArticleInfo(artMD: scala.collection.immutable.HashMap[ArtVarGeb, ArticleInfoEntity], enty: OIEntity): Unit = {
    try {
      enty.projID_=((artMD.get(enty.avg).get.projId))
      enty.projektartikelId_=((artMD.get(enty.avg).get.projektartikelId))
      enty.subSysNr_=((artMD.get(enty.avg).get.subSysNr))
      enty.assortType_=((artMD.get(enty.avg).get.additionalArtInfo.assortType))
      enty.isSplitAllowed_=((artMD.get(enty.avg).get.additionalArtInfo.isSplitAllowed))
    } catch {
      case e: Throwable => {
        log.error("setArticleInfo  failed:", e)
        throw e
      }
    } finally {
    } //end of try
  } // end  setArticleInfo

  /*
   * to check correctness of given Article
   *
   */
  def isValidArt(oiEnty: OIEntity, artInfoMap: HashMap[ArtVarGeb, ArticleInfoEntity]): OIEntity = {
    (artInfoMap.get(oiEnty.avg) != None) match {
      case true  => { if (artInfoMap.get(oiEnty.avg).get.artno == 0) oiEnty.liErrorCode.append(OIErrors.INV_ART_007) } // TODO give message into feedback panel as selected article was not found in In memory!!
      case false => oiEnty.liErrorCode.append(OIErrors.INV_ART_007) // TODO give message into feedback panel as selected article was not found in In memory!!
    }
    oiEnty
  } //end of isValidArt

  /**
   * to check correctness of given Article
   *
   */
  def isValidSID(oiEnty: OIEntity, artInfoMap: HashMap[ArtVarGeb, ArticleInfoEntity], mdResult: List[ArtDCStoreTreeEntity]): OIEntity = {
    /*  get store info  */
    val storeMD = RootApp.proxyMD.getStoreInfoMap()
    var sid = 0
    var dcNr = 0
    if (oiEnty.processType == 5) {
      oiEnty.hier_lfd_=(ms.oiREADGlue.CheckSidforDsd(oiEnty.sid, oiEnty.delDay))
      if (oiEnty.hier_lfd == 0) {
        sid = 0
      } else {
        sid = storeMD.get(oiEnty.hier_lfd).get.stNr
      }
    } else {
      /*get the list of article/dc/store relation for the each matching distributed article */
      val liSt4ArtDc = mdResult.filter(ele => ele.avg == oiEnty.avg && (artInfoMap.get(oiEnty.avg)) != None) // && ele.projId == artInfoMap.get(oiEnty.avg).get.projId)
      liSt4ArtDc.foreach(mdStEle => {
        if (storeMD.get(mdStEle.hierLfd).isDefined)
          if (oiEnty.processType == 4||oiEnty.processType == 2||oiEnty.processType == 3){
            (storeMD.get(mdStEle.hierLfd).get.stNr == oiEnty.sid &&(if((oiEnty.dcNr== (-1)) && (oiEnty.processType == 4||oiEnty.processType == 2||oiEnty.processType == 3))true else mdStEle.dcId == oiEnty.dcNr)) match {   
                case true => {
                  oiEnty.hier_lfd_=(mdStEle.hierLfd)
                  oiEnty.dcNr_=(mdStEle.dcId)
                  sid = storeMD.get(mdStEle.hierLfd).get.stNr
                  dcNr = mdStEle.dcId
                }
                case false => /* do Nothing */
              }
          }
          else{ (storeMD.get(mdStEle.hierLfd).get.stNr == oiEnty.sid) match {
              case true => {
                oiEnty.hier_lfd_=(mdStEle.hierLfd)
                oiEnty.dcNr_=(mdStEle.dcId)
                sid = storeMD.get(mdStEle.hierLfd).get.stNr
              }
              case false => /* do Nothing */
            }}  
      }) // end of liSt4ArtDc.foreach
    }
    if (sid == 0 && oiEnty.processType == 5) oiEnty.liErrorCode.append(OIErrors.INV_SID_018)
    else if (sid == 0 && oiEnty.processType == 4) oiEnty.liErrorCode.append(OIErrors.INV_ART_DEL_DATE_004)
    else if (sid == 0 && oiEnty.processType != 5) oiEnty.liErrorCode.append(OIErrors.INV_SID_006)

    if (dcNr == 0 && oiEnty.processType == 4) oiEnty.liErrorCode.append(OIErrors.INV_DC_012)
    oiEnty
  } //end of isValidSID

  /*Check the project is already exported or not, to avoid processing of file upload for exported projects */
  def isExpProject(oiEntyList: ListBuffer[OIEntity], expProjList: ListBuffer[ExportedProjEntity]) {
    oiEntyList.filter(_.liErrorCode.isEmpty).foreach(oiEnty => {
      oiEnty.isSTAS match {
        case true => {
          if (!expProjList.filter(ele => ele.projID == oiEnty.projID && ele.deliveryDay == oiEnty.delDay && ele.dcNr == oiEnty.dcNr && ele.cutOfftime == oiEnty.cutOffTime).isEmpty) oiEnty.liErrorCode.append(OIErrors.PROJECT_ALREADY_EXPORTED_011)
        }
        case false => {
          if (!expProjList.filter(ele => ele.projID == oiEnty.projID && ele.deliveryDay == oiEnty.delDay && ele.cutOfftime == oiEnty.cutOffTime).isEmpty) oiEnty.liErrorCode.append(OIErrors.PROJECT_ALREADY_EXPORTED_011)
        }
      }
    })
  } //end of isExpProject

  /**
   * to check correctness of given Article Order Date
   *
   */
  def isValidArtOrderDate(oiEnty: OIEntity, filterEnty: OIFilterEntity, artInfoMap: HashMap[ArtVarGeb, ArticleInfoEntity]): OIEntity = {
    (artInfoMap.get(oiEnty.avg) != None) match {
      case true => {
        //order day check is not required for stock order, it is only required for distribution records.
        if (oiEnty.isDistType && artInfoMap.get(oiEnty.avg).get.fromDate.compareTo(filterEnty.loadedDate) >= 0) oiEnty.liErrorCode.append(OIErrors.INV_ART_ORD_DATE_003)
      } // TODO give message into feedback panel as selected Article OrderDate was not found in In memory!!
      case false => oiEnty.liErrorCode.append(OIErrors.INV_ART_ORD_DATE_003) // TODO give message into feedback panel as selected Article OrderDate was not found in In memory!!
    }
    oiEnty
  } //end of isValidArtOrderDate

  def isHolidayDeliveryDate(oiEnty: OIEntity, filterEnty: OIFilterEntity): OIEntity = {
    val deliveryDay = oiEnty.delDay
    var modifiedDate: Date = null
    try {
      var isHoliday: Boolean = saturdayCheck(deliveryDay) || sundayCheck(deliveryDay) || holidayCheck(deliveryDay)
      
      if (isHoliday){modifiedDate = DateUtil.getNextDayDate(deliveryDay)}
        
      if (modifiedDate != null) {
        if (saturdayCheck(modifiedDate))
          modifiedDate = DateUtil.getNextDayDate(modifiedDate)
        if (sundayCheck(modifiedDate))
          modifiedDate = DateUtil.getNextDayDate(modifiedDate)
        if (holidayCheck(modifiedDate))
          modifiedDate = DateUtil.getNextDayDate(modifiedDate)
        oiEnty.ProposedDate = modifiedDate
      } else {
        oiEnty.ProposedDate = null
      }
    } catch {
      case e: Throwable => log.error("isHolidayDeliveryDate failed:", e)
    }
    oiEnty
  }

  def saturdayCheck(date: Date): Boolean = {
    if (DateUtil.isSaturday(date)) {
      !actualParamConfig.satIsDeliveryDay
    } else false
  }

  def sundayCheck(date: Date): Boolean = {
    if (DateUtil.isSunday(date)) {
      !actualParamConfig.sunIsDeliveryDay
    } else false
  }

  def holidayCheck(date: Date): Boolean = {
    if (realholidays.contains(date)) {
      if (actualParamConfig.noDeliveryOnHoliday) true
      else false
    } else false

  }

  def osDelday(oiEnty: OIEntity, filterEnty: OIFilterEntity): OIEntity = {
    try {
      if (filterEnty.osDelDayCheck) {
        if (oiEnty.ProposedDate != null) {
          var IndelDate: Date = oiEnty.ProposedDate 
          oiEnty.osCalDate = ms.getOIReadGlue.getOsDelday(oiEnty)
          if (DateUtil.isSameDay(IndelDate, oiEnty.osCalDate))
            oiEnty.isOSDeldateChange = false
          else
            oiEnty.isOSDeldateChange = true
        } else {
          var IndelDate: Date = oiEnty.delDay
          oiEnty.osCalDate = ms.getOIReadGlue.getOsDelday(oiEnty)
          if (DateUtil.isSameDay(IndelDate, oiEnty.osCalDate))
            oiEnty.isOSDeldateChange = false
          else
            oiEnty.isOSDeldateChange = true
        }

      } else oiEnty.osCalDate = null
    } catch {
      case e: Throwable => log.error("osDelday failed:", e)
    }
    oiEnty
  } //End of osDelday

  def dcCalDelday(oiEnty: OIEntity, filterEnty: OIFilterEntity): OIEntity = {
    try {
      if (filterEnty.osDelDayCheck && oiEnty.osCalDate != null) {
        var delDay = oiEnty.osCalDate
        oiEnty.dcCalDate = ms.getOIReadGlue.calLeadtimeCorrDelDateForDC(delDay, oiEnty.dcNr.toInt)
        oiEnty.isOSDeldateChange = true
      } else if (oiEnty.ProposedDate != null) {
        var delDay = oiEnty.ProposedDate
        oiEnty.dcCalDate = ms.getOIReadGlue.calLeadtimeCorrDelDateForDC(delDay, oiEnty.dcNr.toInt)
      } else {
        var delDay = oiEnty.delDay
        oiEnty.dcCalDate = ms.getOIReadGlue.calLeadtimeCorrDelDateForDC(delDay, oiEnty.dcNr.toInt)
      }
    } catch {
      case e: Throwable => log.error("dcCalDelday failed:", e)
    }
    oiEnty
  } //End of dcCalDelday

  /**
   * To check the valid DC Delivery Dates
   */
  def isDcDeliveryDate(oiEnty: OIEntity, filterEnty: OIFilterEntity): OIEntity = {
    try {
      var delDay = oiEnty.delDay
      var validDCDelday = ms.getOIReadGlue.checkvalidDelDateForDC(oiEnty.dcNr.toInt, DateUtil.getCurrentDate(), delDay)
      if (validDCDelday._1.toBoolean) {
        oiEnty.dcHolidayDate = null
      } else {
        oiEnty.dcHolidayDate = DateUtil.df.parse(validDCDelday._2)
      }
    } catch {
      case e: Throwable => log.error("isDcDeliveryDate failed:", e)
    }
    oiEnty
  } //End of isDcDeliveryDate

  /**
   * to check correctness of given Article Delivery Date
   *
   */
  def isValidArtDelDate(oiEnty: OIEntity, filterEnty: OIFilterEntity, artInfoMap: HashMap[ArtVarGeb, ArticleInfoEntity]): OIEntity = {
    (artInfoMap.get(oiEnty.avg) != None) match {
      case true  => { if (artInfoMap.get(oiEnty.avg).get.toDate.compareTo(oiEnty.delDay) < 0) oiEnty.liErrorCode.append(OIErrors.INV_ART_DEL_DATE_004) } // TODO give message into feedback panel as selected Article DelDate was not found in In memory!!
      case false => oiEnty.liErrorCode.append(OIErrors.INV_ART_DEL_DATE_004) // TODO give message into feedback panel as selected Article DelDate was not found in In memory!!
    }
    oiEnty
  } //end of isValidArtDelDate

  /**
   * to check given Article Delivery Date is in the past.
   *
   */
  def isDelDateInPast(oiEnty: OIEntity): OIEntity = {
    val df = new SimpleDateFormat("dd.MM.yyyy")
    if (oiEnty.delDay == null || oiEnty.delDay.before(df.parse(df.format(new Date())))) oiEnty.liErrorCode.append(OIErrors.INV_ART_DEL_DATE_004)
    oiEnty
  } //end of isValidDelDate

  /**
   * to check correctness of given supplier
   *
   */
  def isValidSuplr(oiEnty: OIEntity, filterEnty: OIFilterEntity, artInfoMap: HashMap[ArtVarGeb, ArticleInfoEntity]): OIEntity = {
    if(oiEnty.isSupplierMoq){
    if (oiEnty.suppNo == None) oiEnty.liErrorCode.append(OIErrors.INV_SUPP_005)
    else if (!ms.getOIReadGlue.getSupplierListForSupplierMOQ(artInfoMap.values.toList, oiEnty.suppNo.get).contains(oiEnty.suppNo.get)) oiEnty.liErrorCode.append(OIErrors.INV_SUPP_005)
    }
    else{
    if (oiEnty.suppNo == None) oiEnty.liErrorCode.append(OIErrors.INV_SUPP_005)
    else if (!ms.getOIReadGlue.getSupplierList(artInfoMap.values.toList, oiEnty.suppNo.get, oiEnty.hier_lfd).contains(oiEnty.suppNo.get)) oiEnty.liErrorCode.append(OIErrors.INV_SUPP_005)
    }
    oiEnty
  } //end of isValidSuplr

  /**
   * to check whether of supplier exist for BBXD Default Assortment
   *
   */
  def suplrNotExistForBBXD(oiEnty: OIEntity, filterEnty: OIFilterEntity, artInfoMap: HashMap[ArtVarGeb, ArticleInfoEntity]): OIEntity = {
    oiEnty.liErrorCode.append(OIErrors.SUPP_NOT_EXIST_FOR_BBXD_DEFAULT_009)
    oiEnty
  } //end of suplrNotExistForBBXD

  /**
   * to check whether of supplier exist for STAS Assortment
   *
   */
  def isSuplrExistForSTAS(oiEnty: OIEntity, filterEnty: OIFilterEntity, artInfoMap: HashMap[ArtVarGeb, ArticleInfoEntity]): OIEntity = {
    oiEnty.liErrorCode.append(OIErrors.SUPP_EXIST_FOR_STAS_010)
    oiEnty
  } //end of isSuplrExistForSTAS
  /**
   * to check correctness of given article belongs to the selected PUAR
   *
   */
  def isArtBelongsToSelPuar(oiEnty: OIEntity, filterEnty: OIFilterEntity, artInfoMap: HashMap[ArtVarGeb, ArticleInfoEntity]): OIEntity = {
    (artInfoMap.get(oiEnty.avg) != None) match {
      case true  => { if (artInfoMap.get(oiEnty.avg).get.eksg != filterEnty.puar) oiEnty.liErrorCode.append(OIErrors.INV_PUAR_001) } // TODO give message into feedback panel as selected PUAR was not found in In memory!!
      case false => oiEnty.liErrorCode.append(OIErrors.INV_PUAR_001) // TODO give message into feedback panel as selected PUAR was not found in In memory!!
    }
    oiEnty
  } //end of isArtBelongsToSelPuar

  /**
   * to check correctness of given Assortment
   *
   */
  def isVaildAssrtStatus(oiEnty: OIEntity, filterEnty: OIFilterEntity, artInfoMap: HashMap[ArtVarGeb, ArticleInfoEntity]): OIEntity = {
    (artInfoMap.get(oiEnty.avg) != None) match {
      case true => {
        //To do the distribution, the assortment status should be 'IWO', but for stock order the assortment status should any except 'CLO'and  in-memory took the only not close assortments so this check is not required for stock order records
        if (oiEnty.isDistType && !artInfoMap.get(oiEnty.avg).get.additionalArtInfo.status.equalsIgnoreCase("IWO")) oiEnty.liErrorCode.append(OIErrors.INV_ASSART_002)
      } // TODO give message into feedback panel as project is not with IWO status was not found in In memory!!
      case false => oiEnty.liErrorCode.append(OIErrors.INV_ASSART_002) // TODO give message into feedback panel as project is not with IWO status selected PUAR was not found in In memory!!
    }
    oiEnty
  } //end of isVaildAssortment

  /**Set Supplier MOQ and Order factor for the Stock type records.*/
  def setMOQandFactor(lbIOEnty: ListBuffer[OIEntity]) = {
    try {
      ms.getOIReadGlue.setMOQandFactor(lbIOEnty)
    } catch {
      case e: Exception => {
        log.error("setMOQandFactor  failed:", e)
      }
    } finally {
    } //end of try
  }

  /**Check Given DC number is valid or not for the given STock type record*/
  def isValidDC4Stock(oiEnty: OIEntity, dcDBList: List[String]) = {
    if (!dcDBList.contains(oiEnty.dcNr.toString())) oiEnty.liErrorCode.append(OIErrors.INV_DC_012)
  }

}//end of OIValidation