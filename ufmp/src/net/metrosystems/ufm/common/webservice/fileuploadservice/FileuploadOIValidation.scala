package net.metrosystems.ufm.common.webservice.fileuploadservice

import scala.annotation.serializable
import net.metrosystems.base.web.session.RootSession
import net.metrosystems.ufm.common.user.UserRole
import scala.collection.mutable.ListBuffer
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.RootAppConstants._
import net.metrosystems.ufm.common.masterdata.AssortmentEntity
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
import net.metrosystems.ufm.orderimport.OIErrors


/**
 * A util class which holds all the validations related to Order Maintenance.
 */
@serializable
class FileuploadOIValidation(selFLEnty:FileuploadOIFilterEntity) {

  lazy val actualParamConfig = SCCommonUtil.getSteeringAndOrdRptsParams()
  val realholidays = RootApp.holidayList
  var filterEntityOpt: Option[FileuploadOIFilterEntity] = None
  def setFilterEntity(param: Option[FileuploadOIFilterEntity]) = {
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
  def isValidPuarCriteria(filterEnty: FileuploadOIFilterEntity): StringBuffer = {
    var sb: StringBuffer = null
    if ((filterEnty.puar == 0 || filterEnty.puar.toString().trim().equals(""))) {
      sb = new StringBuffer(filterEnty.puar)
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
      sb.append(filterEnty.loadedDate)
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



 // def userId = filterEnty.getLoggedInUserID

  /**
   * Get the selected article list from art search dialog
   */
  def isReadOnlyMode(): Boolean = {
    var result = false

    /* Do history data check here */

    result
  } // isReadOnlyMode

  var oiREADGlue:FileuploadOIReadGlue = null
   var oicudglue:FileuploadOICUDGlue =null
  

  /**
   * To get the filter entity
   */
 /* def getFilterEntity(): FileuploadOIFilterEntity= {
    var entity: FileuploadOIFilterEntity = null
    try {
      if (!rootPageParameters.getValues("paramPUAR").isEmpty()) {
        val selPuar = pageParameters.get("paramPUAR").toString().toInt
        val selAssortment = pageParameters.get("paramAssortment").toString()
        
         tranEnd = pageParameters.get("tranEnd").toString()

        val selOrdDay = {
          if (pageParameters.get("paramOrderDay").toString == null || pageParameters.get("paramOrderDay").toString == "") null
          else getSession().asInstanceOf[RootSession].dateFormat.parse(pageParameters.get("paramOrderDay").toString)
        }
        entity = FileuploadOIFilterEntity(selPuar,  selOrdDay)

        /** setting the selected puar and assortment into rootsession */
        rootSession.capture.put(rootSession.sel_puar, selPuar.toInt)
        rootSession.capture.put(rootSession.sel_assort, selAssortment)
        
         /*prepend user as "FU" i.e File Upload */
      entity.loggedInUserID_=(RootAppConstants.USER_FILE_UPLOAD+""+getLoggedInUserID.substring(3,getLoggedInUserID.length()))
      } 
    } catch {
      case e: Exception => log.debug("getSelFilterEntity failed:" ,e); 
    } //end of try

    entity
  } //end of getFilterEntity*/
   
  /**create Glue object with selected filter entity*/
  def getOIReadGlue = {
    if (oiREADGlue == null) oiREADGlue = new FileuploadOIReadGlue(Option(selFLEnty))
    oiREADGlue
  } //end of getOIReadGlue
  
  
  
  def getOICUDGlue={
    if (oicudglue == null) oicudglue = new FileuploadOICUDGlue(Option(selFLEnty))
    oicudglue
    
  }

  
  
  /**
   * To check whether the given filter criteria is valid or not
   */
  def doValidation(lstEnty: ListBuffer[FileuploadOIEntity],filterEnty:FileuploadOIFilterEntity): ListBuffer[FileuploadOIEntity] = {
    //val filterEnty = selFLEnty
    var mdResultMap = scala.collection.mutable.HashMap[Date, List[ArtDCStoreTreeEntity]]()
    try {
      //Article info map to fetch valid articles for the current day to process the distributions
      val artInfoMap4CurrDay = RootApp.proxyMD.getArticleInfoMap().filter(ele => (filterEnty.loadedDate.compareTo(ele._2.fromDate) >= 0 && filterEnty.loadedDate.compareTo(ele._2.toDate) <= 0))
      //if (artInfoMap4CurrDay.size > 0) mdResult = buildArtDcStRelation(filterEnty)
      val exportedProjInfo = getOIReadGlue.getAllExportedProjInfo
      val dcDBList = RootApp.proxyMD.getDCInfoMap().keys.toList.map(s => s.toString())
      lstEnty.foreach(enty => {
        var artInfoMap = HashMap[ArtVarGeb, ArticleInfoEntity]()
        enty.processType match {
          //here we are not allowing process type=2.In case if we want to add than add 2 in case.
          case 6 | 2   =>
            enty.isStockType = false; artInfoMap = artInfoMap4CurrDay
          /*case 4 =>
            enty.isStockType = false; artInfoMap = RootApp.proxyMD.getArticleInfoMap(enty.delDay, enty.avg)
          case 1 => {
            enty.isStockType = true
            artInfoMap = RootApp.proxyMD.getArticleInfoMap(enty.delDay, enty.avg)
          }
          case 71 => {
            artInfoMap = RootApp.proxyMD.getArticleInfoMap(DateUtil.today, enty.avg)
          }
          case 81 => {
            enty.isStockTypewithRemarks = true
            artInfoMap = RootApp.proxyMD.getArticleInfoMap(enty.delDay, enty.avg)
          }*/
          case _ => enty.liErrorCode.append(OIErrors.INV_PROCESS_TYPE_014); artInfoMap = artInfoMap4CurrDay
        }
        /**To check the given delivery date is in the past or not*/
        if ((enty.isStockType) || (enty.isStockTypewithRemarks) || (enty.isOMStockDist) || (enty.isOMBBXDRushDist) || (enty.isDsd)) isDelDateInPast(enty)

        /*set the additional  article information */
        if (artInfoMap.get(enty.avg) != None) setArticleInfo(artInfoMap, enty)

        isArtBelongsToSelPuar(enty, filterEnty, artInfoMap)
        
        if(!enty.isPriceUpload){
        isVaildAssrtStatus(enty, filterEnty, artInfoMap)}
         
        if(!enty.isPriceUpload && (!enty.isStockOrderCorr && enty.liErrorCode.isEmpty) && !enty.isSupplierMoq){
        isValidArtOrderDate(enty, filterEnty, artInfoMap)}
        
        if(!enty.isPriceUpload  && (!enty.isStockOrderCorr && enty.liErrorCode.isEmpty) && !enty.isSupplierMoq){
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
           // osDelday(enty, filterEnty)
            //dcCalDelday(enty, filterEnty)
          }
          case 5 => {
            isHolidayDeliveryDate(enty, filterEnty)
            
            val dsdExistingArtList = getOIReadGlue.getExistingSmplDSDOrdInfo(enty.puar, enty.hier_lfd, enty.suppNo, enty.delDay)
            
            if(dsdExistingArtList != null && !dsdExistingArtList.isEmpty){
             // osDelday(enty, filterEnty)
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
            getOIReadGlue.checkArtSuppRelation4OMXD(liEle._2.head) match {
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
            getOIReadGlue.checkArtSuppRelation4OMXD(liEle._2.head) match {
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
            getOIReadGlue.getSupplierListforDsd(liEle._2.head) match {
              case false => { liEle._2 map (_.liErrorCode.append(OIErrors.INV_SUPP_005)) }
              case true  => // do nothing
            }
          }
          case None => liEle._2 map (_.liErrorCode.append(OIErrors.INV_SUPP_005))
        }

      })

      /**Check Article DC Supplier relation is valid or not for this given stock records*/
      getOIReadGlue.checkArtDCSuppRelation4Stock(lstEnty.filter(_.liErrorCode.isEmpty).filter(_.isStockType))
      getOIReadGlue.checkArtDCSuppRelation4Stock(lstEnty.filter(_.liErrorCode.isEmpty).filter(_.isStockTypewithRemarks))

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

  def isDistExists(lbIOEnty: ListBuffer[FileuploadOIEntity]) = {
    try {
      getOIReadGlue.isDistExists(lbIOEnty)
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
  def setArticleInfo(artMD: scala.collection.immutable.HashMap[ArtVarGeb, ArticleInfoEntity], enty: FileuploadOIEntity): Unit = {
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
  def isValidArt(oiEnty: FileuploadOIEntity, artInfoMap: HashMap[ArtVarGeb, ArticleInfoEntity]): FileuploadOIEntity = {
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
  def isValidSID(oiEnty: FileuploadOIEntity, artInfoMap: HashMap[ArtVarGeb, ArticleInfoEntity], mdResult: List[ArtDCStoreTreeEntity]): FileuploadOIEntity = {
    /*  get store info  */
    val storeMD = RootApp.proxyMD.getStoreInfoMap()
    var sid = 0
    var dcNr = 0
    if (oiEnty.processType == 5) {
      oiEnty.hier_lfd_=(oiREADGlue.CheckSidforDsd(oiEnty.sid, oiEnty.delDay))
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
  def isExpProject(oiEntyList: ListBuffer[FileuploadOIEntity], expProjList: ListBuffer[ExportedProjEntity]) {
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
  def isValidArtOrderDate(oiEnty: FileuploadOIEntity, filterEnty: FileuploadOIFilterEntity, artInfoMap: HashMap[ArtVarGeb, ArticleInfoEntity]): FileuploadOIEntity = {
    (artInfoMap.get(oiEnty.avg) != None) match {
      case true => {
        //order day check is not required for stock order, it is only required for distribution records.
        if (oiEnty.isDistType && artInfoMap.get(oiEnty.avg).get.fromDate.compareTo(filterEnty.loadedDate) >= 0) oiEnty.liErrorCode.append(OIErrors.INV_ART_ORD_DATE_003)
      } // TODO give message into feedback panel as selected Article OrderDate was not found in In memory!!
      case false => oiEnty.liErrorCode.append(OIErrors.INV_ART_ORD_DATE_003) // TODO give message into feedback panel as selected Article OrderDate was not found in In memory!!
    }
    oiEnty
  } //end of isValidArtOrderDate

  def isHolidayDeliveryDate(oiEnty: FileuploadOIEntity, filterEnty: FileuploadOIFilterEntity): FileuploadOIEntity = {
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

 /* def osDelday(oiEnty: FileuploadOIEntity, filterEnty: FileuploadOIFilterEntity): FileuploadOIEntity = {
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
  } //End of osDelday*/

 /* def dcCalDelday(oiEnty: FileuploadOIEntity, filterEnty: FileuploadOIFilterEntity): FileuploadOIEntity = {
    try {
      if (filterEnty.osDelDayCheck && oiEnty.osCalDate != null) {
        var delDay = oiEnty.osCalDate
        oiEnty.dcCalDate = getOIReadGlue.calLeadtimeCorrDelDateForDC(delDay, oiEnty.dcNr.toInt)
        oiEnty.isOSDeldateChange = true
      } else if (oiEnty.ProposedDate != null) {
        var delDay = oiEnty.ProposedDate
        oiEnty.dcCalDate = getOIReadGlue.calLeadtimeCorrDelDateForDC(delDay, oiEnty.dcNr.toInt)
      } else {
        var delDay = oiEnty.delDay
        oiEnty.dcCalDate = getOIReadGlue.calLeadtimeCorrDelDateForDC(delDay, oiEnty.dcNr.toInt)
      }
    } catch {
      case e: Throwable => log.error("dcCalDelday failed:", e)
    }
    oiEnty
  } //End of dcCalDelday*/

  /**
   * To check the valid DC Delivery Dates
   */
  def isDcDeliveryDate(oiEnty: FileuploadOIEntity, filterEnty: FileuploadOIFilterEntity): FileuploadOIEntity = {
    try {
      var delDay = oiEnty.delDay
      var validDCDelday = getOIReadGlue.checkvalidDelDateForDC(oiEnty.dcNr.toInt, DateUtil.getCurrentDate(), delDay)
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
  def isValidArtDelDate(oiEnty: FileuploadOIEntity, filterEnty: FileuploadOIFilterEntity, artInfoMap: HashMap[ArtVarGeb, ArticleInfoEntity]): FileuploadOIEntity = {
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
  def isDelDateInPast(oiEnty: FileuploadOIEntity): FileuploadOIEntity = {
    val df = new SimpleDateFormat("dd.MM.yyyy")
    if (oiEnty.delDay == null || oiEnty.delDay.before(df.parse(df.format(new Date())))) oiEnty.liErrorCode.append(OIErrors.INV_ART_DEL_DATE_004)
    oiEnty
  } //end of isValidDelDate

  /**
   * to check correctness of given supplier
   *
   */
  def isValidSuplr(oiEnty: FileuploadOIEntity, filterEnty: FileuploadOIFilterEntity, artInfoMap: HashMap[ArtVarGeb, ArticleInfoEntity]): FileuploadOIEntity = {
    if(oiEnty.isSupplierMoq){
    if (oiEnty.suppNo == None) oiEnty.liErrorCode.append(OIErrors.INV_SUPP_005)
    else if (!getOIReadGlue.getSupplierListForSupplierMOQ(artInfoMap.values.toList, oiEnty.suppNo.get).contains(oiEnty.suppNo.get)) oiEnty.liErrorCode.append(OIErrors.INV_SUPP_005)
    }
    else{
    if (oiEnty.suppNo == None) oiEnty.liErrorCode.append(OIErrors.INV_SUPP_005)
    else if (!getOIReadGlue.getSupplierList(artInfoMap.values.toList, oiEnty.suppNo.get, oiEnty.hier_lfd).contains(oiEnty.suppNo.get)) oiEnty.liErrorCode.append(OIErrors.INV_SUPP_005)
    }
    oiEnty
  } //end of isValidSuplr

  /**
   * to check whether of supplier exist for BBXD Default Assortment
   *
   */
  def suplrNotExistForBBXD(oiEnty: FileuploadOIEntity, filterEnty: FileuploadOIFilterEntity, artInfoMap: HashMap[ArtVarGeb, ArticleInfoEntity]): FileuploadOIEntity = {
    oiEnty.liErrorCode.append(OIErrors.SUPP_NOT_EXIST_FOR_BBXD_DEFAULT_009)
    oiEnty
  } //end of suplrNotExistForBBXD

  /**
   * to check whether of supplier exist for STAS Assortment
   *
   */
  def isSuplrExistForSTAS(oiEnty: FileuploadOIEntity, filterEnty: FileuploadOIFilterEntity, artInfoMap: HashMap[ArtVarGeb, ArticleInfoEntity]): FileuploadOIEntity = {
    oiEnty.liErrorCode.append(OIErrors.SUPP_EXIST_FOR_STAS_010)
    oiEnty
  } //end of isSuplrExistForSTAS
  /**
   * to check correctness of given article belongs to the selected PUAR
   *
   */
  def isArtBelongsToSelPuar(oiEnty: FileuploadOIEntity, filterEnty: FileuploadOIFilterEntity, artInfoMap: HashMap[ArtVarGeb, ArticleInfoEntity]): FileuploadOIEntity = {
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
  def isVaildAssrtStatus(oiEnty: FileuploadOIEntity, filterEnty: FileuploadOIFilterEntity, artInfoMap: HashMap[ArtVarGeb, ArticleInfoEntity]): FileuploadOIEntity = {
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
  def setMOQandFactor(lbIOEnty: ListBuffer[FileuploadOIEntity]) = {
    try {
     getOIReadGlue.setMOQandFactor(lbIOEnty)
    } catch {
      case e: Exception => {
        log.error("setMOQandFactor  failed:", e)
      }
    } finally {
    } //end of try
  }

  /**Check Given DC number is valid or not for the given STock type record*/
  def isValidDC4Stock(oiEnty: FileuploadOIEntity, dcDBList: List[String]) = {
    if (!dcDBList.contains(oiEnty.dcNr.toString())) oiEnty.liErrorCode.append(OIErrors.INV_DC_012)
  }

}