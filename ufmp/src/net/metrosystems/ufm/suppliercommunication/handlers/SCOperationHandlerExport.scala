  package net.metrosystems.ufm.suppliercommunication.handlers

  import java.io.ByteArrayOutputStream
  import java.io.IOException
  import java.io.OutputStream
  import java.math.{BigDecimal => JBigDecimal}
  import java.math.{BigInteger => JBigInteger}
  import java.sql.Connection
  import java.sql.PreparedStatement
  import java.sql.SQLException
  import java.text.SimpleDateFormat
  import java.util.Calendar
  import java.util.Collections
  import java.util.Date
  import java.util.Locale
  import java.util.TimeZone
  import java.util.TreeMap

import scala.annotation.serializable
  import scala.collection.JavaConversions.asJavaCollection
  import scala.collection.JavaConversions.asScalaBuffer
  import scala.collection.JavaConversions.asScalaSet
  import scala.collection.JavaConversions.bufferAsJavaList
  import scala.collection.JavaConversions.mapAsJavaMap
  import scala.collection.JavaConversions.mutableMapAsJavaMap
  import scala.collection.JavaConversions.mutableSetAsJavaSet
  import scala.collection.JavaConversions.seqAsJavaList
  import scala.collection.mutable.HashMap
  import scala.collection.mutable.HashSet
  import scala.collection.mutable.ListBuffer
  import scala.language.implicitConversions
  import scala.math.round

import de.mgi.mms.ufm2.reporting.core.DataModelReflector
  import de.mgi.mms.ufm2.reporting.core.HeaderDataReflector
  import de.mgi.mms.ufm2.reporting.core.ReportGenerator
  import de.mgi.mms.ufm2.reporting.core.ReportType
  import net.metrosystems.base.util.DateUtil
  import net.metrosystems.base.util.DateUtil.getLogDuration
  import net.metrosystems.base.util.DateUtil.getLogTime
  import net.metrosystems.base.util.DateUtil.today
  import net.metrosystems.base.util.StateChangeType
  import net.metrosystems.base.util.UFMLogger.log
  import net.metrosystems.base.web.RootApp
  import net.metrosystems.base.web.RootAppConstants
  import net.metrosystems.base.web.session.RootSession
  import net.metrosystems.ufm.common.reports.ReportsOutputStream
  import net.metrosystems.ufm.common.reports.ResourceLoader
  import net.metrosystems.ufm.common.reports.entity.ReportDescription
  import net.metrosystems.ufm.common.util.UFMUtils
  import net.metrosystems.ufm.generalparameter.entity.SteeringParamEntity
  import net.metrosystems.ufm.suppliercommunication.entity.OrderArticleEntity
  import net.metrosystems.ufm.suppliercommunication.entity.OrderEntity
  import net.metrosystems.ufm.suppliercommunication.entity.SCEntity
  import net.metrosystems.ufm.suppliercommunication.entity.SCFilterEntity
  import net.metrosystems.ufm.suppliercommunication.entity.SCGlue
  import net.metrosystems.ufm.suppliercommunication.entity.common.CompanyEntity
  import net.metrosystems.ufm.suppliercommunication.entity.common.FormaterUtil
  import net.metrosystems.ufm.suppliercommunication.entity.common.SCCommonUtil
  import net.metrosystems.ufm.suppliercommunication.entity.common.SCComparators
  
  
@serializable
class SCOperationHandlerExport(filterEnty: SCFilterEntity,session:RootSession=null) {

  //val rootSession = session
 
  //val filterEnty = ms.scFilterEnty
  //ufm-600 defect reports generating in local language only
	val localeString = if(session!=null)Array(session.getLocale().getLanguage(),session.getLocale().getCountry()) else RootApp.defaultLocale.split("_")
  /**set the current local*/
  val locale = new Locale(localeString(0), localeString(1))
  //val country = "DE"

  ResourceLoader.locale_=(locale)
  //val hostname = rootSession.hostName
  val hostname = ""
  val proLoader = ResourceLoader
  val scGlue = new SCGlue(filterEnty)
  

  val stockOrdMap = HashMap[Long, ListBuffer[OrderEntity]]()
  val crossDockOrdMap = HashMap[Long, ListBuffer[OrderArticleEntity]]()
  val preOrdList = ListBuffer[OrderEntity]()
  var dsdOrderArticleMap = Map[String, ListBuffer[OrderArticleEntity]]()
  lazy val proName: String = scGlue.getProName()
  lazy val actualParamConfig = SCCommonUtil.getSteeringAndOrdRptsParams()

  

  /** call  to Send Ordered message to suppliers and Export orders.*/

  def doSendOrderMessageToSuppliers(suppList: ListBuffer[SCEntity],ordType:String=null): (Int, ListBuffer[String]) = {
    var con:Connection =null
    var result = 0
    val messages = ListBuffer[String]()
    try {
       con = RootApp.datasource.getConnection
      log.info("Start: SCOpreationHandler Send Order Message to Suppliers"); val startTime = getLogTime
      con.setAutoCommit(false)
      if (suppList != null && suppList.size > 0 && checkCommChanelSel(suppList)) {
        val isSAExpDone = checkSaExpDone
        if (isSAExpDone.size == 0) {

        // to save order comments.
        if (suppList.filter(_.getChangeType == StateChangeType.UPDATE).size > 0)
          scGlue.doSaveOrderComments(suppList)
        val selectedSupplierPDFList = ListBuffer[SCEntity]()
        val selectedSupplierEDIList = ListBuffer[SCEntity]()
        val selectedSupplierVTOList = ListBuffer[SCEntity]()
        var emailMessages = ListBuffer[String]()
        var faxMessages = ListBuffer[String]()
        var ediMessages = (ListBuffer[String](), ListBuffer[String]())
        var emailClientMessages: HashMap[String, HashMap[String, String]] = null
        var faxClientMessages: HashMap[String, HashMap[String, String]] = null
        val ediClientMessages = HashMap[String, ListBuffer[String]]()
        var vtoMessages = (ListBuffer[String](), ListBuffer[String]())

        var attachmentFile: Array[Byte] = null

        val documentType = getOrdAndDocTypes(filterEnty.parentView, filterEnty.mode)
        //prepare the ordered articles data
        val resultList = prepareOrdArticleMap(suppList, documentType, con,ordType)

        selectedSupplierPDFList.++=(resultList._1)
        selectedSupplierEDIList.++=(resultList._2)
        selectedSupplierVTOList.++=(suppList.filter(_.isVTOSupplier))

        if (!selectedSupplierVTOList.isEmpty) {
    selectedSupplierVTOList.groupBy(_.tradingOfcType).foreach(ele => ele match {case (tradingType,tradingTypeSupList)=>{
            val TOSuppList = tradingTypeSupList.filterNot(_.isVTOService).map(_.supNo)
          documentType match {
            case RootAppConstants.PRE_ORDER_DOCUMENT => {          
              if(TOSuppList.size>0) vtoMessages = scGlue.getSCVTOGlue.exportToVTO(filterEnty,  tradingTypeSupList.filterNot(_.isVTOService), preOrdList.filter(ele=> TOSuppList.contains(ele.getSupplierNumber())), null, null, hostname, con,tradingType)
              if (vtoMessages._1 == null || vtoMessages._1.isEmpty) {
                val preOrdNums = new StringBuffer()
                preOrdList.foreach(preOrd => preOrdNums.append(preOrd.preOrderNumber + " "))
                messages.++=(vtoMessages._2)

                scGlue.getSCHelperGlue.writeInMesgTable(RootAppConstants.MESSAGE_TYPE_VTO_EXPORT, "The TO file transfer was successfully done for the stock order(s) "+preOrdNums+"!", RootAppConstants.PRIORITY_INFO, null, con)
                tradingTypeSupList.foreach(supEnty => {
                  supEnty.vtoExpSuccess_=(true); supEnty.ordSuccess_=(true);
                  log.info("No. of attempts to transfer order through VTO for supplier " + supEnty.supNo + " is " + (supEnty.vtoExpNotSuccessCounter + 1))
                })
              } else {
                messages.++=(vtoMessages._1)
                vtoMessages._1.foreach(mesg => {
                  scGlue.getSCHelperGlue.writeInMesgTable(RootAppConstants.MESSAGE_TYPE_VTO_EXPORT, mesg, RootAppConstants.PRIORITY_ERROR, null, con)
                })
                tradingTypeSupList.foreach(supEnty => {
                  supEnty.vtoExpSuccess_=(false); supEnty.vtoExpNotSuccessCounter_=(supEnty.vtoExpNotSuccessCounter + 1)
                  log.info("No. of attempts to transfer order through TO for supplier " + supEnty.supNo + " is " + (supEnty.vtoExpNotSuccessCounter + 1))
                })
              }

            }
            case (RootAppConstants.BBXD_ORDER_DOCUMENT | RootAppConstants.RUSH_ORDER_DOCUMENT) => {           
              val orderArticlesList = ListBuffer[OrderArticleEntity]()
              tradingTypeSupList.filterNot(_.isVTOService).foreach(ele => {
                 if(crossDockOrdMap.contains(ele.supNo)) orderArticlesList ++= crossDockOrdMap.get(ele.supNo).get
              })
             if(TOSuppList.size>0) vtoMessages = scGlue.getSCVTOGlue.exportToVTO(filterEnty, tradingTypeSupList.filterNot(_.isVTOService), null, null, orderArticlesList, hostname, con,tradingType)

              if (vtoMessages._1 == null || vtoMessages._1.isEmpty) {
                val orderType = documentType match { case RootAppConstants.BBXD_ORDER_DOCUMENT => RootAppConstants.ORDER_TYPE_BBXD_ORDER_STRING; case RootAppConstants.RUSH_ORDER_DOCUMENT => RootAppConstants.ORDER_TYPE_RUSH_ORDER_STRING }
                val suppliers = new String()
                tradingTypeSupList.foreach(supEnty => {
                  supEnty.commWayStatus_=( scGlue.getCumulatedOrderType(supEnty.commWayStatus, RootAppConstants.STATUS_ORDER_ORDERED_BY_EDI))

                  log.info("No. of attempts to transfer order through TO for supplier " + supEnty.supNo + " is " + (supEnty.vtoExpNotSuccessCounter + 1))
                  supEnty.vtoExpSuccess_=(true); supEnty.ordSuccess_=(true)
                  suppliers.+(supEnty.supNo + " ")
                })
                // BBXD EDI Export
                if (documentType == RootAppConstants.BBXD_ORDER_DOCUMENT)
                  scGlue.getSCHelperGlue.writeInMesgTable(RootAppConstants.MESSAGE_TYPE_VTO_EXPORT, "The TO file transfer was successfully done for assortment"+proName+","+suppliers+"!",
                      
                    RootAppConstants.PRIORITY_INFO, null, con)

                else if (documentType == RootAppConstants.RUSH_ORDER_DOCUMENT)
                  scGlue.getSCHelperGlue.writeInMesgTable(RootAppConstants.MESSAGE_TYPE_VTO_EXPORT, "The TO file transfer was successfully done for the supplier"+suppliers+"!",
                    RootAppConstants.PRIORITY_INFO, null, con)
                messages.++=(vtoMessages._2)
              } else {
                messages.++=(vtoMessages._1)
                vtoMessages._1.foreach(mesg => {
                  scGlue.getSCHelperGlue.writeInMesgTable(RootAppConstants.MESSAGE_TYPE_VTO_EXPORT, mesg, RootAppConstants.PRIORITY_ERROR, null, con)
                })
                tradingTypeSupList.foreach(supEnty => {
                  log.info("No. of attempts to transfer order through TO for supplier " + supEnty.supNo + " is " + (supEnty.vtoExpNotSuccessCounter + 1))
                  supEnty.vtoExpSuccess_=(false); supEnty.vtoExpNotSuccessCounter_=(supEnty.vtoExpNotSuccessCounter + 1)
                })
              }
            }
            case RootAppConstants.DSD_ORDER_DOCUMENT => {
              
              if (filterEnty.parentView.equals("DSD_ORDER_NEW_VIEW"))
              {
                 tradingTypeSupList.filterNot(_.isVTOService).foreach(supEnty => {                    
                     if(TOSuppList.size>0) vtoMessages = scGlue.getSCVTOGlue.exportToVTO(filterEnty, tradingTypeSupList, null, dsdOrderArticleMap.get(supEnty.supNo.toString() + filterEnty.sid + filterEnty.deliveryDate).get, null, hostname, con,tradingType)
                      if (vtoMessages._1 == null || vtoMessages._1.isEmpty) {
                      scGlue.getSCHelperGlue.writeInMesgTable(RootAppConstants.MESSAGE_TYPE_VTO_EXPORT, "The VTO file transfer was successfully done for DSD order number "+filterEnty.ordNoInCondition+", "+filterEnty.supNo.toString+"!=======",
                      RootAppConstants.PRIORITY_INFO, null, con)
                      messages.++=(vtoMessages._2)
                      supEnty.vtoExpSuccess_=(true); supEnty.ordSuccess_=(true)
                       }
                     else {
                messages.++=(ediMessages._1)
                ediMessages._1.foreach(mesg => {
                scGlue.getSCHelperGlue.writeInMesgTable(RootAppConstants.MESSAGE_TYPE_VTO_EXPORT, mesg, RootAppConstants.PRIORITY_ERROR, null, con)
                })
                  supEnty.vtoExpSuccess_=(false); supEnty.vtoExpNotSuccessCounter_=(supEnty.vtoExpNotSuccessCounter + 1)
                 }
                 
                 })
                
              }
         
              else if (filterEnty.parentView.equals("DSD_ORDER_VIEW")||filterEnty.parentView.equals("FILE_UPLOAD_DSD_ORDER")){            
              if(TOSuppList.size>0) vtoMessages = scGlue.getSCVTOGlue.exportToVTO(filterEnty, tradingTypeSupList.filterNot(_.isVTOService), null, dsdOrderArticleMap.get(filterEnty.supNo.toString + filterEnty.sid + filterEnty.deliveryDate).get, null, hostname, con,tradingType)           
              }
              if (vtoMessages._1 == null || vtoMessages._1.isEmpty) {
                scGlue.getSCHelperGlue.writeInMesgTable(RootAppConstants.MESSAGE_TYPE_VTO_EXPORT, "The TO file transfer was successfully done for DSD order number "+filterEnty.ordNoInCondition+", "+filterEnty.supNo.toString+"!=======",
                  RootAppConstants.PRIORITY_INFO, null, con)
                messages.++=(vtoMessages._2)
                tradingTypeSupList.foreach(supEnty => {
                  log.info("No. of attempts to transfer order through TO for supplier " + supEnty.supNo + " is " + (supEnty.vtoExpNotSuccessCounter + 1));
                  supEnty.vtoExpSuccess_=(true); supEnty.ordSuccess_=(true)
                })
              }
              else {
                messages.++=(vtoMessages._1)
                vtoMessages._1.foreach(mesg => {
                  scGlue.getSCHelperGlue.writeInMesgTable(RootAppConstants.MESSAGE_TYPE_VTO_EXPORT, mesg, RootAppConstants.PRIORITY_ERROR, null, con)
                })
                tradingTypeSupList.foreach(supEnty => {
                  log.info("No. of attempts to transfer order through TO for supplier " + supEnty.supNo + " is " + (supEnty.vtoExpNotSuccessCounter + 1))
                  supEnty.vtoExpSuccess_=(false); supEnty.vtoExpNotSuccessCounter_=(supEnty.vtoExpNotSuccessCounter + 1)
                })
              }
            }
          }
     }
    
     
        } // end of VTO
     )
        }

        if (!selectedSupplierEDIList.isEmpty) {
          documentType match {
            case RootAppConstants.PRE_ORDER_DOCUMENT => {
              var edipreOrdList = preOrdList.filter{ele => selectedSupplierEDIList.groupBy(_.supNo).keys.contains(ele.supplierNumber.toLong)}
              ediMessages = scGlue.getSCEDIGlue.exportToEDI(filterEnty, selectedSupplierEDIList, edipreOrdList, null, null, hostname, con)
                     if (ediMessages._1 == null || ediMessages._1.isEmpty) {
                val preOrdNums = new StringBuffer()
                preOrdList.foreach(preOrd => preOrdNums.append(preOrd.preOrderNumber + " "))
                messages.++=(ediMessages._2)

                scGlue.getSCHelperGlue.writeInMesgTable(RootAppConstants.MESSAGE_TYPE_EDI_EXPORT, "The EDI export (Stock order) was successfully done for the stock order(s) "+preOrdNums.toString()+"!", RootAppConstants.PRIORITY_INFO, null, con)
                selectedSupplierEDIList.foreach(supEnty => {
                  supEnty.ediExpSuccess_=(true); supEnty.ordSuccess_=(true);
                  log.info("No. of attempts to Export the order through EDI for supplier " + supEnty.supNo + " is " + (supEnty.ediExpNotSuccessCounter + 1))
                })
              } else {
                messages.++=(ediMessages._1)
                ediMessages._1.foreach(mesg => {
                  scGlue.getSCHelperGlue.writeInMesgTable(RootAppConstants.MESSAGE_TYPE_EDI_EXPORT, mesg, RootAppConstants.PRIORITY_ERROR, null, con)
                })
                selectedSupplierEDIList.foreach(supEnty => {
                  supEnty.ediExpSuccess_=(false); supEnty.ediExpNotSuccessCounter_=(supEnty.ediExpNotSuccessCounter + 1)
                  log.info("No. of attempts to Export the order through EDI for supplier " + supEnty.supNo + " is " + (supEnty.ediExpNotSuccessCounter + 1))
                })
              }

            }
            case (RootAppConstants.BBXD_ORDER_DOCUMENT | RootAppConstants.RUSH_ORDER_DOCUMENT) => {       
              val orderArticlesList = ListBuffer[OrderArticleEntity]()
              selectedSupplierEDIList.foreach(ele => {
                 if(crossDockOrdMap.contains(ele.supNo)) orderArticlesList ++= crossDockOrdMap.get(ele.supNo).get
              })
              ediMessages = scGlue.getSCEDIGlue.exportToEDI(filterEnty, selectedSupplierEDIList, null, null, orderArticlesList, hostname, con)

              if (ediMessages._1 == null || ediMessages._1.isEmpty) {
                val orderType = documentType match { case RootAppConstants.BBXD_ORDER_DOCUMENT => RootAppConstants.ORDER_TYPE_BBXD_ORDER_STRING; case RootAppConstants.RUSH_ORDER_DOCUMENT => RootAppConstants.ORDER_TYPE_RUSH_ORDER_STRING }
                val suppliers = new String()
                selectedSupplierEDIList.foreach(supEnty => {
                  supEnty.commWayStatus_=( scGlue.getCumulatedOrderType(supEnty.commWayStatus, RootAppConstants.STATUS_ORDER_ORDERED_BY_EDI))
                  log.info("No. of attempts to Export the order through EDI for supplier " + supEnty.supNo + " is " + (supEnty.ediExpNotSuccessCounter + 1))
                  supEnty.ediExpSuccess_=(true); supEnty.ordSuccess_=(true)
                  suppliers.+(supEnty.supNo + " ")
                })
                // BBXD EDI Export
                if (documentType == RootAppConstants.BBXD_ORDER_DOCUMENT)
                  scGlue.getSCHelperGlue.writeInMesgTable(RootAppConstants.MESSAGE_TYPE_EDI_EXPORT, "The EDI export (BBXD) was successfully done for assortment "+proName+", supplier(s) "+suppliers+"!" , RootAppConstants.PRIORITY_INFO, null, con)

                else if (documentType == RootAppConstants.RUSH_ORDER_DOCUMENT)
                  scGlue.getSCHelperGlue.writeInMesgTable(RootAppConstants.MESSAGE_TYPE_EDI_EXPORT, "The EDI export (RUSH) was successfully done for the supplier(s) "+suppliers+"!" , RootAppConstants.PRIORITY_INFO, null, con)
                messages.++=(ediMessages._2)
              } else {
                messages.++=(ediMessages._1)
                ediMessages._1.foreach(mesg => {
                  scGlue.getSCHelperGlue.writeInMesgTable(RootAppConstants.MESSAGE_TYPE_EDI_EXPORT, mesg, RootAppConstants.PRIORITY_ERROR, null, con)
                })
                selectedSupplierEDIList.foreach(supEnty => {
                  log.info("No. of attempts to Export the order through EDI for supplier " + supEnty.supNo + " is " + (supEnty.ediExpNotSuccessCounter + 1))
                  supEnty.ediExpSuccess_=(false); supEnty.ediExpNotSuccessCounter_=(supEnty.ediExpNotSuccessCounter + 1)
                })
              }
            }
            case RootAppConstants.DSD_ORDER_DOCUMENT => {
               if (filterEnty.parentView.equals("DSD_ORDER_NEW_VIEW"))
              {
                 selectedSupplierEDIList.foreach(supEnty => {                
                 ediMessages = scGlue.getSCEDIGlue.exportToEDI(filterEnty, selectedSupplierEDIList, null, dsdOrderArticleMap.get(supEnty.supNo.toString() + filterEnty.storeHierNo + DateUtil.formatDateRev(filterEnty.deliveryDate)).get, null, hostname, con)
                 if (ediMessages._1 == null || ediMessages._1.isEmpty) {
                val ediMesg = "The EDI export (DSD) was successfully done for DSD order number "+filterEnty.ordNoInCondition+", supplier "+filterEnty.supNo.toString+" !"
                scGlue.getSCHelperGlue.writeInMesgTable(RootAppConstants.MESSAGE_TYPE_EDI_EXPORT, ediMesg, RootAppConstants.PRIORITY_INFO, null, con)
                messages.++=(ediMessages._2)
                supEnty.ediExpSuccess_=(true); supEnty.ordSuccess_=(true)
              } else {
                messages.++=(ediMessages._1)
                ediMessages._1.foreach(mesg => {
                  scGlue.getSCHelperGlue.writeInMesgTable(RootAppConstants.MESSAGE_TYPE_EDI_EXPORT, mesg, RootAppConstants.PRIORITY_ERROR, null, con)
                })
                  supEnty.ediExpSuccess_=(false); supEnty.ediExpNotSuccessCounter_=(supEnty.ediExpNotSuccessCounter + 1)
                 }
              })
              }          
             else if (filterEnty.parentView.equals("DSD_ORDER_VIEW")||filterEnty.parentView.equals("FILE_UPLOAD_DSD_ORDER")){             
              ediMessages = scGlue.getSCEDIGlue.exportToEDI(filterEnty, selectedSupplierEDIList, null, dsdOrderArticleMap.get(filterEnty.supNo.toString + filterEnty.sid + filterEnty.deliveryDate).get, null, hostname, con)
                if (ediMessages._1 == null || ediMessages._1.isEmpty) {
                val ediMesg = "The EDI export (DSD) was successfully done for DSD order number "+filterEnty.ordNoInCondition+", supplier "+filterEnty.supNo.toString+" !"
                scGlue.getSCHelperGlue.writeInMesgTable(RootAppConstants.MESSAGE_TYPE_EDI_EXPORT, ediMesg, RootAppConstants.PRIORITY_INFO, null, con)
                messages.++=(ediMessages._2)
                selectedSupplierEDIList.foreach(supEnty => {
                  log.info("No. of attempts to Export the order through EDI for supplier " + supEnty.supNo + " is " + (supEnty.ediExpNotSuccessCounter + 1));
                  supEnty.ediExpSuccess_=(true); supEnty.ordSuccess_=(true)
                })
              } else {
                messages.++=(ediMessages._1)
                ediMessages._1.foreach(mesg => {
                  scGlue.getSCHelperGlue.writeInMesgTable(RootAppConstants.MESSAGE_TYPE_EDI_EXPORT, mesg, RootAppConstants.PRIORITY_ERROR, null, con)
                })
                selectedSupplierEDIList.foreach(supEnty => {
                  log.info("No. of attempts to Export the order through EDI for supplier " + supEnty.supNo + " is " + (supEnty.ediExpNotSuccessCounter + 1))
                  supEnty.ediExpSuccess_=(false); supEnty.ediExpNotSuccessCounter_=(supEnty.ediExpNotSuccessCounter + 1)
                })
              }
            }
            
            }
          }
        } // end of EDI

        //Email/FAX process
        suppList.foreach(ele => {
          var mailTxt = proLoader.getKeyVal("see_attachment_doc") + (if (RootApp.defaultLocale != null && RootApp.defaultLocale.equals("ru_RU"))
            "\n" + proLoader.getKeyVal("addtnlSuplrMailCmnt"))
          var test_subj_prefix = proLoader.getKeyVal("test_subj_prefix")
          val (subj, suppOrdInfoSubj) = documentType match {
            case (RootAppConstants.BBXD_ORDER_DOCUMENT | RootAppConstants.RUSH_ORDER_DOCUMENT) => {
              var correctedDeliveryDateDC: Date = null
              if (filterEnty != null && filterEnty.corrDelDateDC != null) correctedDeliveryDateDC = filterEnty.corrDelDateDC
              
              if (correctedDeliveryDateDC == null)
                correctedDeliveryDateDC = SCCommonUtil.calLeadtimeCorrDelDate(actualParamConfig.considerSunLeadtimeCorr, Some(actualParamConfig.corrLeadtimeBBXD), filterEnty.deliveryDate)

                if(filterEnty.ordType.equals(RootAppConstants.RUSH_TYP)&&(filterEnty.parentView.equals( RootAppConstants.FILE_UPLOAD_RUSH_ORDER)))
                  correctedDeliveryDateDC=if(filterEnty.DelDateDC!=null)filterEnty.DelDateDC else SCCommonUtil.calLeadtimeCorrDelDate(actualParamConfig.considerSunLeadtimeCorr, Some(actualParamConfig.corrLeadtimeBBXD), filterEnty.deliveryDate)
                  
              (proLoader.getKeyVal("orderSubject"), ele.supNo + " - " + ele.supName + " - " + RootApp.dateFormat.format(if(filterEnty.isBBXDDSDSupplier==true) filterEnty.deliveryDate else correctedDeliveryDateDC))
            }
            case RootAppConstants.PRE_ORDER_DOCUMENT => {
              val supOrdList = preOrdList.filter(_.getSupplierNumber == ele.supNo).groupBy(_.plannedDeliveryDate).keySet
              var delDay = ""
              if (supOrdList.size > 0) delDay = if (supOrdList.min == supOrdList.max) RootApp.dateFormat.format(supOrdList.min) else (RootApp.dateFormat.format(supOrdList.min) + " - " + RootApp.dateFormat.format(supOrdList.max))
              (proLoader.getKeyVal("preOrderSubjectFrom"), ele.supNo + " - " + ele.supName + " - ")
            }
            case RootAppConstants.DSD_ORDER_DOCUMENT => (proLoader.getKeyVal("dsdOrderSubject"), ele.supNo + " - " + ele.supName + " - " + RootApp.dateFormat.format(filterEnty.deliveryDate))
            case (RootAppConstants.BBXD_ORDER_UPDATE_DOCUMENT | RootAppConstants.RUSH_ORDER_UPDATE_DOCUMENT) => (proLoader.getKeyVal("orderUpdateSubject"), ele.supNo + " - " + ele.supName)
            case RootAppConstants.PRE_ORDER_UPDATE_DOCUMENT => (proLoader.getKeyVal("preOrderUpdateSubject"), ele.supNo + " - " + ele.supName)
            case RootAppConstants.QUANTITY_CHANGE_REPORT_DOCUMENT => (proLoader.getKeyVal("orderUpdateSubject"), "")
            case _ => log.info(" mode is not matched " + documentType); (proLoader.getKeyVal("orderSubject"), ele.supNo + " - " + ele.supName)
          }
       //email is added if either any communication channel is not selected
          if(!(ele.isEmailCheck || ele.isFaxCheck || ele.isEdiCheck || ele.isVTOCheck) && filterEnty.parentView.equals("DSD_ORDER_NEW_VIEW")){
            ele.isEmailCheck = true;
            val suppNos=new StringBuffer(ele.supNo.toString())       
            var strNo= Option(filterEnty.storeHierNo).map(_.toInt) match{
              case Some(x)=>x
              case _=>0
            }
            if(scGlue!=null)
            ele.supEmailInfo_=(scGlue.getEmailIDFrmUserIDForDSD(filterEnty.projectID.toString, filterEnty.deliveryDate, strNo,suppNos, filterEnty.cutoffTime, con))
           mailTxt = proLoader.getKeyVal("see_attachment_doc_No_Comm")
           test_subj_prefix = proLoader.getKeyVal("test_subj_prefix")
          }      
          if (ele.isEmailCheck || ele.isFaxCheck||(filterEnty.isFromAutoExport && ele.isPdfCheck)) {
            attachmentFile = buildOrderDocumentAsByteArray(ele, documentType, filterEnty, con)          
            if (ele.isEmailCheck||(filterEnty.isFromAutoExport && ele.isPdfCheck)) {
            emailClientMessages = HashMap[String, HashMap[String, String]]()          
              emailMessages = scGlue.sendOrderNotifyDocumentToSupplier(ele, filterEnty.mode, documentType, RootAppConstants.EMAIL, attachmentFile, emailClientMessages, mailTxt, test_subj_prefix, subj + " : " + suppOrdInfoSubj,filterEnty.isFromAutoExport,ele.isPdfCheck, con)
              if (!emailMessages.isEmpty || emailMessages.size > 0)
                emailMessages.foreach(mesg => {
                  scGlue.getSCHelperGlue.writeInMesgTable(RootAppConstants.MESSAGE_TYPE_EMAIL, mesg, RootAppConstants.PRIORITY_ERROR, null, con)
                  mesg match {
                    case "noEmailAddressFound" => {messages.+=("Email sending is faild for the supplier"+ele.supName+" because Email address is not found! ")
                      messages.+=("Email sending is faild for the supplier because Email address is not found!")}
                    case _ => messages.+=(mesg)
                  }
                })
              if (emailClientMessages.size > 0 && (emailClientMessages.containsKey("email_successfully_send") || emailClientMessages.containsKey("email_successfully_send_Auto_exp"))) {
                  if (emailClientMessages.containsKey("email_successfully_send")) {
                    val emailMesg = emailClientMessages.get("email_successfully_send").get.get("Name") + "  with the address" + emailClientMessages.get("email_successfully_send").get.get("Email") + " was informed by email with the subject" + emailClientMessages.get("email_successfully_send").get.get("Subject") + "!"
                    scGlue.getSCHelperGlue.writeInMesgTable(RootAppConstants.MESSAGE_TYPE_EMAIL, emailMesg, RootAppConstants.PRIORITY_INFO, null, con)
                    messages.+=(emailMesg)
                  }  
                 if(emailClientMessages.containsKey("email_successfully_send_Auto_exp"))
                  {
                  val emailMesg1 = emailClientMessages.get("email_successfully_send_Auto_exp").get.get("Name")+"  with the address"+emailClientMessages.get("email_successfully_send_Auto_exp").get.get("Email")+" was informed by email with the subject"+emailClientMessages.get("email_successfully_send_Auto_exp").get.get("Subject")+"!"
                  scGlue.getSCHelperGlue.writeInMesgTable(RootAppConstants.MESSAGE_TYPE_EMAIL, emailMesg1, RootAppConstants.PRIORITY_INFO, null, con)
                  messages.+=(emailMesg1)
                  }                
                if (ele.ediExpSuccess) ele.ordSuccess_=(true)
              }
            }


          if (ele.isFaxCheck) {
            faxClientMessages = HashMap[String, HashMap[String, String]]()
         
          faxMessages = scGlue.sendOrderNotifyDocumentToSupplier(ele, filterEnty.mode, documentType, RootAppConstants.FAX, attachmentFile, faxClientMessages, mailTxt, test_subj_prefix, subj + " : " + suppOrdInfoSubj,false,false,con)
            if (!faxMessages.isEmpty || faxMessages.size > 0)
              faxMessages.foreach(mesg => {
                scGlue.getSCHelperGlue.writeInMesgTable(RootAppConstants.MESSAGE_TYPE_FAX, mesg, RootAppConstants.PRIORITY_ERROR, null, con)
                mesg match {
                  case "noFaxNumberFound" =>{ messages.+=("FAX sending is faild for the supplier"+ ele.supName +"because FAX number is not found! ")
                                              messages.+=("FAX sending is faild for the supplier")
                                            }
                  case "noFaxDomainFound" =>{ messages.+=("FAX sending is faild for the supplier"+ele.supName+"because Fax Domain is not found! ")
                                              messages.+=("FAX sending is faild for the supplier")
                                            }
                  case _ => messages.+=(mesg)
                }
              })
            if (faxClientMessages.size > 0 && faxClientMessages.containsKey("fax_successfully_send")) {
              val faxMesg = faxClientMessages.get("fax_successfully_send").get.get("Name")+" with the address"+ faxClientMessages.get("fax_successfully_send").get.get("Email")+" was informed by fax with the subject "+ faxClientMessages.get("fax_successfully_send").get.get("Subject")
              scGlue.getSCHelperGlue.writeInMesgTable(RootAppConstants.MESSAGE_TYPE_FAX, faxMesg , RootAppConstants.PRIORITY_INFO, null, con)
              messages.+=(faxMesg)
             //HashMap("Name" -> toName, "Email" -> eMailAddress, "Subject" -> subject)
                  if (ele.ediExpSuccess) ele.ordSuccess_=(true)
            }
          }
          }

        }) // end of email/fax

      if (!selectedSupplierPDFList.isEmpty() &&  (filterEnty.isFromPreOrder || filterEnty.parentView.equals(RootAppConstants.FILE_UPLOAD_RUSH_ORDER) || filterEnty.parentView.equals(RootAppConstants.FILE_UPLOAD_STOC_ORDER)||filterEnty.parentView.equals(RootAppConstants.FILE_UPLOAD_DSD_ORDER))) {
        if(RootApp.isMultiplePDF){
              selectedSupplierPDFList.foreach { supNo => 
               val resultMesg = buildOrderDocument(documentType, ListBuffer(supNo),session) // returning pdf error messages and info message
           if (!resultMesg._1.isEmpty()) {
            messages.++=(resultMesg._1)
          } else {
            messages.+=(resultMesg._2)
                if (supNo.ediExpSuccess) supNo.ordSuccess_=(true)
          }
                }          
            }else{
              val resultMesg = buildOrderDocument(documentType, selectedSupplierPDFList,session) // returning pdf error messages and info message
            if (!resultMesg._1.isEmpty()) {
            messages.++=(resultMesg._1)
          } else {
            messages.+=(resultMesg._2)
           selectedSupplierPDFList.foreach(supEnty => {
                if (supEnty.ediExpSuccess) supEnty.ordSuccess_=(true)

              }) 
          }             
            }
        }
        val selSupp4Ordering = suppList.filter(supEnty => { (supEnty.isEmailCheck || supEnty.isFaxCheck || supEnty.isPdfCheck || supEnty.isEdiCheck) }).size
        // to set send order status to orders and to export orders to MDLS/Store/CB
    
      if( filterEnty.isFromPreOrder || filterEnty.parentView=="DSD_ORDER_NEW_VIEW" || filterEnty.parentView=="STOCK_ORDER_NEW" ||filterEnty.parentView=="FILE_UPLOAD_RUSH_ORDER" ||  filterEnty.parentView=="FILE_UPLOAD_STOC_ORDER" || filterEnty.parentView=="FILE_UPLOAD_DSD_ORDER") result= updateSendOrderStatusToSupp(suppList, messages, con)
        // Export Process For BBXD
        //merging the send order process and export process in Redesign of Supplier Assignment module
        (filterEnty.parentView == RootAppConstants.SUPPLIER_ASSIGNMENT_VIEW) match {
          case true => {
            val successOrderedSupp = suppList.filter(supEnty => { (supEnty.ediExpSuccess && supEnty.ordSuccess) || (supEnty.ediExpNotSuccessCounter > 2) }).size
            val orderIdList = crossDockOrdMap.map(ele=> (suppList.filter(sup=> sup.supNo==ele._1).head,ele._2.map(_.orderID).toList.distinct))
            if (selSupp4Ordering == successOrderedSupp) doExportForBBXD(messages, con,orderIdList)
            else scGlue.getBBXDRUSHGlue.deleteExportControl(filterEnty)
           
          }
          case _ => //do nothing
        }

        } else { messages.+=(isSAExpDone) }
      } else log.error("No communication mode selected for ordering the order" )
      con.commit()
      log.info("End: SCOpreationHandler Send Order Message to Suppliers" + getLogDuration(startTime))
    } catch {
      case sqlE: SQLException => {
        log.error("sendMailWithAttachment failed"  ,sqlE)
        result = -1
        con.rollback()
        if (filterEnty.parentView == RootAppConstants.SUPPLIER_ASSIGNMENT_VIEW) scGlue.getBBXDRUSHGlue.deleteExportControl(filterEnty)
        throw sqlE
      }
      case e: Exception => {
        log.error("sendMailWithAttachment failed" ,e)
        result = -1
        con.rollback()
        if (filterEnty.parentView == RootAppConstants.SUPPLIER_ASSIGNMENT_VIEW) scGlue.getBBXDRUSHGlue.deleteExportControl(filterEnty)
        throw e
      }
    } finally {
      if (con != null) con.close()
    }
    (result, messages)
  } // end of SendOrderMessageToSuppliers
    
    def checkSaExpDone = {
    var mesgKay = ""
    var isExpStaus = (false, false)
    if (filterEnty.parentView == RootAppConstants.SUPPLIER_ASSIGNMENT_VIEW) {
      if (filterEnty.saAssortExpStatus == 0) isExpStaus = scGlue.getBBXDRUSHGlue.checkExportControl(filterEnty, true)
      if ((isExpStaus._1 && isExpStaus._2) || filterEnty.saAssortExpStatus == 1) mesgKay = proLoader.getKeyVal("saexportrunning")
      else if (isExpStaus._1 || filterEnty.saAssortExpStatus == 2) mesgKay = proLoader.getKeyVal("saexportdone")
    }
    mesgKay
  }

  
/**  Build Order Document according to what type document*/

  private def buildOrderDocument(documentType: Int, scEntities: ListBuffer[SCEntity],session:RootSession): (ListBuffer[String], String) = {
    var rptMsg: String = ""
    var hdr: HeaderDataReflector = null
    var returnMessageList = ListBuffer[String]()
    var InfoMessageList = ""
    val supNo=if(RootApp.isMultiplePDF) "-"+scEntities.head.supNo else ""
    try {
      log.info("Start: ScOpreationHandler Build Order Document Type"); val startTime = getLogTime
      val rd = ReportDescription(session.userId)
      rd.onInitialize4Sc("r", RootAppConstants.REPORT_PDF,scEntities.head.supNo.toString)
      rd.mimeType_=(RootAppConstants.REPORT_PDF_MIMETYPE)
      rd.addProp("MESSAGES", returnMessageList)
      rd.addProp("TYPE", documentType)
     // rd.mainScreen_=(Some(ms))

      val creationDate = Calendar.getInstance()
      val timeStamp = "h" + creationDate.get(Calendar.HOUR_OF_DAY) + creationDate.get(Calendar.MINUTE) + creationDate.get(Calendar.SECOND)
      val reportFormatter = new SimpleDateFormat("ddMMyyyy")
      val scSelEnty = filterEnty
      val deliverDate = if(scSelEnty.deliveryDate!=null)reportFormatter.format(scSelEnty.deliveryDate) else new Date

      documentType match {
        case (RootAppConstants.BBXD_ORDER_DOCUMENT | RootAppConstants.BBXD_ORDER_NOTIFY_DOCUMENT) => {
          val projectName = removeSpeChar4ProName(proName)

          rd.reportName_=(documentType match {
            case RootAppConstants.BBXD_ORDER_DOCUMENT => "BBXD-Order-" + projectName + "-FO-" + deliverDate + "-" + scSelEnty.cutoffTime + "-" + timeStamp +supNo + ".pdf"
            case RootAppConstants.BBXD_ORDER_NOTIFY_DOCUMENT => "BBXD-Order-" + projectName + "-NS-" + deliverDate + "-" + scSelEnty.cutoffTime + "-" + timeStamp +supNo + ".pdf"
          })
          rd.downloadName_=(rd.reportName)

          rd.addProp("SUPPLIERS", scEntities)
          rd.addProp("PARAMETERVO", scSelEnty)

        }
        case (RootAppConstants.PRE_ORDER_DOCUMENT | RootAppConstants.PRE_ORDER_NOTIFY_DOCUMENT | RootAppConstants.PRE_ORDER_NOTIFY_DOCUMENT_OM) => {
          val entity = scEntities.headOption

          entity match {
            case Some(x) => {
              val deliveryDays = new StringBuffer()
              val deliveryDaysHashSet = HashSet[String]()
              preOrdList.foreach(ele => {
                deliveryDaysHashSet.add(reportFormatter.format(ele.plannedDeliveryDate)) //PlannedDeliveryDate
              })
              val itr = deliveryDaysHashSet.iterator()
              while (itr.hasNext()) {
                deliveryDays.append(itr.next())
                deliveryDays.append("-")
              }
              rd.reportName_=(documentType match {
                case RootAppConstants.PRE_ORDER_DOCUMENT => "Stock-Order-" + entity.get.supNo + "-" + deliveryDays + "-" + timeStamp +supNo + ".pdf"
                case RootAppConstants.PRE_ORDER_NOTIFY_DOCUMENT => "Stock-Order-" + entity.get.supNo + "-NS-" + deliveryDays + "-" + timeStamp +supNo + ".pdf"
              })
              rd.downloadName_=(rd.reportName)
              rd.addProp("SUPPLIERS", scEntities)
              rd.addProp("PARAMETERVO", scSelEnty)
            }
            case _ => log.error("No supplier found in Stock order -Supplier communication process")

          }
        }
        case (RootAppConstants.DSD_ORDER_DOCUMENT | RootAppConstants.DSD_ORDER_NOTIFY_DOCUMENT) => {
          val entity = scEntities.headOption
          entity match {
            case Some(x) => {
              val store = scSelEnty.sid.toString()

              rd.reportName_=(documentType match {
                case RootAppConstants.DSD_ORDER_DOCUMENT => "DSD-Order-" + entity.get.supNo + "-" + store + "-" + deliverDate + "-" + timeStamp +supNo + ".pdf"
                case RootAppConstants.DSD_ORDER_NOTIFY_DOCUMENT => "DSD-Order-" + entity.get.supNo + "-" + store + "-NS-" + deliverDate + "-" + timeStamp +supNo + ".pdf"
              })
              rd.downloadName_=(rd.reportName)
              rd.addProp("SUPPLIERS", entity.get)
              rd.addProp("PARAMETERVO", scSelEnty)
            }
            case _ => log.error("No supplier found in DSD -Supplier communication process")
          }
        }
        case RootAppConstants.BBXD_ORDER_UPDATE_DOCUMENT => {
          scSelEnty.isResendOnly match {
            case true => rd.reportName_=("Order_Resend_BBXD" + "-" + timeStamp +supNo + ".pdf")
            case false => rd.reportName_=("Price_Quantity_DeliveryDate-Update_BBXD" + "-" + timeStamp +supNo + ".pdf")
          }

          rd.downloadName_=(rd.reportName)
          rd.addProp("SUPPLIERS", scEntities)
          rd.addProp("PARAMETERVO", scSelEnty)
        }
        case RootAppConstants.RUSH_ORDER_UPDATE_DOCUMENT => {
          scSelEnty.isResendOnly match {
            case true => rd.reportName_=("Order_Resend_RUSH" + "-" + timeStamp +supNo + ".pdf")
            case false => rd.reportName_=("Price_Quantity_DeliveryDate-Update_RUSH" + "-" + timeStamp +supNo + ".pdf")
          }
          rd.downloadName_=(rd.reportName)
          rd.addProp("SUPPLIERS", scEntities)
          rd.addProp("PARAMETERVO", scSelEnty)
        }
        case RootAppConstants.PRE_ORDER_UPDATE_DOCUMENT => {
          val stockOrdEntites = ListBuffer[OrderEntity]()
          stockOrdMap.foreach(ele => stockOrdEntites.++=(ele._2))
          val orderDay = if (stockOrdEntites.size > 0) stockOrdEntites.groupBy(_.orderDate).keySet.min else DateUtil.today

          scSelEnty.isResendOnly match {
            case true => rd.reportName_=("Order_Resend_Stockorder" + "-" + reportFormatter.format(orderDay) + "-" + timeStamp +supNo + ".pdf")
            case false => rd.reportName_=("Updated_Stockorder" + "-" + reportFormatter.format(orderDay) + "-" + timeStamp +supNo + ".pdf")
          }
          rd.downloadName_=(rd.reportName)
          rd.addProp("SUPPLIERS", scEntities)
          rd.addProp("PARAMETERVO", scSelEnty)
        }
        case (RootAppConstants.RUSH_ORDER_DOCUMENT | RootAppConstants.RUSH_ORDER_NOTIFY_DOCUMENT) => {
          documentType match {
            case RootAppConstants.RUSH_ORDER_DOCUMENT => rd.reportName_=("RUSH-Order-FO-" + timeStamp +supNo + ".pdf")
            case RootAppConstants.RUSH_ORDER_NOTIFY_DOCUMENT => rd.reportName_=("RUSH-Order-NS-" + timeStamp +supNo + ".pdf")
          }
          rd.downloadName_=(rd.reportName)
          rd.addProp("SUPPLIERS", scEntities)
          rd.addProp("PARAMETERVO", scSelEnty)
          
        }
      }
      rd.parentView_=(RootAppConstants.FILEUPLOAD_SCREEN_VIEW)
      rd.addProp("FILEUPLOADEXPORT", this)
      InfoMessageList = session.reportProxy.addReportDescriptionForFileUpload(rd)
      log.info("End:  ScOpreationHandler Build Order Document Type" + getLogDuration(startTime))
    } catch {
      case e: Exception => {
        log.error("buildOrderDocument() has failed")
        returnMessageList.add(proLoader.getKeyVal("error_exporting_data") + ": " + e.printStackTrace())
        throw e
      }
    }
    (returnMessageList, InfoMessageList)
  }

  

  def updateSendOrderStatusToSupp(suppList: ListBuffer[SCEntity], messages: ListBuffer[String], con: Connection): Int = {
    //Bestell-Status setzen
    var orderOpen = false
    var result = 0
    try {
      log.info("Start: SCOpreationHandlers Update Send Order Status to Suppliers"); val startTime = getLogTime
      suppList.foreach(supEnty => {
        if (supEnty.isEmailCheck || supEnty.isFaxCheck || supEnty.isPdfCheck || supEnty.isEdiCheck || supEnty.isVTOCheck) {
          if (((supEnty.ediExpSuccess && supEnty.ordSuccess) || (supEnty.ediExpNotSuccessCounter > 2)) && ((supEnty.vtoExpSuccess && supEnty.ordSuccess) || (supEnty.vtoExpNotSuccessCounter > 2))) {
            filterEnty.parentView match {
              case RootAppConstants.SUPPLIER_ASSIGNMENT_VIEW => {
              }
              case RootAppConstants.ORDER_MAINTENANCE => {
                if(filterEnty.isFromPreOrder && !filterEnty.isBBXDDSDSupplier==true )
                {
               try {
                  
                  val orderNrList = crossDockOrdMap.get(supEnty.supNo) match {
                    case Some(x) => x.map(_.orderID).distinct
                    case _ => ListBuffer[Long]()
                  }
                   scGlue.getBBXDRUSHGlue.setOMRushOrderStatusForSupplierNo(supEnty, RootAppConstants.STATUS_ORDER_EXP, RootAppConstants.STATUS_ORDER_NEW, supEnty.isPaxdSupplier, RootAppConstants.ORDER_TYPE_RUSH_ORDER, con, orderNrList)
                } catch {
                  case e: Exception => {
                    result = -1
                    messages.+=("Export to Store and MDLS failed! Technical message: "+e.toString)
                    log.error("setOMOrderStatusForSupplierNumber process failed")
                    throw e
                  }

                }
                //Export 105 (MDLS)
                //create export control set(s)
                try {
                  val result = if(!supEnty.isVTOService)scGlue.getBBXDRUSHGlue.doRUSHExport(con) else null
                  if (result == null) {
                    log.debug("   PRE RUSU Orders Exported successfully ")
                    messages.+=(  "Export to MDLS/MMS DC successfully processed ")
                  }
                } catch {
                  case e: Exception => {
                    messages.+=("Export to MDLS failed! Technical message: "+ e.toString)
                    log.error("PRE BBSUOrders export process failed")
                    result = -1
                    throw e
                  }

                }
                  //Export 153 (TD/Store) done after export to MDLS is complete
                  //create export control set(s)
                  var orderIds = new StringBuffer()
                  crossDockOrdMap.get(supEnty.supNo).get.foreach(ordEnty => {
                    orderIds.append(ordEnty.orderNumber)
                    orderIds.append(",")
                  })
                  orderIds = orderIds.deleteCharAt(orderIds.length() - 1)
                  val suppDcListforOrders = getSuppDcForOrders(orderIds.toString(), supEnty.supNo)
                  suppDcListforOrders.foreach(ele => {
      
           try {
                  
                  
                  if(!supEnty.isVTOService)scGlue.getBBXDRUSHGlue.updateOrderpoolRUSH(filterEnty.puar, filterEnty.slHierNo, filterEnty.ordDate, filterEnty.deliveryDate, ele._1, ele._2, con)
                  messages.+=("Export to Store successfully processed")
                } catch {
                  case e: Exception => {
                    result = -1
                    messages.+=("Export to Store failed! Technical message: "+ e.toString)
                    log.error("updateOrderpoolRUSH process failed")
                    throw e
                  }

                }
                })  
              }
			  else if (filterEnty.isFromPreOrder && filterEnty.isBBXDDSDSupplier == true) {
                  val orderIdList = crossDockOrdMap.map(ele => (suppList.filter(sup => sup.supNo == ele._1).head, ele._2.map(_.orderID).toList.distinct))
                  doExportForBBXD(messages, con, orderIdList)

                }
              }
              
              case ( RootAppConstants.FILE_UPLOAD_RUSH_ORDER) => {
                try {
                  
                  val orderNrList = crossDockOrdMap.get(supEnty.supNo) match {
                    case Some(x) => x.map(_.orderID).distinct
                    case _ => ListBuffer[Long]()
                  }
                   scGlue.getBBXDRUSHGlue.setOMRushOrderStatusForSupplierNo(supEnty, RootAppConstants.STATUS_ORDER_EXP, RootAppConstants.STATUS_ORDER_NEW, supEnty.isPaxdSupplier, RootAppConstants.ORDER_TYPE_RUSH_ORDER, con, orderNrList)
                } catch {
                  case e: Exception => {
                    result = -1
                    messages.+=("Export to Store and MDLS failed! Technical message: "+e.toString)
                    log.error("setOMOrderStatusForSupplierNumber process failed")
                    throw e
                  }

                }
                //Export 105 (MDLS)
                //create export control set(s)
                try {
                  //scGlue.getBBXDRUSHGlue.exportRUSHOrders(filterEnty.puar, filterEnty.slHierNo, filterEnty.ordDate, filterEnty.deliveryDate, supEnty.supNo, filterEnty.dcNo, con)
                   val result = if(!supEnty.isVTOService)scGlue.getBBXDRUSHGlue.doRUSHExport(con) else null
                  if (result == null) {
                    log.debug(" OMSDCUDGlue() => RUSH Orders Exported successfully ")
                    messages.+=(  "Export to MDLS/MMS DC successfully processed ")
                  }
                } catch {
                  case e: Exception => {
                    messages.+=("Export to MDLS failed! Technical message: "+ e.toString)
                    log.error("exportRUSHOrders process failed")
                    result = -1
                    throw e
                  }

                }
                //Export 153 (TD/Store) done after export to MDLS is complete
                //create export control set(s)
                
    val suppDcListforOrders= getSuppDcForOrders(filterEnty.ordNoInCondition,supEnty.supNo)   
    suppDcListforOrders.foreach(ele=>{
      
           try {
                  
                  
                 if(!supEnty.isVTOService) scGlue.getBBXDRUSHGlue.updateOrderpoolRUSH(filterEnty.puar, filterEnty.slHierNo, filterEnty.ordDate, filterEnty.deliveryDate, ele._1, ele._2, con)
                  messages.+=("Export to Store successfully processed")
                } catch {
                  case e: Exception => {
                    result = -1
                    messages.+=("Export to Store failed! Technical message: "+ e.toString)
                    log.error("updateOrderpoolRUSH process failed")
                    throw e
                  }

                }
                })

              }
             case RootAppConstants.DSD_ORDER_VIEW | RootAppConstants.FILE_UPLOAD_DSD_ORDER=> {
                try {
                  if(!supEnty.isVTOService) scGlue.getDSDGlue.exportDsdOrder(filterEnty.ordNoInCondition.toLong, con)
                  messages.+=("The DSD export was successful")
                } catch {
                  case e: Exception => {
                    messages.+=("The DSD export was not successful"+ e.toString)
                    log.error("exportDsdOrder process failed")
                    result = -1
                    throw e
                  }
                }
                try {
                  scGlue.DSDGlue.updateDSDOrderStatus(filterEnty.ordNoInCondition.toLong, RootAppConstants.STATUS_DSD_ORDER_EXPORTED, con,supEnty.isVTOService)
                  messages.+=("Export to Store successfully processed")
                } catch {
                  case e: Exception => {
                    messages.+=("Export to Store not successfully processed " + e.getMessage())
                    log.error("updateDSDOrderStatus process failed",e)
                    result = -1
                    throw e
                  }
                }
              }
              
              case RootAppConstants.DSD_ORDER_NEW_VIEW => {
                 val ordList=dsdOrderArticleMap.get(supEnty.supNo.toString() + filterEnty.storeHierNo + DateUtil.formatDateRev(filterEnty.deliveryDate)).get
               
                try {
                   if(!supEnty.isVTOService)  scGlue.getDSDGlue.exportDsdOrder( ordList(0).orderNumber.toString().toLong, con)
                 messages.+=("The DSD export was successful")
                } catch {
                  case e: Exception => {
                    messages.+=("The DSD export was not successful Cause"+ e.toString)
                    log.error("exportDsdOrder process failed")
                    result = -1
                    throw e
                  }
                }
                try {
                  scGlue.DSDGlue.updateDSDOrderStatus(ordList(0).orderNumber.toString().toLong, RootAppConstants.STATUS_DSD_ORDER_EXPORTED, con,supEnty.isVTOService)
                 messages.+=("Export to Store successfully processed")
                } catch {
                  case e: Exception => {
                    messages.+=("common error: " + e.getMessage())
                    log.error("updateDSDOrderStatus process failed",e)
                    result = -1
                    throw e
                  }
                }
              }
             case (RootAppConstants.PRE_ORDER_VIEW | RootAppConstants.OM_ORDER_VIEW_PREORDER | RootAppConstants.STOCK_ORDER_NEW | RootAppConstants.STOCK_ASSIGNMENT_REDIRECT | RootAppConstants.FILE_UPLOAD_STOC_ORDER) => {
                preOrdList.foreach(preOrd => {
                  if (supEnty.supNo == preOrd.supplierNumber) {
                    try {
                      if(!supEnty.isVTOService){
                      scGlue.PreOrdGlue.exportPreOrders(preOrd.preOrderNumber.intValue(), con)
                      preOrd.orderDate_=(DateUtil.getCutOffDate)
                      preOrd.orderStatus_=(RootAppConstants.STATUS_PRE_ORDER_EXPORTED)
                      }
                      else preOrd.setIsVTOService(true) 
                    } catch {
                      case e: Exception => {
                       
                     messages.+=(proLoader.getKeyVal("export_FileUpd_Stoc_failed")+ e.toString)
                        
                        log.error("exportPreOrders process failed")
                        result = -1
                        throw e
                      }
                    }

                  }
                  if (filterEnty.parentView == RootAppConstants.PRE_ORDER_VIEW) {
                    scGlue.getSCHelperGlue.writeInMesgTable("STOCK_ORDERING", "stock order ordered by stock order screen: " + preOrd.preOrderNumber, RootAppConstants.PRIORITY_INFO, "", con)

                  } else if (filterEnty.parentView == RootAppConstants.OM_ORDER_VIEW_PREORDER) {
                    scGlue.getSCHelperGlue.writeInMesgTable("STOCK_ORDERING", "stock order ordered by OM order screen: " + preOrd.preOrderNumber, RootAppConstants.PRIORITY_INFO, "", con)
                  }
                  else if (filterEnty.parentView == RootAppConstants.FILE_UPLOAD_STOC_ORDER) {
                    scGlue.getSCHelperGlue.writeInMesgTable("STOCK_ORDERING", "stock order ordered by File upload screen: " + preOrd.preOrderNumber, RootAppConstants.PRIORITY_INFO, "", con)
                  }
                })
                scGlue.getPreOrdGlue.doSync(preOrdList.filter(_.supplierNumber == supEnty.supNo), con)
                messages.+=(proLoader.getKeyVal("export_FileUpd_Stoc_done"))
              } 
            }
            supEnty.isEdiCheck_=(false); supEnty.isPdfCheck = (false); supEnty.isEmailCheck = (false); supEnty.isFaxCheck = (false)
            supEnty.ordSuccess = (true)
            log.info("Send Order process for Supplier " + supEnty.supNo + " is done successfully")
          } else {
            orderOpen = true
            log.info("Send Order process for Supplier " + supEnty.supNo + " is failed")
          }
        } else if (!supEnty.ordSuccess) {
          orderOpen = true
        }

      })
      // Neet to check
      //if (!orderOpen) ms.scPanel.orderedStatus = true
      log.info("End: SCOpreationHandlers Update Send Order Status to Suppliers" + getLogDuration(startTime))
    } catch {
      case sqlE: SQLException => {
        log.error("updateSendOrderStatusToSupp failed:"  ,sqlE)
        result = -1
        throw sqlE
      }
      case e: Exception => {
        log.error("updateSendOrderStatusToSupp failed" ,e)
        result = -1
        throw e
      }
    }
    result
  }

  /** Export operation  for BBXD*/
  def doExportForBBXD(messages: ListBuffer[String], con: Connection, orderIdList:HashMap[SCEntity, List[Long]]): Int = {
    var result = 0
    try {
     
      val res = scGlue.getBBXDRUSHGlue.doExport1(con,orderIdList)
      if (!res._2) messages.+=("Export to logistic system is hold back, please execute the export in Assortment Overview!!!") else if(!filterEnty.isBBXDDSDSupplier==true) messages.+=( "Export to MDLS/MMS DC successfully processed.")
      messages.+=("Export to Store successfully processed")
    } catch {
      case e: Exception => {
        result = -1
        log.error("doExportForBBXD process failed",e)//Export to ${to} failed! Technical message: ${error}
        messages.+=("Export to MDLS failed! Technical message: "+ e.toString)
        messages.+=("Export to store failed! Technical message: "+ e.toString)
        throw e
      }
    }
    result
  }

  /** To find document type of operation*/

  def getOrdAndDocTypes(parentView: String, mode: String) = {
    parentView match {
      case RootAppConstants.SUPPLIER_ASSIGNMENT_VIEW => {
        mode match {
          case RootAppConstants.NOTIFY_MODE => RootAppConstants.BBXD_ORDER_NOTIFY_DOCUMENT
          case RootAppConstants.SEND_ORDER_MODE => RootAppConstants.BBXD_ORDER_DOCUMENT
          case _ => log.debug("Cannot trace modet"); 0
        }
      }
      case (RootAppConstants.PRE_ORDER_VIEW | RootAppConstants.OM_ORDER_VIEW_PREORDER | RootAppConstants.STOCK_ORDER_NEW) => {
        mode match {
          case RootAppConstants.NOTIFY_MODE => RootAppConstants.PRE_ORDER_NOTIFY_DOCUMENT
          case RootAppConstants.SEND_ORDER_MODE => RootAppConstants.PRE_ORDER_DOCUMENT
          case _ => log.debug("Cannot trace modet"); 0
        }
      }
      case RootAppConstants.DSD_ORDER_VIEW => {
        mode match {
          case RootAppConstants.NOTIFY_MODE => RootAppConstants.DSD_ORDER_NOTIFY_DOCUMENT
          case RootAppConstants.SEND_ORDER_MODE => RootAppConstants.DSD_ORDER_DOCUMENT
          case _ => log.debug("Cannot trace modet"); 0
        }
      }
          
      case RootAppConstants.DSD_ORDER_NEW_VIEW | RootAppConstants.FILE_UPLOAD_DSD_ORDER => {
        mode match {
          case RootAppConstants.NOTIFY_MODE => RootAppConstants.DSD_ORDER_NOTIFY_DOCUMENT
          case RootAppConstants.SEND_ORDER_MODE => RootAppConstants.DSD_ORDER_DOCUMENT
          case _ => log.debug("Cannot trace modet"); 0
        }
      }
      case (RootAppConstants.OM_ORDER_VIEW_RUSH | RootAppConstants.ORDER_MAINTENANCE) => {
        mode match {
          case RootAppConstants.NOTIFY_MODE => RootAppConstants.RUSH_ORDER_NOTIFY_DOCUMENT
          case RootAppConstants.SEND_ORDER_MODE => RootAppConstants.RUSH_ORDER_DOCUMENT
          case _ => log.debug("Cannot trace modet"); 0
        }

      }
     
       case (RootAppConstants.FILE_UPLOAD_RUSH_ORDER) => {
        mode match {
          case RootAppConstants.NOTIFY_MODE => RootAppConstants.RUSH_ORDER_NOTIFY_DOCUMENT
          case RootAppConstants.SEND_ORDER_MODE => RootAppConstants.RUSH_ORDER_DOCUMENT
          case _ => log.debug("Cannot trace modet"); 0
        }

      }
       case (RootAppConstants.FILE_UPLOAD_STOC_ORDER) => {
        mode match {
          case RootAppConstants.NOTIFY_MODE => RootAppConstants.PRE_ORDER_NOTIFY_DOCUMENT
          case RootAppConstants.SEND_ORDER_MODE => RootAppConstants.PRE_ORDER_DOCUMENT
          case _ => log.debug("Cannot trace modet"); 0
        }
      }
            
      case _ => log.debug("Cannot trace parent"); 0
    }
  }

  /** To prepare order articles for map*/

  def prepareOrdArticleMap(suppList: ListBuffer[SCEntity], documentType: Int, con: Connection, ordType:String =null) = {
    val country = RootApp.getDBLocale4Number.getCountry()
    crossDockOrdMap.clear
     var supplierNumbers = new StringBuffer("0,")
     suppList.foreach(ele=>{
        supplierNumbers.append(ele.supNo)
        supplierNumbers.append(",")
       })
    supplierNumbers= supplierNumbers.deleteCharAt(supplierNumbers.length()-1)
    val selectedSupplierPDFList = ListBuffer[SCEntity]()
    val selectedSupplierEDIList = ListBuffer[SCEntity]()

    filterEnty.parentView match {
      case (RootAppConstants.PRE_ORDER_VIEW | RootAppConstants.OM_ORDER_VIEW_PREORDER |     
        RootAppConstants.STOCK_ORDER_NEW | RootAppConstants.FILE_UPLOAD_STOC_ORDER) => { preOrdList.clear; preOrdList.++=(scGlue.PreOrdGlue.getPreOrderArticles(filterEnty.ordNoInCondition, con,ordType)) }
      case RootAppConstants.DSD_ORDER_VIEW | RootAppConstants.FILE_UPLOAD_DSD_ORDER=> {
        val dsdOrdList = ListBuffer[OrderArticleEntity](); dsdOrderArticleMap.clear
        dsdOrdList.++=(scGlue.DSDGlue.getDsdOrderArticles(filterEnty.ordNoInCondition, con))
        val key = filterEnty.supNo.toString + filterEnty.sid + filterEnty.deliveryDate
        if (dsdOrderArticleMap.contains(key)) dsdOrderArticleMap.remove(key)
        dsdOrderArticleMap.+=(key -> dsdOrdList)
      }
       case RootAppConstants.DSD_ORDER_NEW_VIEW => {
        val dsdOrdList = ListBuffer[OrderArticleEntity](); dsdOrderArticleMap.clear
        dsdOrdList.++=(scGlue.DSDGlue.getDsdOrderArticlesForNewType(supplierNumbers,filterEnty.projectID.toString(),filterEnty.deliveryDate,filterEnty.storeHierNo, filterEnty.cutoffTime, con))
    
          /*val key = filterEnty.supNo.toString + filterEnty.sid + filterEnty.deliveryDate
          if (dsdOrderArticleMap.contains(key)) dsdOrderArticleMap.remove(key)
          dsdOrderArticleMap.+=(key -> dsdOrdList)*/
         
      dsdOrderArticleMap.clear()
       dsdOrderArticleMap=dsdOrdList.groupBy { ele =>
         ((ele.supplierNumber.toString()+ele.storeNumber.toString()+DateUtil.formatDateRev(ele.deliveryDate))) }
        
      }
      
      case _ => log.debug("remainig views will handel below")
    }

    suppList.foreach(ele => {
      val ordArticles = ListBuffer[OrderArticleEntity]()
       if (ele.isPdfCheck) selectedSupplierPDFList.+=(ele)
      if (filterEnty.mode == RootAppConstants.SEND_ORDER_MODE && ele.isEdiCheck) selectedSupplierEDIList.+=(ele)
      if ((documentType == RootAppConstants.RUSH_ORDER_DOCUMENT) || (documentType == RootAppConstants.RUSH_ORDER_NOTIFY_DOCUMENT) || (documentType == RootAppConstants.BBXD_ORDER_NOTIFY_DOCUMENT) || documentType == RootAppConstants.BBXD_ORDER_DOCUMENT) {
        if ((ele.isEmailCheck || ele.isFaxCheck || ele.isPdfCheck || ele.isEdiCheck) && !ele.frmEmailLOV) {
          val orderType = documentType match {
            case (RootAppConstants.BBXD_ORDER_NOTIFY_DOCUMENT | RootAppConstants.BBXD_ORDER_DOCUMENT) => RootAppConstants.ORDER_TYPE_BBXD_ORDER
            case (RootAppConstants.RUSH_ORDER_NOTIFY_DOCUMENT | RootAppConstants.RUSH_ORDER_DOCUMENT) => RootAppConstants.ORDER_TYPE_RUSH_ORDER
            case _ => 0
          }
          ordArticles.++=(ele.isPaxdSupplier||filterEnty.isBBXDDSDSupplier match {
            case true => scGlue.getBBXDRUSHGlue.getBBXDRUSHOrdDataForSelPAXDSuplr(orderType, ele.supNo, filterEnty.projectID, filterEnty.ordDate,
              filterEnty.deliveryDate, filterEnty.cutoffTime, filterEnty.slHierNo, country, filterEnty.puar, filterEnty.dcNo, con)
            case false => scGlue.getBBXDRUSHGlue.getBBXDRUSHOrdDataForSelSuplr(orderType, ele.supNo, filterEnty.projectID, filterEnty.ordDate,
             
             
              filterEnty.deliveryDate, filterEnty.cutoffTime, filterEnty.slHierNo, country, filterEnty.puar, filterEnty.dcNo, filterEnty.ordNoInCondition, con)
          })

          if (crossDockOrdMap.contains(ele.supNo)) crossDockOrdMap.remove(ele.supNo)
          crossDockOrdMap.+=(ele.supNo -> ordArticles)
        }
      }
    })
    (selectedSupplierPDFList, selectedSupplierEDIList)
  }

  /** Find ordering communication way*/

  def UpdateOrderStatus(supList: ListBuffer[SCEntity], con: Connection) {
    var orderWay = JBigInteger.valueOf(0)
    try {
      log.info("Start:SCOpreationHandlers Update Order Status to Communication way"); val startTime = getLogTime
      supList.foreach(scEnty => {
        if (scEnty.isFaxCheck || scEnty.isEmailCheck || scEnty.isPdfCheck) {
          filterEnty.parentView match {
            case RootAppConstants.SUPPLIER_ASSIGNMENT_VIEW => {
              /*orderWay = seletedOrdWay(scEnty)
              if (scEnty.isPaxdSupplier||filterEnty.isBBXDDSDSupplier) {
                scGlue.getBBXDRUSHGlue.setOrderStatusForSupplierNumber(scEnty, RootAppConstants.STATUS_ORDER_NOTIFIED, RootAppConstants.STATUS_ORDER_NEW, true, con)
              } else {
                scGlue.getBBXDRUSHGlue.setOrderStatusForSupplierNumber(scEnty, RootAppConstants.STATUS_ORDER_NOTIFIED, RootAppConstants.STATUS_ORDER_NEW, false, con)
              }*/
        //nothing to do
              }

            case (RootAppConstants.OM_ORDER_VIEW_RUSH | RootAppConstants.ORDER_MAINTENANCE) => {
              orderWay = seletedOrdWay(scEnty);
               val orderNrList = crossDockOrdMap.get(scEnty.supNo) match {
                    case Some(x) => x.map(_.orderID).distinct
                    case _ => ListBuffer[Long]()
                  }
              
              if (scEnty.isPaxdSupplier) {
               
                scGlue.getBBXDRUSHGlue.setOMRushOrderStatusForSupplierNo(scEnty, RootAppConstants.STATUS_ORDER_NOTIFIED, RootAppConstants.STATUS_ORDER_NEW, true, RootAppConstants.ORDER_TYPE_RUSH_ORDER, con,orderNrList)
              } else {
              
                scGlue.getBBXDRUSHGlue.setOMRushOrderStatusForSupplierNo(scEnty, RootAppConstants.STATUS_ORDER_NOTIFIED, RootAppConstants.STATUS_ORDER_NEW, false, RootAppConstants.ORDER_TYPE_RUSH_ORDER, con,orderNrList)
              }
            }
            case (RootAppConstants.PRE_ORDER_VIEW | RootAppConstants.OM_ORDER_VIEW_PREORDER) => { orderWay = seletedOrdWay(scEnty) } 

          
          
            case RootAppConstants.DSD_ORDER_VIEW | RootAppConstants.FILE_UPLOAD_DSD_ORDER => { orderWay = seletedOrdWay(scEnty); scGlue.DSDGlue.updateDSDOrderStatus(filterEnty.ordNoInCondition.toLong, RootAppConstants.STATUS_ORDER_NOTIFIED, con) }
            case _ => log.debug("prent view not found.")

          }
        }
      })
      log.info("End: SCOpreationHandlers Update Order Status to Communication way" + getLogDuration(startTime))
    } catch {
      case sqlE: SQLException => {
        log.error("UpdateOrderStatus() SQL operation is failed")
        throw sqlE
      }
      case e: Throwable => {
        log.error("UpdateOrderStatus() operation is failed")
        throw e
      }
    }

  } // end of UpdateOrderStatus

  /** This call to find order way of ordering*/

  def seletedOrdWay(entity: SCEntity) = {
    var orderWay = JBigInteger.ZERO
    if (entity.isFaxCheck) orderWay = JBigInteger.valueOf(RootAppConstants.STATUS_ORDER_ORDERED_BY_FAX)
    else if (entity.isEmailCheck) orderWay = JBigInteger.valueOf(RootAppConstants.STATUS_ORDER_ORDERED_BY_EMAIL)
    else if (entity.isPdfCheck) orderWay = JBigInteger.valueOf(RootAppConstants.STATUS_ORDER_ORDERED_BY_PDF)
    orderWay
  }

  /** This call is to check atleast one communication channel selected or not*/

  def checkCommChanelSel(entites: ListBuffer[SCEntity]) = {
    var isOrderWaySel = false
    entites.foreach(enty => {
      if (!isOrderWaySel) {
        if (enty.isEmailCheck) isOrderWaySel = true
        else if (enty.isFaxCheck) isOrderWaySel = true
        else if (enty.isPdfCheck) isOrderWaySel = true
        else if (filterEnty.mode == RootAppConstants.SEND_ORDER_MODE && enty.isEdiCheck) isOrderWaySel = true
      }
    })

    isOrderWaySel
  }

 

  /**  Build Document for As ByteArray according to what type document*/

  private def buildOrderDocumentAsByteArray(scEnty: SCEntity, documentType: Int, scSelFilEnty: SCFilterEntity, con: Connection): Array[Byte] = {

    var output: Array[Byte] = null
    try {
      log.info("Start: ScOpreationHandler  Build Document for As ByteArray according to what type document"); val startTime = getLogTime

      val bos = new ByteArrayOutputStream()
      val supplierCurrencyInfo = SCCommonUtil.findCurrencyInformation(scEnty.supNo, con)

      //val actualParamConfig = SCCommonUtil.getSteeringAndOrdRptsParams(con)
      val country = SCCommonUtil.findCountry(con)
      val companyAddressData = SCCommonUtil.findCompanyInfo(con)

      val returnMessageList = ListBuffer[String]()
      val selectedSuppliers = ListBuffer[SCEntity]()

      if (documentType != 0) {
        documentType match {
          case (RootAppConstants.BBXD_ORDER_DOCUMENT | RootAppConstants.RUSH_ORDER_DOCUMENT) => {
            selectedSuppliers.clear()
            selectedSuppliers.+=(scEnty)
            buildBBXDRUSHOrderNotifyUpdateDocument(documentType, selectedSuppliers, bos, scSelFilEnty, ReportType.PDF, country, companyAddressData, actualParamConfig, con, returnMessageList)
            output = new Array[Byte](bos.size())
            output = bos.toByteArray()
            bos.close()
          }
          case RootAppConstants.PRE_ORDER_DOCUMENT => {
            selectedSuppliers.clear()
            selectedSuppliers.+=(scEnty)

            scSelFilEnty.parentView match {
              case RootAppConstants.OM_ORDER_VIEW_PREORDER =>
                buildStockOrderNotifyUpdateDocument(documentType, selectedSuppliers, bos, scSelFilEnty, true, ReportType.PDF, country, companyAddressData, actualParamConfig, con, null)
              case _ =>
                buildStockOrderNotifyUpdateDocument(documentType, selectedSuppliers, bos, scSelFilEnty, false, ReportType.PDF, country, companyAddressData, actualParamConfig, con, null)
            }
            output = new Array[Byte](bos.size())
            output = bos.toByteArray()
            bos.close()
          }
          case RootAppConstants.DSD_ORDER_DOCUMENT => {
            buildDSDOrderNotifyDocument(documentType, scEnty, bos, scSelFilEnty, ReportType.PDF, country, companyAddressData, actualParamConfig, con, null)
            output = new Array[Byte](bos.size())
            output = bos.toByteArray()
            bos.close()
          }
          case (RootAppConstants.BBXD_ORDER_NOTIFY_DOCUMENT | RootAppConstants.RUSH_ORDER_NOTIFY_DOCUMENT) => {
            selectedSuppliers.clear()
            selectedSuppliers.+=(scEnty)
            buildBBXDRUSHOrderNotifyUpdateDocument(documentType, selectedSuppliers, bos, scSelFilEnty, ReportType.XLS, country, companyAddressData, actualParamConfig, con, null)
            output = new Array[Byte](bos.size())
            output = bos.toByteArray()
            bos.close()
          }
          case RootAppConstants.PRE_ORDER_NOTIFY_DOCUMENT => {
            selectedSuppliers.clear()
            selectedSuppliers.+=(scEnty)
            buildStockOrderNotifyUpdateDocument(documentType, selectedSuppliers, bos, scSelFilEnty, false, ReportType.XLS, country, companyAddressData, actualParamConfig, con, null)
            output = new Array[Byte](bos.size())
            output = bos.toByteArray()
            bos.close()
          }
          case RootAppConstants.PRE_ORDER_NOTIFY_DOCUMENT_OM => {
            selectedSuppliers.clear()
            selectedSuppliers.+=(scEnty)
            buildStockOrderNotifyUpdateDocument(documentType, selectedSuppliers, bos, scSelFilEnty, true, ReportType.XLS, country, companyAddressData, actualParamConfig, con, null)
            output = new Array[Byte](bos.size())
            output = bos.toByteArray()
            bos.close()
          }
          case RootAppConstants.DSD_ORDER_NOTIFY_DOCUMENT => {
            selectedSuppliers.clear()
            selectedSuppliers.+=(scEnty)
            buildDSDOrderNotifyDocument(documentType, scEnty, bos, scSelFilEnty, ReportType.XLS, country, companyAddressData, actualParamConfig, con, null)

            output = new Array[Byte](bos.size())
            output = bos.toByteArray()
            bos.close()
          }
          case (RootAppConstants.BBXD_ORDER_UPDATE_DOCUMENT | RootAppConstants.RUSH_ORDER_UPDATE_DOCUMENT) => {
            selectedSuppliers.clear()
            selectedSuppliers.+=(scEnty)
            if (!scEnty.frmEmailLOV) {
              buildBBXDRUSHOrderNotifyUpdateDocument(documentType, selectedSuppliers, bos, scSelFilEnty, ReportType.PDF, country, companyAddressData, actualParamConfig, con, null)
              output = new Array[Byte](bos.size())
              output = bos.toByteArray()
              bos.close()
            } else if (scEnty.frmEmailLOV && scSelFilEnty != null) {
              var orderType: Integer = null
              var typeOfOrd: String = null
              documentType match {
                case RootAppConstants.BBXD_ORDER_UPDATE_DOCUMENT => {
                  orderType = RootAppConstants.ORDER_TYPE_BBXD_ORDER_UPDATE
                  typeOfOrd = RootAppConstants.BBXD_TYP
                }
                case RootAppConstants.RUSH_ORDER_UPDATE_DOCUMENT => {
                  orderType = RootAppConstants.ORDER_TYPE_RUSH_ORDER_UPDATE
                  typeOfOrd = RootAppConstants.RUSH_TYP
                }
              }
              //Daten holen fuer "Lager"-Excel-Report (Update)
              var orderArticles = scGlue.BBXDRUSHGlue.findBBXDRUSHUpdDataForSelSupp(true, true, "0", RootAppConstants.UPDATE_MODE_QUANTITY, country, con)

              orderArticles = scGlue.getSCHelperGlue.findAdditionalOrderArticleData(orderArticles, JBigInteger.valueOf(scSelFilEnty.supNo.intValue()), scSelFilEnty.dcNo, false, scSelFilEnty.ordDate, scSelFilEnty.slHierNo, scSelFilEnty.slNo, scSelFilEnty.deliveryDate, false, supplierCurrencyInfo, typeOfOrd, con)
              /**Article online demand*/
              if (orderArticles.size() > 0) setMDArticleAddleInfo4SearchRep(orderArticles, con)

              output = buildQuantityChangeExcelDocument(documentType, orderArticles, scEnty)
            }
          }
          case RootAppConstants.PRE_ORDER_UPDATE_DOCUMENT => {
            selectedSuppliers.clear()
            selectedSuppliers.+=(scEnty)
            buildStockOrderNotifyUpdateDocument(documentType, selectedSuppliers, bos, scSelFilEnty, true, ReportType.PDF, country, companyAddressData, actualParamConfig, con, null)
            output = new Array[Byte](bos.size())
            output = bos.toByteArray()
            bos.close()
          } //"Lager"-Update-Report (Quantity Change Report Excel)
          case RootAppConstants.PRE_ORDER_DISTRIBUTION_UPDATE_DOCUMENT => {
            if (scEnty.frmEmailLOV) {
              //Daten holen
              var orderArticles = scGlue.PreOrdGlue.findPreOrderDistributionUpdateData(scSelFilEnty.supNo, scSelFilEnty.ordDate, scSelFilEnty.deliveryDate, scSelFilEnty.slHierNo, country, scSelFilEnty.puar,
                scSelFilEnty.dcNo, scSelFilEnty.delDateUntil, con)
              orderArticles = scGlue.getSCHelperGlue.findAdditionalOrderArticleData(orderArticles, JBigInteger.valueOf(scSelFilEnty.supNo), scSelFilEnty.dcNo, false, (if (scSelFilEnty.ordDate == null) today else scSelFilEnty.ordDate), scSelFilEnty.slHierNo, null, scSelFilEnty.deliveryDate, false, supplierCurrencyInfo, RootAppConstants.PREORDERDISTRIBUTION_TYP, con)
              /**Article online demand*/
              if (orderArticles.size() > 0) setMDArticleAddleInfo4SearchRep(orderArticles, con)
              output = buildQuantityChangeExcelDocument(documentType, orderArticles, scEnty)
            }
          }
        }
      }
      log.info("End:  Build Document for As ByteArray according to what type document" + getLogDuration(startTime))
    } catch {
      case e: Exception =>
        log.error("Error in buildOrderDocumentAsByteArray method creation due to " ,e)
        throw e
    } finally {

    }
    output
  }

  /** Build DSDORder Notify Document with According to what type of document*/

  def buildDSDOrderNotifyDocument(documentType: Int, scEntiy: SCEntity, outputStream: OutputStream, scSelFilEnty: SCFilterEntity, reportType: ReportType, country: String, companyAddrData: CompanyEntity, actualParamConfig: SteeringParamEntity, con: Connection, returnMessageList: ListBuffer[String]): ListBuffer[String] = {
    val df = new SimpleDateFormat(RootAppConstants.DD_MM_YYYY)
    val dfWithTime = new SimpleDateFormat(RootAppConstants.DD_MM_YYYY_HH_MM)

    try {
      log.info("Start: SCOpreation Handler Build DSD Order Notify Document"); val startTime = getLogTime
      var reportData: ListBuffer[OrderArticleEntity] = null
      
      val orderCommentFooter = actualParamConfig.ordComment
      val orderCommentFooterforforeign = actualParamConfig.ordCommentforforeign
      
      val slNumber = scSelFilEnty.slNo

      val gen = documentType match {
        case RootAppConstants.DSD_ORDER_DOCUMENT => new ReportGenerator("DSDOrderReport.xml", locale, outputStream)
        case RootAppConstants.DSD_ORDER_NOTIFY_DOCUMENT => reportType match {
          case ReportType.PDF => new ReportGenerator("DSDOrderNotifyReport.xml", locale, outputStream)
          case ReportType.XLS => new ReportGenerator("DSDOrderNotifyReportXLS.xml", locale, outputStream)
        }
      }
      gen.addResource("net.metrosystems.base.web.config.reports")
      gen.addResource("net.metrosystems.base.web.config.reports", new Locale("en", "US"))
      gen.add("imgNameDynamicPart", slNumber)
      gen.add("comment", orderCommentFooter)
      gen.add("commentInEnglish", orderCommentFooterforforeign )
      gen.getBase().setCountry(country)

      if (actualParamConfig.printHeaderInLocalAndEng)
        gen.add("printSecondLanguageHeader", true)
      else
        gen.add("printSecondLanguageHeader", false)

      if (actualParamConfig.priceOnOrds)
        gen.add("showprice", true)
      else
        gen.add("showprice", false)

      if (actualParamConfig.printForeignCurr)
        gen.add("showForeignPrice", true)
      else
        gen.add("showForeignPrice", false)

      if (actualParamConfig.showMDLSArtNr) {
        gen.add("showMDLSArtNr", true)
        gen.add("showMMSAVB", false)
      } else {
        gen.add("showMDLSArtNr", false)
        gen.add("showMMSAVB", true)
      }
      if (RootApp.considerMRP) {
        gen.add("MRPPrice", true)
        gen.add("VATPercentage", true)
        gen.add("showHSN",true)
        gen.add("showCGST",true)
        gen.add("showSGST",true)
        gen.add("showIGST",true)
        gen.add("showCESS",true)
      }

      var hdr: HeaderDataReflector = null
      var ref: DataModelReflector[OrderArticleEntity] = null

      val supplierCurrencyInfo = SCCommonUtil.findCurrencyInformation(scEntiy.supNo, con)
      
      val isForeignSupplier = scGlue.getSCHelperGlue.checkIsFoerignSupplier(scEntiy.supNo)
      
    /* if (scSelFilEnty.parentView.equals("DSD_ORDER_NEW_VIEW")){
            //  tempReportData = dsdOrderArticleMap.get(filterEnty.supNo.toString + filterEnty.sid + DateUtil.formatDateRev(filterEnty.deliveryDate))
     }
     // Option[ListBuffer[OrderArticleEntity]()]()
*/   
    
     
     if (scSelFilEnty.parentView.equals("DSD_ORDER_NEW_VIEW")){
           val  tempReportDataNew = dsdOrderArticleMap.get(scEntiy.supNo.toString + filterEnty.storeHierNo + DateUtil.formatDateRev(filterEnty.deliveryDate))
       tempReportDataNew match {
        case Some(x) => {
          reportData = tempReportDataNew.get
          prepareReportData()
        }
        case _ =>
        /**Nothing happend*/
      }
     }
     else{
      val tempReportData = dsdOrderArticleMap.get(scSelFilEnty.supNo.toString() + scSelFilEnty.sid.toString() + scSelFilEnty.deliveryDate.toString())
      tempReportData match {
        case Some(x) => {
          reportData = tempReportData.get
          prepareReportData()
        }
        case _ =>
        /**Nothing happend*/
      }
     }
      def prepareReportData(): Unit = {
 
      var dcNr = (scEntiy.dcNo == null) match {
          case true => 0
          case false => scEntiy.dcNo.toInt
        }
        
        reportData = scGlue.getSCHelperGlue.findEmptiesForOrderArticles(reportData, country, con)
        reportData = scGlue.getSCHelperGlue.findAdditionalOrderArticleData(reportData, JBigInteger.valueOf(scEntiy.supNo), dcNr, false, scSelFilEnty.ordDate, scSelFilEnty.slHierNo, null, scSelFilEnty.deliveryDate, false, supplierCurrencyInfo, RootAppConstants.DSD_TYP, con)
        /**Article online demand*/
        if (reportData.size() > 0) setMDArticleAddleInfo4SearchRep(reportData, con)
          
         /**to set Pallet Factor value*/
        if (reportData != null && reportData.size() > 0) reportData.foreach(ele => {
          scGlue.setPalFactor(ele, scSelFilEnty.supNo.toString, con)
        })

        val deliveryDate = if (!reportData.isEmpty && reportData.head.deliveryDate != null) reportData.head.deliveryDate else scSelFilEnty.deliveryDate
        hdr = new HeaderDataReflector()
        hdr.setDeliveryDateHeader(proLoader.getKeyVal("delivery_date_header") + ": " + df.format(deliveryDate))

        val companyAddress = new StringBuffer()

        if (companyAddrData.address != null)
          companyAddress.append(companyAddrData.address)
        dfWithTime.setTimeZone(getCountryTimeZone)

        hdr.setPrintDateHeader(proLoader.getKeyVal("export_print_date") + ": " + dfWithTime.format(new Date()))
        hdr.setOrderDateHeader(proLoader.getKeyVal("order_date_header") + ": " + df.format(scSelFilEnty.ordDate))
        hdr.setSupplierNumberHeader(proLoader.getKeyVal("supplier_number_header") + ": " + scEntiy.supNo)
        val dsdOrderHeading = if(filterEnty.isResendOnly) proLoader.getKeyVal("dsd_resend_heading") else proLoader.getKeyVal("dsd_order_heading")
        hdr.setDsdOrderHeading(dsdOrderHeading)
         if (RootApp.considerMRP) {
          val strSuppRegNums = scGlue.DSDGlue.getGSTStrSuppRegNos(reportData.head, scSelFilEnty.supNo, scSelFilEnty.sid, scSelFilEnty.deliveryDate, con)
          hdr.setStoreGSTRegisterationNumber(proLoader.getKeyVal("gst_registeration_no") + ": " + (if (strSuppRegNums._1 == null) " " else strSuppRegNums._1))
          hdr.setSupplierGSTRegisterationNumber(proLoader.getKeyVal("gst_registeration_no") + ": " + (if (strSuppRegNums._2 == null) " " else strSuppRegNums._2))
        }
        hdr.setSupplierName(scEntiy.supName)
        hdr.setSupplierStreetAddress(concatStringWithBlank(scEntiy.addressStreet, scEntiy.houseNumber))
        /**1EGT218082 - MCC_India - area in order address*/
        val area_desc = (if (scEntiy.area != null && scEntiy.area.trim != "") { ", " + scEntiy.area } else "")
        hdr.setSupplierCityAddress(concatStringWithBlank(scEntiy.postalCode, (scEntiy.city + area_desc)))
        //hdr.setSupplierCityAddress(concatStringWithBlank(scEntiy.postalCode, scEntiy.city))
        hdr.setUserName(companyAddrData.name)
        hdr.setUserStreetAddress(companyAddress.toString())
        hdr.setUserCityAddress(concatStringWithBlank(companyAddrData.zipCode, companyAddrData.city))
        if (scSelFilEnty.parentView.equals("DSD_ORDER_NEW_VIEW")&&(reportData.head.orderNumber.toString().trim().length()>=9))  hdr.setOrderNumberHeader("Order-no." + ": " + reportData.head.orderNumber.toString().trim().takeRight(9))
        else if(scSelFilEnty.ordType==RootAppConstants.DSD_TYP&&(filterEnty.ordNoInCondition.trim().length()>=9)) hdr.setOrderNumberHeader("Order-no." + ": " + filterEnty.ordNoInCondition.trim().takeRight(9))
        else hdr.setOrderNumberHeader("Order-no." + ": " + filterEnty.ordNoInCondition)
        hdr.setIsForeignSupplier(isForeignSupplier)
        
        if (scEntiy.comment != null && "".compareTo(scEntiy.comment) != 0)
          hdr.setOrderComment(proLoader.getKeyVal("order_comment") + ": " + scEntiy.comment)

        if (scSelFilEnty.storeHierNo != 0) {
          val storeData = SCCommonUtil.findStoreAddressData(scSelFilEnty.storeHierNo, con)
          val slId = SCCommonUtil.findSL4StoreId(scSelFilEnty.storeHierNo, con)

          hdr.setSlNumberAndStoreIDHeader(proLoader.getKeyVal("sl_number_store_id_header") + ": " + (if (slId != 0) slId else scSelFilEnty.slNo) + "/" + scSelFilEnty.sid)
          hdr.setStoreName(scSelFilEnty.sidName)
          hdr.setStoreStreetAddress(concatStringWithBlank(storeData.street, storeData.houseNumber))
          hdr.setStoreCityAddress(concatStringWithBlank(storeData.zipCode, storeData.city))
        }
        //total amount calculation

        if (actualParamConfig.totAmtOnOrds && actualParamConfig.priceOnOrds) {
          var totalOrderValue = JBigDecimal.ZERO
          var totalForeignOrderValue = JBigDecimal.ZERO

          reportData.foreach(ele => {
            if (ele.getBundleQuantity != null && ele.actualBuyingPrice != null) {
              totalOrderValue = totalOrderValue.add(ele.getBundleQuantity().multiply(ele.getActualBuyingPrice()))
              if (ele.getForeignBuyingPrice() != null && ele.getForeignBuyingPrice().compareTo(new JBigDecimal(0)) >= 0)
                totalForeignOrderValue = totalForeignOrderValue.add(ele.getBundleQuantity().multiply(ele.getForeignBuyingPrice()))
            }
          })
          hdr.setTotalOrderValue(proLoader.getKeyVal("totalAmount") + " " + supplierCurrencyInfo.localeCurrency + " " + FormaterUtil.getFormattedNumberAsString(totalOrderValue, 2, country))

          if (actualParamConfig.printForeignCurr && supplierCurrencyInfo.localeCurrency.compareTo(supplierCurrencyInfo.foreignCurrency) != 0) {
            hdr.setTotalForeignOrderValue(proLoader.getKeyVal("totalForeignAmount") + " " + supplierCurrencyInfo.foreignCurrency + " " + FormaterUtil.getFormattedNumberAsString(totalForeignOrderValue, 2, country))
          }
        }
        //reportData.sortWith((oa1,oa2) => (a.compare(a, b)<0))
        Collections.sort[OrderArticleEntity](reportData, SCComparators)
        gen.addDataModelReflector(getDataModelReflector(reportData.toList, hdr, "DSDOrderNotify"))
        gen.run(reportType)
      }
      log.info("End: ScOpreationHandler Build Document for As ByteArray according to what type document" + getLogDuration(startTime))
    } catch {
      case e: Exception => {
        log.error("buildDSDOrderNotifyDocument() has failed ")
        if (returnMessageList != null) returnMessageList.add(proLoader.getKeyVal("error_exporting_data") + ": " + e.getMessage())
        throw e

      }
    }
    returnMessageList
  }

  /** Build Stock Order Notify Update Document according to what type of document*/

  def buildStockOrderNotifyUpdateDocument(documentType: Int, scLb: ListBuffer[SCEntity], outputStream: OutputStream, scSelFilEnty: SCFilterEntity, fromOMOrdering: Boolean, reportType: ReportType, country: String, companyAddrData: CompanyEntity, actualParamConfig: SteeringParamEntity, con: Connection, returnMessageList: ListBuffer[String]): ListBuffer[String] = {

    val df = new SimpleDateFormat(RootAppConstants.DD_MM_YYYY)
    val dfWithTime = new SimpleDateFormat(RootAppConstants.DD_MM_YYYY_HH_MM)
   

    try {
      log.info("Start: SCOpreationHandler Build Stock Order Notify Update Document"); val startTime = getLogTime
      var reportData: ListBuffer[OrderArticleEntity] = null
      val orderCommentFooter = actualParamConfig.ordComment
      val orderCommentFooterforforeign = actualParamConfig.ordCommentforforeign
     
      val slNumber = scSelFilEnty.slNo
     

      val gen = documentType match {
        case RootAppConstants.PRE_ORDER_DOCUMENT => new ReportGenerator("StockOrderReport.xml", locale, outputStream)

        case (RootAppConstants.PRE_ORDER_NOTIFY_DOCUMENT | RootAppConstants.PRE_ORDER_NOTIFY_DOCUMENT_OM) => reportType match {
          case ReportType.PDF => new ReportGenerator("StockOrderNotifyReport.xml", locale, outputStream)
          case ReportType.XLS => new ReportGenerator("StockOrderNotifyReportXLS.xml", locale, outputStream)
        }
        case RootAppConstants.PRE_ORDER_UPDATE_DOCUMENT => {
          scSelFilEnty.mode.trim() match {
            case RootAppConstants.UPDATE_MODE_PRICE => new ReportGenerator("StockOrderPriceUpdateReport.xml", locale, outputStream)
            case RootAppConstants.UPDATE_MODE_QUANTITY => new ReportGenerator("StockOrderQuantityUpdateReport.xml", locale, outputStream)
            case RootAppConstants.UPDATE_MODE_OM => new ReportGenerator("StockOrderUpdateReport.xml", locale, outputStream)
            case RootAppConstants.UPDATE_MODE_PRICE_QUANTITY => new ReportGenerator("StockOrderPriceQuantityUpdateReport.xml", locale, outputStream)
          }
        }
      }
      gen.addResource("net.metrosystems.base.web.config.reports")
      gen.addResource("net.metrosystems.base.web.config.reports", new Locale("en", "US"))
      gen.add("imgNameDynamicPart", slNumber)
      gen.add("comment", orderCommentFooter)
      gen.add("commentInEnglish", orderCommentFooterforforeign )
      gen.getBase().setCountry(country)

      if (actualParamConfig.printHeaderInLocalAndEng)
        gen.add("printSecondLanguageHeader", true)
      else
        gen.add("printSecondLanguageHeader", false)

      if (actualParamConfig.printForeignCurr) gen.add("showForeignPrice", true)
      else gen.add("showForeignPrice", false)

      if (actualParamConfig.priceOnOrds) gen.add("showprice", true)
      else gen.add("showprice", false)

      if (actualParamConfig.showMDLSArtNr) {
        gen.add("showMDLSArtNr", true)
        gen.add("showMMSAVB", false)
      } else {
        gen.add("showMDLSArtNr", false)
        gen.add("showMMSAVB", true)
      }
      if (RootApp.considerMRP) {
        gen.add("MRPPrice", true)
        gen.add("VATPercentage", true)
        gen.add("showHSN",true)
        gen.add("showCGST",true)
        gen.add("showSGST",true)
        gen.add("showIGST",true)
        gen.add("showCESS",true)
      }

      var hdr: HeaderDataReflector = null
      var ref: DataModelReflector[OrderArticleEntity] = null

      var isPreOrderWithOnlyZeroQuantities = true

      scLb.foreach(supplier => {
        if (documentType == RootAppConstants.PRE_ORDER_UPDATE_DOCUMENT && stockOrdMap != null) {
          preOrdList.clear
          preOrdList.++=(stockOrdMap.get(supplier.supNo).get)
        }
        val supplierCurrencyInfo = SCCommonUtil.findCurrencyInformation(supplier.supNo, con)
        val isForeignSupplier = scGlue.getSCHelperGlue.checkIsFoerignSupplier(supplier.supNo)

        preOrdList.foreach(preOrder => {
          if (preOrder.getSupplierNumber().compareTo((supplier.supNo).toInt) == 0) {
            var totalOrderValue = JBigDecimal.ZERO
            var totalForeignOrderValue = JBigDecimal.ZERO

            reportData = ListBuffer[OrderArticleEntity]()
            isPreOrderWithOnlyZeroQuantities = true

            val suppliers = ListBuffer[JBigInteger]()
            suppliers.+=(JBigInteger.valueOf(supplier.supNo))

            val hierarchyNumber = preOrder.getSlHierarchyNumber() != null match {
              case true => preOrder.getSlHierarchyNumber()
              case _ => JBigInteger.valueOf(RootApp.vl_HierLfd)
            }

            val orderDate = if (preOrder.getOrderDate() == null) DateUtil.getShiftedDay(new Date(), 0) else preOrder.getOrderDate()
            // var priceOnOrders = false
            val selectionDate = scGlue.getSCHelperGlue.calculateSelectionDate(orderDate, preOrder.plannedDeliveryDate, true, JBigInteger.valueOf(supplier.supNo), RootAppConstants.PREORDER_TYP, con)
            /* if (actualParamConfig.priceOnOrds) {
              try {
                val nbpOnOrders = scGlue.getSCHelperGlue.findNBPOnOrdersForSuppliers(suppliers, hierarchyNumber, orderDate, con)
                val key = nbpOnOrders.get(JBigInteger.valueOf(preOrder.getSupplierNumber().toLong))
                key.isDefined match {
                  case true => priceOnOrders = key.get
                  case _ =>  Nothing do
                }
              } catch {
                case e: Exception => log.error("buildStockOrderNotifyUpdateDocument" , e); priceOnOrders = true
              }
            }*/

            preOrder.getOrderArticleList().foreach(preOrderArticle => {
              if ((preOrderArticle.getActualQuantity() != null && preOrderArticle.getActualQuantity().compareTo(new JBigDecimal("0")) != 0)
                || documentType == RootAppConstants.PRE_ORDER_UPDATE_DOCUMENT) {
                isPreOrderWithOnlyZeroQuantities = false

                
                if (preOrderArticle.getStatus() != null && (preOrderArticle.getStatus().equalsIgnoreCase(RootAppConstants.STATUS_PRE_ORDER_ART_PRE_DEL_UPDATED) || (filterEnty.isReportForAllArticles && preOrderArticle.getStatus().equalsIgnoreCase(RootAppConstants.STATUS_DEL)))) {
                  preOrderArticle.newText_=(proLoader.getKeyVal("delText"))
                } else if (preOrderArticle.getStatus() != null && preOrderArticle.getStatus().equalsIgnoreCase(RootAppConstants.STATUS_PRE_ORDER_ART_ADD_UPDATED)) {
                  preOrderArticle.newText_=(proLoader.getKeyVal("addText"))
                } else if (preOrderArticle.getStatus() != null && (filterEnty.isReportForAllArticles && preOrderArticle.getStatus().equalsIgnoreCase(RootAppConstants.STATUS_PRE_ORDER_ART_UPD_EXPORTED))) {
                  preOrderArticle.newText_=(proLoader.getKeyVal(""))
                } else {
                  preOrderArticle.newText_=(proLoader.getKeyVal("newText"))
                }
                
                if (preOrderArticle.getStatus() != null && preOrderArticle.getStatus().equalsIgnoreCase(RootAppConstants.STATUS_PRE_ORDER_ART_ADD_UPDATED)) {
                  preOrderArticle.oldQuantity_=(null)
                }
                preOrderArticle.country_=(country)
               /*
                orderArticle.articleNumber_=(preOrderArticle.articleNumber)
                orderArticle.variantNumber_=(preOrderArticle.variantNumber)
                orderArticle.bundleNumber_=(preOrderArticle.bundleNumber)
                orderArticle.actualBuyingPrice_=(preOrderArticle.actualBuyingPrice)
                orderArticle.moq_=(preOrderArticle.moq)
                orderArticle.multiple_=(preOrderArticle.multiple)
                orderArticle.actualQuantity_=(preOrderArticle.actualQuantity)
                orderArticle.supplierPosition_=(preOrderArticle.supplierPosition)
                orderArticle.supplierArticleNumber_=(preOrderArticle.supplierArticleNumber)
                orderArticle.buyingEAN_=(preOrderArticle.buyingEAN)
                orderArticle.variantDescription_=(preOrderArticle.variantDescription)
                orderArticle.bundleDescriptionCombined_=(preOrderArticle.bundleDescription)
                orderArticle.orderNumber_=(new JBigDecimal(preOrder.preOrderNumber))
                orderArticle.dcNumber_=(preOrder.supplierNumberDC)
                orderArticle.emptyArticle_=(false)
                orderArticle.oldQuantity_=(preOrderArticle.oldQuantity)
                orderArticle.oldBuyingPrice_=(preOrderArticle.oldBuyingPrice)
                orderArticle.orderDate_=(preOrder.orderDate)
                orderArticle.deliveryDate_=(preOrder.plannedDeliveryDate)
                orderArticle.artStatus_=(preOrderArticle.getStatus)
                orderArticle.MRPPrice_=(preOrderArticle.MRPPrice)
                orderArticle.VAT = (preOrderArticle.VAT)
                orderArticle.HSN = preOrderArticle.HSN
                orderArticle.CGST = (preOrderArticle.CGST)
                orderArticle.SGST = (preOrderArticle.SGST)
                orderArticle.IGST = (preOrderArticle.IGST)
                orderArticle.CESS = (preOrderArticle.CESS)
                if (preOrderArticle.getStatus() != null && preOrderArticle.getStatus().equalsIgnoreCase(RootAppConstants.STATUS_PRE_ORDER_ART_ADD_UPDATED)) {
                  orderArticle.oldQuantity_=(null)
                }
                //IM01862494
                orderArticle.setSupplierNumber(preOrder.getSupplierNumber()) */
               
                reportData.add(preOrderArticle)

                //reportData = scGlue.getSCHelperGlue.findAdditionalOrderArticleData(reportData, JBigInteger.valueOf(supplier.supNo), preOrder.supplierNumberDC, false, scSelFilEnty.ordDate, RootApp.vl_HierLfd, null, preOrder.plannedDeliveryDate, (scSelFilEnty.mode.trim() == RootAppConstants.UPDATE_MODE_PRICE_QUANTITY && !scSelFilEnty.isResendOnly ), supplierCurrencyInfo, RootAppConstants.PREORDER_TYP, con)
              }
            })
            /**Article online demand*/
            if (reportData.size() > 0) setMDArticleAddleInfo4SearchRep(reportData, con)
            /**to set Pallet Factor value*/
            if (reportData != null && reportData.size() > 0) reportData.foreach(ele => {
              scGlue.setPalFactor(ele, supplier.supNo.toString, con)
            })

            if (actualParamConfig.totAmtOnOrds && actualParamConfig.priceOnOrds) {
              reportData.foreach(ele => {
                if (ele.getBundleQuantity != null && ele.actualBuyingPrice != null) {
                  totalOrderValue = totalOrderValue.add(ele.getBundleQuantity().multiply(ele.actualBuyingPrice))
                }
              })
            }
            if (!isPreOrderWithOnlyZeroQuantities) {
              //reportData = scGlue.getSCHelperGlue.findEmptiesForOrderArticles(reportData, country, con)
              //reportData = scGlue.getSCHelperGlue.findAdditionalOrderArticleData(reportData, JBigInteger.valueOf(supplier.supNo), preOrder.supplierNumberDC, false, scSelFilEnty.ordDate, RootApp.vl_HierLfd, null, preOrder.plannedDeliveryDate, (scSelFilEnty.mode.trim() == RootAppConstants.UPDATE_MODE_PRICE_QUANTITY && !scSelFilEnty.isResendOnly), supplierCurrencyInfo, RootAppConstants.PREORDER_TYP, con)
              /**Article online demand*/
              if (reportData.size() > 0) setMDArticleAddleInfo4SearchRep(reportData, con)

              hdr = new HeaderDataReflector()
              hdr.setDeliveryDateHeader(proLoader.getKeyVal("delivery_date_header") + ": " + df.format(preOrder.getPlannedDeliveryDate()))
              if (scSelFilEnty.mode.trim() == RootAppConstants.UPDATE_MODE_PRICE_QUANTITY && preOrder.getStatus == RootAppConstants.STATUS_DAT_UPD && preOrder.getOldDeliveryDate() != null)
                hdr.setOldDeliveryDateHeader(proLoader.getKeyVal("old_delivery_date_header") + ": " + df.format(preOrder.getOldDeliveryDate()))

              val companyAddress = new StringBuffer()

              if (companyAddrData.address != null)
                companyAddress.append(companyAddrData.address)
              dfWithTime.setTimeZone(getCountryTimeZone)

              hdr.setPrintDateHeader(proLoader.getKeyVal("export_print_date") + ": " + dfWithTime.format(new Date()))
              hdr.setOrderDateHeader(proLoader.getKeyVal("order_date_header") + ": " + df.format(orderDate))
              hdr.setSupplierNumberHeader(proLoader.getKeyVal("supplier_number_header") + ": " + supplier.supNo)
              hdr.setSupplierName(supplier.supName)
              hdr.setSupplierStreetAddress(concatStringWithBlank(supplier.addressStreet, supplier.houseNumber))
              hdr.setSupplierCityAddress(concatStringWithBlank(supplier.postalCode, supplier.city))
              hdr.setUserName(companyAddrData.name)
              hdr.setUserStreetAddress(companyAddress.toString())
              hdr.setUserCityAddress(concatStringWithBlank(companyAddrData.zipCode, companyAddrData.city))
              hdr.setOrderNumberHeader(proLoader.getKeyVal("order_number_header") + ": " + preOrder.getPreOrderNumber())
              hdr.setOrderUpdateHeader((if (filterEnty.isResendOnly) proLoader.getKeyVal("pre_order_heading_resend") else proLoader.getKeyVal("pre_order_price_quantity_update_heading")))
              hdr.setIsForeignSupplier(isForeignSupplier)
              /**20130221:BSR:1EGT128078 - Order Maintenance - Order status*/
              if (filterEnty.isResendOnly) {
                hdr.setOrderStatus(proLoader.getKeyVal("order_status_header") + ": " + proLoader.getKeyVal("resendText"))
              } else if (preOrder.getStatus().equalsIgnoreCase(RootAppConstants.STATUS_PRE_ORDER_PRE_DEL_UPDATED))
                hdr.setOrderStatus(proLoader.getKeyVal("order_status_header") + ": " + proLoader.getKeyVal("delText"))
              else
                hdr.setOrderStatus(proLoader.getKeyVal("order_status_header") + ": " + proLoader.getKeyVal("updText"))

              if (supplier.comment != null && "".compareTo(supplier.comment) != 0)
                hdr.setOrderComment(proLoader.getKeyVal("order_comment") + ": " + supplier.comment)
              //QC 22848 Total Order Value on Reports to be shown in Update mode with a different label
              if (actualParamConfig.totAmtOnOrds && actualParamConfig.priceOnOrds) {
                (scSelFilEnty.mode.trim() == RootAppConstants.UPDATE_MODE_PRICE_QUANTITY & !scSelFilEnty.isReportForAllArticles) match {
                  case true => {
                    hdr.setTotalOrderValue(proLoader.getKeyVal("totalUpdatedAmount") + " " + supplierCurrencyInfo.localeCurrency + " "
                      + FormaterUtil.getFormattedNumberAsString(totalOrderValue, 2, country))

                    if (actualParamConfig.printForeignCurr && supplierCurrencyInfo.localeCurrency.compareTo(supplierCurrencyInfo.foreignCurrency) != 0) {
                      reportData.foreach(ele => {
                        if (ele.getBundleQuantity != null && ele.getForeignBuyingPrice() != null
                          && ele.getForeignBuyingPrice().compareTo(JBigDecimal.ZERO) >= 0) {
                          totalForeignOrderValue = totalForeignOrderValue.add(ele.getBundleQuantity().multiply(
                            ele.getForeignBuyingPrice().setScale(2, JBigDecimal.ROUND_HALF_EVEN))) // same rounding as the formatting which is done on the value
                        }
                      })
                      hdr.setTotalForeignOrderValue(proLoader.getKeyVal("totalUpdatedForeignAmount") + " " + supplierCurrencyInfo.foreignCurrency + " "
                        + FormaterUtil.getFormattedNumberAsString(totalForeignOrderValue, 2, country))
                    }
                  }
                  case _ => {
                    hdr.setTotalOrderValue(proLoader.getKeyVal("totalAmount") + " " + supplierCurrencyInfo.localeCurrency + " "
                      + FormaterUtil.getFormattedNumberAsString(totalOrderValue, 2, country))

                    if (actualParamConfig.printForeignCurr && supplierCurrencyInfo.localeCurrency.compareTo(supplierCurrencyInfo.foreignCurrency) != 0) {
                      reportData.foreach(ele => {
                        if (ele.getBundleQuantity != null && ele.getForeignBuyingPrice() != null
                          && ele.getForeignBuyingPrice().compareTo(JBigDecimal.ZERO) >= 0) {
                          totalForeignOrderValue = totalForeignOrderValue.add(ele.getBundleQuantity().multiply(
                            ele.getForeignBuyingPrice().setScale(2, JBigDecimal.ROUND_HALF_EVEN))) // same rounding as the formatting which is done on the value
                        }
                      })
                      hdr.setTotalForeignOrderValue(proLoader.getKeyVal("totalForeignAmount") + " " + supplierCurrencyInfo.foreignCurrency + " "
                        + FormaterUtil.getFormattedNumberAsString(totalForeignOrderValue, 2, country))
                    }
                  }
                }
              }
              val dcCommunications = scGlue.getDcInfo(preOrder.getSupplierNumberDC())

              if (dcCommunications != null && !dcCommunications.isEmpty()) {
                val dcCommunication = dcCommunications.get(0)

                if (dcCommunication.dcNo != null && !dcCommunication.dcNo.equals("0"))
                  hdr.setDistributionCenterNumberAndSIDHeader(proLoader.getKeyVal("dc_number_header") + ": " + dcCommunication.supNo + " / " + proLoader.getKeyVal("dc_sid_header") + " "
                    + dcCommunication.dcNo)
                else
                  hdr.setDistributionCenterNumberAndSIDHeader(proLoader.getKeyVal("dc_number_header") + ": " + dcCommunication.supNo)

                hdr.setDistributionCenterName(dcCommunication.supName)
                hdr.setDistributionCenterStreetAddress(concatStringWithBlank(dcCommunication.addressStreet, dcCommunication.houseNumber))
                hdr.setDistributionCenterCityAddress(concatStringWithBlank(dcCommunication.postalCode, dcCommunication.city))
              
                if (RootApp.considerMRP) {
                   val sid = getSID(dcCommunication, con)
                   val strSuppRegNums = scGlue.getGSTStrSuppRegNos(reportData.head, supplier.supNo.toInt, sid, scSelFilEnty.deliveryDate, con)
                   hdr.setStoreGSTRegisterationNumber(proLoader.getKeyVal("gst_registeration_no") + ": " + (if (strSuppRegNums._1 == null) " " else strSuppRegNums._1))
                   hdr.setSupplierGSTRegisterationNumber(proLoader.getKeyVal("gst_registeration_no") + ": " + (if (strSuppRegNums._2 == null) " " else strSuppRegNums._2))
                 }
              
              }
              //reportData.sortWith((oa1, oa2) => SCComparators.compare(oa1, oa2) < 0)
              Collections.sort[OrderArticleEntity](reportData, SCComparators)
               reportData.toList.foreach(ele => {
                 ele.stockType = true
                if(RootApp.expBoxes.equalsIgnoreCase("J"))
                 {
                   var moq = scGlue.setSupplierMoq(ele.articleNumber,ele.variantNumber,ele.bundleNumber,ele.supplierNumber)
                   if(moq!=null)
                   {
                     ele.moq = moq.bigDecimal
                     var qty = getRounded2MOQ(ele.actualQuantity.floatValue(),moq.toFloat,ele.multiple)
                     var Qty = JBigDecimal.valueOf(qty);
                     ele.actualQuantity = Qty
                   }
                 }
               })
              gen.addDataModelReflector(getDataModelReflector(reportData.toList, hdr, "StockOrderNotifyUpdate"))
            }
          }
        })
      })
      gen.run(reportType)
      log.info("End: SCOpreationHandler Build Stock Order Notify Update Document" + getLogDuration(startTime))
    } catch {
      case e: Exception => {
        log.error("buildStockOrderNotifyUpdateDocument() has failed" ,e)
        if (returnMessageList != null)
          returnMessageList.+=(proLoader.getKeyVal("error_exporting_data") + ": " + e.getMessage())
      }
    }
    returnMessageList
  }
     /**
   *  Rounding MOQ
   */
  def getRounded2MOQ(dist: Float, moq: Float,moqFactor:Boolean) = {
    var tDist = dist
    if (moqFactor) {
      val rem = getOneDicimal(dist % moq)
      if (rem != 0) tDist = tDist - rem + moq
    } else {
      val rem = getOneDicimal(dist % 1f)
      if (rem != 0) tDist = tDist - rem + 1f
    }
    tDist
  } // end of getRounded2MOQ
  /**
   * Get Decimal function
   */
  def getOneDicimal(value: Float) = {
    round(value * 10000).toFloat / 10000
  } // end of getOneDicimal
// end of getOneDicimal

  /**  Build BBXD and RUSH  Order Notify Update Document According to what type of document*/
  def buildBBXDRUSHOrderNotifyUpdateDocument(documentType: Int, scLb: ListBuffer[SCEntity], outputStream: OutputStream, scSelFilEnty: SCFilterEntity, reportType: ReportType, country: String, companyAddrData: CompanyEntity, actualParamConfig: SteeringParamEntity, con: Connection, returnMessageList: ListBuffer[String]): ListBuffer[String] = {
    val df = new SimpleDateFormat(RootAppConstants.DD_MM_YYYY)
    val dfWithTime = new SimpleDateFormat(RootAppConstants.DD_MM_YYYY_HH_MM)
    var suppLst = ListBuffer[String]()
    var dcNr: Int = 0
    try {
      log.info("Start: BBXD and RUSH order notify update document According to what type of document"); val startTime = getLogTime
      var allReportData: ListBuffer[OrderArticleEntity] = null
      var reportDataTmp: ListBuffer[OrderArticleEntity] = null
      var reportDataList: ListBuffer[ListBuffer[OrderArticleEntity]] = null
      

      val orderCommentFooter = actualParamConfig.ordComment
      val orderCommentFooterforforeign = actualParamConfig.ordCommentforforeign
      val slNumber = scSelFilEnty.slNo

      val gen = documentType match {
        case RootAppConstants.BBXD_ORDER_DOCUMENT => new ReportGenerator("BBXDOrderReport.xml", locale, outputStream)

        case RootAppConstants.BBXD_ORDER_NOTIFY_DOCUMENT => reportType match {
          case ReportType.PDF => new ReportGenerator("BBXDNotifyReport.xml", locale, outputStream)
          case ReportType.XLS => new ReportGenerator("BBXDNotifyReportXLS.xml", locale, outputStream)
        }
        case RootAppConstants.BBXD_ORDER_UPDATE_DOCUMENT => scSelFilEnty.mode.trim() match {
          case RootAppConstants.UPDATE_MODE_PRICE => new ReportGenerator("BBXDOrderPriceUpdateReport.xml", locale, outputStream)
          case RootAppConstants.UPDATE_MODE_QUANTITY => new ReportGenerator("BBXDOrderQuantityUpdateReport.xml", locale, outputStream)
          case RootAppConstants.UPDATE_MODE_PRICE_QUANTITY => new ReportGenerator("BBXDOrderPriceQuantityUpdateReport.xml", locale, outputStream)
        }
        case RootAppConstants.RUSH_ORDER_DOCUMENT => new ReportGenerator("RUSHOrderReport.xml", locale, outputStream)

        case RootAppConstants.RUSH_ORDER_NOTIFY_DOCUMENT => reportType match {
          case ReportType.PDF => new ReportGenerator("RUSHNotifyReport.xml", locale, outputStream)
          case ReportType.XLS => new ReportGenerator("RUSHNotifyReportXLS.xml", locale, outputStream)
        }

        case RootAppConstants.RUSH_ORDER_UPDATE_DOCUMENT => scSelFilEnty.mode.trim() match {
          case RootAppConstants.UPDATE_MODE_PRICE => new ReportGenerator("RUSHOrderPriceUpdateReport.xml", locale, outputStream)
          case RootAppConstants.UPDATE_MODE_QUANTITY => new ReportGenerator("RUSHOrderQuantityUpdateReport.xml", locale, outputStream)
          case RootAppConstants.UPDATE_MODE_PRICE_QUANTITY => new ReportGenerator("RUSHOrderPriceQuantityUpdateReport.xml", locale, outputStream)
        }

      }
      gen.addResource("net.metrosystems.base.web.config.reports")
      gen.addResource("net.metrosystems.base.web.config.reports", new Locale("en", "US"))
      gen.add("imgNameDynamicPart", slNumber)
      gen.add("comment", orderCommentFooter)
      gen.add("commentInEnglish", orderCommentFooterforforeign )
      gen.getBase().setCountry(country)

      if (actualParamConfig.printHeaderInLocalAndEng)
        gen.add("printSecondLanguageHeader", true)
      else
        gen.add("printSecondLanguageHeader", false)

      if (actualParamConfig.printForeignCurr)
        gen.add("showForeignPrice", true)
      else
        gen.add("showForeignPrice", false)

      if (actualParamConfig.priceOnOrds)
        gen.add("showprice", true)
      else
        gen.add("showprice", false)

      if (actualParamConfig.showMDLSArtNr) {
        gen.add("showMDLSArtNr", true)
        gen.add("showMMSAVB", false)
      } else {
        gen.add("showMDLSArtNr", false)
        gen.add("showMMSAVB", true)
      }
      
      if (RootApp.considerMRP) {
        gen.add("MRPPrice", true)
        gen.add("VATPercentage", true)
        gen.add("showHSN",true)
        gen.add("showCGST",true)
        gen.add("showSGST",true)
        gen.add("showIGST",true)
        gen.add("showCESS",true)
      }

      var hdr: HeaderDataReflector = null
      val paxdSupplierList = scGlue.getPaxdSuppList(con)
      var atLeastOnePaxdSupplier = false

      scLb.foreach(supplier => {
        val supplierNumber = supplier.supNo
        var orderDate = scSelFilEnty.ordDate
        var deliveryDate = scSelFilEnty.deliveryDate
        val slHierarchyNumber = scSelFilEnty.slHierNo
        var correctedDeliveryDateDC = scSelFilEnty.corrDelDateDC

        val supplierCurrencyInfo = SCCommonUtil.findCurrencyInformation(supplier.supNo, con)
        val isForeignSupplier = scGlue.getSCHelperGlue.checkIsFoerignSupplier(supplier.supNo)

        val tempCDOMap = crossDockOrdMap.get(supplierNumber)
        var startCompare = true
        var orderArticleCompare: OrderArticleEntity = null

        tempCDOMap match {
          case Some(x) => {
            allReportData = tempCDOMap.get
            allReportData.sortWith((a, b) => a.orderNumber.compareTo(b.orderNumber) < 0)
            if (!allReportData.isEmpty()) splittingData()
            if (reportDataList != null && !reportDataList.isEmpty) prepareReportDataList() else suppLst.+=(supplier.supNo.toString())
          }
          case _ =>
            suppLst.+=(supplier.supNo.toString())
          /** Nothing happend*/
        }

        /**
         * start splitting the reportData for a supplier into chunks of
         * smaller reportData which have the same order number
         */
        def splittingData(): Unit = {
          reportDataList = ListBuffer[ListBuffer[OrderArticleEntity]]()
          reportDataTmp = ListBuffer[OrderArticleEntity]()
          // now loop through all articles of the list allReportData (which is sorted by orderNumber!)
          // so if the order number changes we got a sublist of reportData which we will then store into a list 
          allReportData.foreach(orderArticle => {
            if (startCompare) {
              // for the first cycle we set the comparison article the same as the current 
              // so the order number will be same for the first cycle and so the article will be stored into the 
              // sublist
              orderArticleCompare = orderArticle
              startCompare = false
            }
            // Now check, if the order number is the same...
            if (orderArticleCompare.getOrderNumber().compareTo(orderArticle.getOrderNumber()) == 0) {
              //...If so, just add the article to the sublist
              reportDataTmp.add(orderArticle)
            } else {
              // If not, the order number has changed 
              // and we can put the reportData sublist into the list of reportDatas                     
              reportDataList.add(reportDataTmp)
              // after that choose the new article as the new compare article 
              orderArticleCompare = orderArticle
              // and put the article into a new list.
              reportDataTmp = ListBuffer[OrderArticleEntity]()
              reportDataTmp.add(orderArticle)
            }
          })
          /**Still an article left in the current reportData therefore add the reportData to the reportDataList */
          if (!reportDataTmp.isEmpty()) reportDataList.add(reportDataTmp)
        } //End of the  splittingData

        def prepareReportDataList(): Unit = {
          reportDataList.foreach(ele => {

             var reportData = ele
            /** to set Pallet Factor value*/
            if (reportData != null && !reportData.isEmpty()) reportData.foreach(ele => {
              scGlue.setPalFactor(ele, supplier.supNo.toString(), con)
            })
           // var reportData = scGlue.getSCHelperGlue.findEmptiesForOrderArticles(ele, locale.getCountry(), con)

            if (deliveryDate == null && reportData != null && !reportData.isEmpty()) deliveryDate = reportData.head.getDeliveryDate()

            if (orderDate == null && reportData != null && !reportData.isEmpty()) orderDate = reportData.head.getOrderDate()
            
            if(reportData != null && !reportData.isEmpty())  dcNr = reportData.head.getDcNumber()

           /* reportData = scGlue.getSCHelperGlue.findAdditionalOrderArticleData(reportData, JBigInteger.valueOf(supplier.supNo), dcNr, false, orderDate,
              slHierarchyNumber, null, deliveryDate, (scSelFilEnty.mode.trim().equals(RootAppConstants.UPDATE_MODE_PRICE_QUANTITY) && !filterEnty.isResendOnly), supplierCurrencyInfo, RootAppConstants.BBXD_TYP, con)
           */
            /**Article online demand*/
            if (reportData.size() > 0) setMDArticleAddleInfo4SearchRep(reportData, con)

            /********* PAXD ***********/

            val groupedSupplierStoreArticles = HashMap[JBigInteger, ListBuffer[OrderArticleEntity]]()
            var tmpList: ListBuffer[OrderArticleEntity] = null

            val orderHeading = proLoader.getKeyVal("order_heading") + (if (reportData.head.splitType != null && !reportData.head.splitType.equals("")) "- " + reportData.head.splitType else "")
            val notifyHeading = proLoader.getKeyVal("order_notify_heading") + (if (reportData.head.splitType != null && !reportData.head.splitType.equals("")) "- " + reportData.head.splitType else "")
            val orderUpdateHeading = if (filterEnty.isResendOnly) proLoader.getKeyVal("order_heading_resend") else proLoader.getKeyVal("order_heading_price_quantity_update")

            //Grouping report data for PAXD supplier
            if (paxdSupplierList.contains(supplier.supNo.toInt)||(filterEnty.isBBXDDSDSupplier==true) ){
              atLeastOnePaxdSupplier = true
              reportData.foreach(vo => {
                if (groupedSupplierStoreArticles.get(vo.orderNumber.toBigInteger()) == None) {
                  tmpList = ListBuffer[OrderArticleEntity]()
                  tmpList.+=(vo)
                  groupedSupplierStoreArticles.put(vo.orderNumber.toBigInteger(), tmpList)
                } else groupedSupplierStoreArticles.get(vo.orderNumber.toBigInteger()).get.+=(vo)
              })

              for (list <- groupedSupplierStoreArticles.values) {
                hdr = new HeaderDataReflector()
                if (orderDate == null) orderDate = list.head.orderDate
                if(filterEnty.isBBXDDSDSupplier==true){
                   hdr.setDeliveryDateHeader(proLoader.getKeyVal("delivery_date_header") + ": " + df.format(deliveryDate))
                 
               }else{
                if (scSelFilEnty != null) correctedDeliveryDateDC = scSelFilEnty.corrDelDateDC
                 if (correctedDeliveryDateDC == null) {

                    if(scSelFilEnty.parentView.equals(RootAppConstants.SUPPLIER_ASSIGNMENT_VIEW)||(scSelFilEnty.ordType.equals(RootAppConstants.RUSH_TYP)&&(! scSelFilEnty.parentView.equals( RootAppConstants.FILE_UPLOAD_RUSH_ORDER)) )){
                    correctedDeliveryDateDC = filterEnty.dcDeldateForDcMap.get(reportData.head.dcNumber).getOrElse(SCCommonUtil.calLeadtimeCorrDelDateForDC(reportData.head.dcNumber, orderDate, reportData.head.deliveryDate))
                  } else {
                    if ((scSelFilEnty.ordType.equals(RootAppConstants.RUSH_TYP_UPDT) || scSelFilEnty.ordType.equals(RootAppConstants.BBXD_TYP_UPDT)) || (scSelFilEnty.parentView.equals( RootAppConstants.FILE_UPLOAD_RUSH_ORDER))) {
                      correctedDeliveryDateDC = filterEnty.dcDeldateForDcMap.get(reportData.head.orderNumber.intValue()).getOrElse(SCCommonUtil.calLeadtimeCorrDelDateForDC(reportData.head.dcNumber, orderDate, reportData.head.deliveryDate))

                    } else {

                      correctedDeliveryDateDC = SCCommonUtil.calLeadtimeCorrDelDateForDC(reportData.head.dcNumber, filterEnty.ordDate, reportData.head.deliveryDate)

                    }
                  }
                }


                if (correctedDeliveryDateDC != null) {
                  hdr.setDeliveryDateHeader(proLoader.getKeyVal("delivery_date_header") + ": " + df.format(correctedDeliveryDateDC))

                  if (correctedDeliveryDateDC.before(orderDate))
                    hdr.setDeliveryDateHeader(proLoader.getKeyVal("delivery_date_header") + ": " + df.format(orderDate))
                } else
                  hdr.setDeliveryDateHeader(proLoader.getKeyVal("delivery_date_header") + ": " + df.format(deliveryDate))

                if (scSelFilEnty.mode.trim() == RootAppConstants.UPDATE_MODE_PRICE_QUANTITY && list.head.orderStatus == RootAppConstants.STATUS_DAT_UPD && list.head.oldDeliveryDate != null) {
                  val correctedOldDeliveryDateDC = SCCommonUtil.calLeadtimeCorrDelDate(actualParamConfig.considerSunLeadtimeCorr, Some(actualParamConfig.corrLeadtimeBBXD), list.head.oldDeliveryDate)
                  hdr.setOldDeliveryDateHeader(proLoader.getKeyVal("old_delivery_date_header") + ": " + df.format(correctedOldDeliveryDateDC))
                }
               }

                val companyAddress = new StringBuffer()

                if (companyAddrData.address != null)
                  companyAddress.append(companyAddrData.address)
                dfWithTime.setTimeZone(getCountryTimeZone)
                 if(filterEnty.isBBXDDSDSupplier==true){
                hdr.setdc_header(proLoader.getKeyVal("store_header"))
                }
                else{
                   hdr.setdc_header(proLoader.getKeyVal("dc_header"))
                }
                hdr.setPrintDateHeader(proLoader.getKeyVal("export_print_date") + ": " + dfWithTime.format(new Date()))
                hdr.setOrderDateHeader(proLoader.getKeyVal("order_date_header") + ": " + df.format(orderDate))
                hdr.setSupplierNumberHeader(proLoader.getKeyVal("supplier_number_header") + ": " + supplierNumber.toString())
                hdr.setSupplierName(supplier.supName)
                hdr.setSupplierStreetAddress(concatStringWithBlank(supplier.addressStreet, supplier.houseNumber))
                hdr.setSupplierCityAddress(concatStringWithBlank(supplier.postalCode, supplier.city))
                hdr.setUserName(companyAddrData.name)
                hdr.setUserStreetAddress(companyAddress.toString())
                hdr.setUserCityAddress(concatStringWithBlank(companyAddrData.zipCode, companyAddrData.city))
                hdr.setOrderHeading(orderHeading)
                hdr.setNotifyHeading(notifyHeading)
                hdr.setOrderUpdateHeader(orderUpdateHeading)
                hdr.setIsForeignSupplier(isForeignSupplier)

                if (supplier.comment != null && "".compareTo(supplier.comment) != 0)
                  hdr.setOrderComment(proLoader.getKeyVal("order_comment") + ": " + supplier.comment)

                if (list != null && !list.isEmpty()) {
                  if(filterEnty.isBBXDDSDSupplier==true){ 
                      
          val storeData = SCCommonUtil.findStoreAddressData( list.get(0).getStoreHierNo(), con)
           
          val slId = SCCommonUtil.findSL4StoreId(list.get(0).getStoreHierNo(), con)
         hdr.setDistributionCenterNumberAndSIDHeader(proLoader.getKeyVal("sl_number_store_id_header")+ ": " + (if (slId != 0) slId else scSelFilEnty.slNo) + "/" + list.get(0).getStoreSid())
         hdr.setDistributionCenterName(list.get(0).getStoreName())
                       
         hdr.setDistributionCenterStreetAddress(concatStringWithBlank(storeData.street, storeData.houseNumber))
         hdr.setDistributionCenterCityAddress(concatStringWithBlank(storeData.zipCode, storeData.city))
            //hdr.setOrderNumberHeader("Order-no." + ": " + filterEnty.ordNoInCondition) 
         if((list.get(0).getOrderNumber().toString().trim().length>=9))
          hdr.setStoreName("Order-no." + ": " +  list.get(0).getOrderNumber().toString().trim().takeRight(9))
          else
             hdr.setStoreName("Order-no." + ": " +  list.get(0).getOrderNumber())
           }
           else{
           
                  hdr.setStoreName(proLoader.getKeyVal("store_header") + ": " + list.get(0).getStoreName())
                  hdr.setOrderNumberHeader(proLoader.getKeyVal("order_number_header") + ": " + list.get(0).getOrderNumber())

                  val dcCommunications = scGlue.getDcInfo(list.get(0).getDcNumber())

                  if (dcCommunications != null && !dcCommunications.isEmpty()) {
                    val dcCommunication = dcCommunications.get(0)

                    if (dcCommunication.dcNo != null && !dcCommunication.dcNo.equals("0"))
                      hdr.setDistributionCenterNumberAndSIDHeader(proLoader.getKeyVal("dc_number_header") + ": "
                        + dcCommunication.supNo + " / " + proLoader.getKeyVal("dc_sid_header") + " "
                        + dcCommunication.dcNo)
                    else
                      hdr.setDistributionCenterNumberAndSIDHeader(proLoader.getKeyVal("dc_number_header") + ": " + dcCommunication.supNo)

                    hdr.setDistributionCenterName(dcCommunication.supName)
                    hdr.setDistributionCenterStreetAddress(concatStringWithBlank(dcCommunication.addressStreet, dcCommunication.houseNumber))
                    hdr.setDistributionCenterCityAddress(concatStringWithBlank(dcCommunication.postalCode, dcCommunication.city))
                    
                    if (RootApp.considerMRP) {
                       val sid = getSID(dcCommunication, con)
                       val strSuppRegNums = scGlue.getGSTStrSuppRegNos(reportData.head, supplier.supNo.toInt, sid, scSelFilEnty.deliveryDate, con)
                       hdr.setStoreGSTRegisterationNumber(proLoader.getKeyVal("gst_registeration_no") + ": " + (if (strSuppRegNums._1 == null) " " else strSuppRegNums._1))
                       hdr.setSupplierGSTRegisterationNumber(proLoader.getKeyVal("gst_registeration_no") + ": " + (if (strSuppRegNums._2 == null) " " else strSuppRegNums._2))
                 }
                  }
                  //Total amount calculation
           }
                  if (actualParamConfig.totAmtOnOrds && actualParamConfig.priceOnOrds) {
                    var totalOrderValue = JBigDecimal.ZERO
                    var totalForeignOrderValue = JBigDecimal.ZERO

                    for (vo <- list) {
                      if (vo.getBundleQuantity() != null && vo.getActualBuyingPrice() != null) {
                        totalOrderValue = totalOrderValue.add(vo.getBundleQuantity().multiply(vo.getActualBuyingPrice()))
                        if (vo.getForeignBuyingPrice() != null && vo.getForeignBuyingPrice().compareTo(JBigDecimal.ZERO) >= 0)
                          totalForeignOrderValue = totalForeignOrderValue.add(vo.getBundleQuantity().multiply(vo.getForeignBuyingPrice()))
                      }
                    }
                    //QC 22848 Total Order Value on Reports to be shown in Update mode with a different label
                    /**
                     * 1EGT170754 - UFM MCC PL - Supplier order updates in one step changed as Total Order Value on Reports to be
                     *   shown in Update mode with a different label based on operation user selected either Send Update or Send Update for all Articles
                     */
                    ((scSelFilEnty.mode.trim() == RootAppConstants.UPDATE_MODE_PRICE_QUANTITY) & !scSelFilEnty.isReportForAllArticles) match {

                      case true => {
                        hdr.setTotalOrderValue(proLoader.getKeyVal("totalUpdatedAmount") + " " + supplierCurrencyInfo.localeCurrency + " "
                          + FormaterUtil.getFormattedNumberAsString(totalOrderValue, 2, country))

                        if (actualParamConfig.printForeignCurr && supplierCurrencyInfo.localeCurrency.compareTo(supplierCurrencyInfo.foreignCurrency) != 0) {
                          hdr.setTotalForeignOrderValue(proLoader.getKeyVal("totalUpdatedForeignAmount") + " "
                            + supplierCurrencyInfo.foreignCurrency + " "
                            + FormaterUtil.getFormattedNumberAsString(totalForeignOrderValue, 2, country))
                        }
                      }
                      case _ => {
                        hdr.setTotalOrderValue(proLoader.getKeyVal("totalAmount") + " " + supplierCurrencyInfo.localeCurrency + " "
                          + FormaterUtil.getFormattedNumberAsString(totalOrderValue, 2, country))

                        if (actualParamConfig.printForeignCurr && supplierCurrencyInfo.localeCurrency.compareTo(supplierCurrencyInfo.foreignCurrency) != 0) {
                          hdr.setTotalForeignOrderValue(proLoader.getKeyVal("totalForeignAmount") + " "
                            + supplierCurrencyInfo.foreignCurrency + " "
                            + FormaterUtil.getFormattedNumberAsString(totalForeignOrderValue, 2, country))
                        }
                      }
                    }
                  }
                }
                //list.sortWith((oa1, oa2) => SCComparators.compare(oa1, oa2) < 0)
                Collections.sort[OrderArticleEntity](list, SCComparators)
                gen.addDataModelReflector(getDataModelReflector(list.toList, hdr, "BBXDRUSHOrderNotifyUpdate"))
              }
              /*****************************/
              // "Normal" supplier (not PAXD)
            } else {
              hdr = new HeaderDataReflector()
              //reportData.sortWith((oa1, oa2) => SCComparators.compare(oa1, oa2) < 0)
              Collections.sort[OrderArticleEntity](reportData, SCComparators)
              /*20131406:1EGT139129 - Order Maintenance*/
              reportData.foreach(ordArtVo => {
                if (ordArtVo.getArtStatus() != null && (ordArtVo.getArtStatus().equalsIgnoreCase(RootAppConstants.STATUS_PRE_ORDER_ART_PRE_DEL_UPDATED) || (ordArtVo
                  .getArtStatus().equalsIgnoreCase("DELETED")))) {
                  ordArtVo.setNewText(proLoader.getKeyVal("delText"))
                } else if (ordArtVo.getArtStatus() != null
                  && (ordArtVo.getArtStatus().equalsIgnoreCase(RootAppConstants.STATUS_PRE_ORDER_ART_ADD_UPDATED) || (ordArtVo
                    .getArtStatus().equalsIgnoreCase("ADDED")))) {
                  ordArtVo.setNewText(proLoader.getKeyVal("addText"))
                } else
                  ordArtVo.setNewText(proLoader.getKeyVal("newText"))
              })

              if (reportData != null && !reportData.isEmpty()) {
                //EGT 78297 ***************
                /*QC 21284 Fixed : Reports were failing when  there is  no order date  */
                if (orderDate == null) orderDate = reportData.get(0).getOrderDate()
                if (scSelFilEnty != null)
                  correctedDeliveryDateDC = scSelFilEnty.corrDelDateDC
                   if (correctedDeliveryDateDC == null){
                 if (scSelFilEnty.parentView.equals(RootAppConstants.SUPPLIER_ASSIGNMENT_VIEW)||(scSelFilEnty.ordType.equals(RootAppConstants.RUSH_TYP))&& (! scSelFilEnty.parentView.equals( RootAppConstants.FILE_UPLOAD_RUSH_ORDER))) {
                    correctedDeliveryDateDC = filterEnty.dcDeldateForDcMap.get(reportData.head.dcNumber)
                      .getOrElse(SCCommonUtil.calLeadtimeCorrDelDateForDC(reportData.head.dcNumber, orderDate, reportData.head.deliveryDate))
                  } else{
                  
                    if (scSelFilEnty.ordType.equals(RootAppConstants.RUSH_TYP_UPDT) || scSelFilEnty.ordType.equals(RootAppConstants.BBXD_TYP_UPDT)||( scSelFilEnty.parentView.equals( RootAppConstants.FILE_UPLOAD_RUSH_ORDER))) {
                      correctedDeliveryDateDC = filterEnty.dcDeldateForDcMap.get(reportData.head.orderNumber.intValue())
                        .getOrElse(SCCommonUtil.calLeadtimeCorrDelDateForDC(reportData.head.dcNumber, orderDate, reportData.head.deliveryDate))

                    }
                    else{
                  correctedDeliveryDateDC = SCCommonUtil.calLeadtimeCorrDelDate(actualParamConfig.considerSunLeadtimeCorr, Some(actualParamConfig.corrLeadtimeBBXD), reportData.head.deliveryDate)
                    }
                  }}
                if (correctedDeliveryDateDC != null) {
                  hdr.setDeliveryDateHeader(proLoader.getKeyVal("delivery_date_header") + ": " + df.format(correctedDeliveryDateDC))

                  if (correctedDeliveryDateDC.before(orderDate))
                    hdr.setDeliveryDateHeader(proLoader.getKeyVal("delivery_date_header") + ": " + df.format(orderDate))
                } else
                  hdr.setDeliveryDateHeader(proLoader.getKeyVal("delivery_date_header") + ": " + df.format(reportData.head.deliveryDate))

                if (scSelFilEnty.mode.trim() == RootAppConstants.UPDATE_MODE_PRICE_QUANTITY && reportData.head.orderStatus == RootAppConstants.STATUS_DAT_UPD && reportData.head.oldDeliveryDate != null) {
                  val correctedOldDeliveryDateDC = SCCommonUtil.calLeadtimeCorrDelDate(actualParamConfig.considerSunLeadtimeCorr, Some(actualParamConfig.corrLeadtimeBBXD), reportData.head.oldDeliveryDate)
                  hdr.setOldDeliveryDateHeader(proLoader.getKeyVal("old_delivery_date_header") + ": " + df.format(correctedOldDeliveryDateDC))
                }

                val companyAddress = new StringBuffer()

                if (companyAddrData.address != null)
                  companyAddress.append(companyAddrData.address)
                dfWithTime.setTimeZone(getCountryTimeZone)

                hdr.setPrintDateHeader(proLoader.getKeyVal("export_print_date") + ": " + dfWithTime.format(new Date()))
                hdr.setOrderDateHeader(proLoader.getKeyVal("order_date_header") + ": " + df.format(orderDate))
                hdr.setSupplierNumberHeader(proLoader.getKeyVal("supplier_number_header") + ": " + supplierNumber.toString())
                hdr.setSupplierName(supplier.supName)
                hdr.setSupplierStreetAddress(concatStringWithBlank(supplier.addressStreet, supplier.houseNumber))
                hdr.setSupplierCityAddress(concatStringWithBlank(supplier.postalCode, supplier.city))
                hdr.setUserName(companyAddrData.name)
                hdr.setUserStreetAddress(companyAddress.toString())
                hdr.setUserCityAddress(concatStringWithBlank(companyAddrData.zipCode, companyAddrData.city))
                hdr.setOrderHeading(orderHeading)
                hdr.setNotifyHeading(notifyHeading)
                hdr.setOrderUpdateHeader(orderUpdateHeading)
                hdr.setIsForeignSupplier(isForeignSupplier)

                if (supplier.comment != null && "".compareTo(supplier.comment) != 0)
                  hdr.setOrderComment(proLoader.getKeyVal("order_comment") + ": " + supplier.comment)
                   if(scSelFilEnty.isBBXDDSDSupplier&&(reportData.get(0).getOrderNumber().toString().trim().length>=9))
                hdr.setOrderNumberHeader(proLoader.getKeyVal("order_number_header") + ": " + reportData.get(0).getOrderNumber().toString().trim().takeRight(9))
                else
                hdr.setOrderNumberHeader(proLoader.getKeyVal("order_number_header") + ": " + reportData.get(0).getOrderNumber())
                /*20131406:1EGT139129 - Order Maintenance*/
                if (filterEnty.isResendOnly) {
                  hdr.setOrderStatus(proLoader.getKeyVal("order_status_header") + ": " + proLoader.getKeyVal("resendText"))
                } else if (reportData.get(0).getOrderStatus() != null
                  && reportData.get(0).getOrderStatus().equalsIgnoreCase(RootAppConstants.STATUS_PRE_ORDER_ART_PRE_DEL_UPDATED)) {
                  hdr.setOrderStatus(proLoader.getKeyVal("order_status_header") + ": " + proLoader.getKeyVal("delText"))
                } else if (reportData.get(0).getOrderStatus() != null
                  && reportData.get(0).getOrderStatus().equalsIgnoreCase(RootAppConstants.STATUS_PRE_ORDER_EXPORTED)) {
                  hdr.setOrderStatus(proLoader.getKeyVal("order_status_header") + ": " + proLoader.getKeyVal("updText"))
                }
                /* 1EGT 139129 - End*/

                val dcCommunications = scGlue.getDcInfo(reportData.head.getDcNumber())

                if (dcCommunications != null && !dcCommunications.isEmpty()) {
                  val dcCommunication = dcCommunications.head

                  if (dcCommunication.dcNo != null && !dcCommunication.dcNo.equals("0"))
                    hdr.setDistributionCenterNumberAndSIDHeader(proLoader.getKeyVal("dc_number_header") + ": "
                      + dcCommunication.supNo + " / " + proLoader.getKeyVal("dc_sid_header") + " "
                      + dcCommunication.dcNo)
                  else
                    hdr.setDistributionCenterNumberAndSIDHeader(proLoader.getKeyVal("dc_number_header") + ": " + dcCommunication.supNo)

                  hdr.setDistributionCenterName(dcCommunication.supName)
                  hdr.setDistributionCenterStreetAddress(concatStringWithBlank(dcCommunication.addressStreet, dcCommunication.houseNumber))
                  hdr.setDistributionCenterCityAddress(concatStringWithBlank(dcCommunication.postalCode, dcCommunication.city))

                   if (RootApp.considerMRP) {
                   val sid = getSID(dcCommunication, con)
                   val strSuppRegNums = scGlue.getGSTStrSuppRegNos(reportData.head, supplier.supNo.toInt, sid, scSelFilEnty.deliveryDate, con)
                   hdr.setStoreGSTRegisterationNumber(proLoader.getKeyVal("gst_registeration_no") + ": " + (if (strSuppRegNums._1 == null) " " else strSuppRegNums._1))
                   hdr.setSupplierGSTRegisterationNumber(proLoader.getKeyVal("gst_registeration_no") + ": " + (if (strSuppRegNums._2 == null) " " else strSuppRegNums._2))
                 }
                
                }
                //Total amount calculation
                if (actualParamConfig.totAmtOnOrds && actualParamConfig.priceOnOrds) {
                  var totalOrderValue = JBigDecimal.ZERO
                  var totalForeignOrderValue = JBigDecimal.ZERO

                  for (vo <- reportData) {
                    if (vo.getBundleQuantity() != null && vo.getActualBuyingPrice() != null) {
                      totalOrderValue = totalOrderValue.add(vo.getBundleQuantity().multiply(vo.getActualBuyingPrice()))

                      if (vo.getForeignBuyingPrice() != null && vo.getForeignBuyingPrice().compareTo(JBigDecimal.ZERO) >= 0)
                        totalForeignOrderValue = totalForeignOrderValue.add(vo.getBundleQuantity().multiply(
                          vo.getForeignBuyingPrice()))
                    }
                  }
                  //QC 22848 Total Order Value on Reports to be shown in Update mode with a different label
                  /**
                   * 1EGT170754 - UFM MCC PL - Supplier order updates in one step changed as Total Order Value on Reports to be
                   *   shown in Update mode with a different label based on operation user selected either Send Update or Send Update for all Articles
                   */
                  ((scSelFilEnty.mode.trim() == RootAppConstants.UPDATE_MODE_PRICE_QUANTITY) & !scSelFilEnty.isReportForAllArticles) match {

                    case true => {
                      hdr.setTotalOrderValue(proLoader.getKeyVal("totalUpdatedAmount") + " " + supplierCurrencyInfo.localeCurrency + " "
                        + FormaterUtil.getFormattedNumberAsString(totalOrderValue, 2, country))

                      if (actualParamConfig.printForeignCurr && supplierCurrencyInfo.localeCurrency.compareTo(supplierCurrencyInfo.foreignCurrency) != 0) {
                        hdr.setTotalForeignOrderValue(proLoader.getKeyVal("totalUpdatedForeignAmount") + " "
                          + supplierCurrencyInfo.foreignCurrency + " "
                          + FormaterUtil.getFormattedNumberAsString(totalForeignOrderValue, 2, country))
                      }
                    }
                    case _ => {
                      hdr.setTotalOrderValue(proLoader.getKeyVal("totalAmount") + " " + supplierCurrencyInfo.localeCurrency + " "
                        + FormaterUtil.getFormattedNumberAsString(totalOrderValue, 2, country))

                      if (actualParamConfig.printForeignCurr && supplierCurrencyInfo.localeCurrency.compareTo(supplierCurrencyInfo.foreignCurrency) != 0) {
                        hdr.setTotalForeignOrderValue(proLoader.getKeyVal("totalForeignAmount") + " "
                          + supplierCurrencyInfo.foreignCurrency + " "
                          + FormaterUtil.getFormattedNumberAsString(totalForeignOrderValue, 2, country))
                      }
                    }
                  }
                }
              } //End of reportData check
              gen.addDataModelReflector(getDataModelReflector(reportData.toList, hdr, "BBXDRUSHOrderNotifyUpdate"))
            }
          })
        } //End of the  prepareReportDataList

      })
//      log.info("Could not fetch the information for the suppliers " + suppLst.mkString(","))
      if (!suppLst.isEmpty & returnMessageList != null)
        returnMessageList.+=("Could not fetch the information for the suppliers " + suppLst.mkString(","))
      gen.run(reportType)
      log.info("End: BBXD and RUSH order notify update document According to what type of document" + getLogDuration(startTime))
    } catch {
      case e: Exception => {
        log.error("buildBBXDRUSHOrderNotifyUpdateDocument() has failed",e)
        if (!suppLst.isEmpty) throw new Exception("Could not fetch the information for the suppliers " + suppLst.mkString(","))
        else throw e

        if (returnMessageList != null)
          returnMessageList.+=(proLoader.getKeyVal("error_exporting_data") + ": " + e.getMessage())
      }
    }
    returnMessageList
  }

  /**  Build Quantity Change Excel Document */

  def buildQuantityChangeExcelDocument(documentType: Int, orderArticles: ListBuffer[OrderArticleEntity], scEnty: SCEntity): Array[Byte] = {
    var output: Array[Byte] = null
    try {
      log.info("Start: ScOpreationHandler Build Quantity Change Excel Document"); val startTime = getLogTime
      val bos = new ByteArrayOutputStream()
      //var gen: ReportGenerator = null

      val gen = documentType match {
        case RootAppConstants.PRE_ORDER_DISTRIBUTION_UPDATE_DOCUMENT => new ReportGenerator("QuantityChangeReport_Pred.xml", locale, bos)
        case (RootAppConstants.BBXD_ORDER_UPDATE_DOCUMENT | RootAppConstants.RUSH_ORDER_UPDATE_DOCUMENT) => new ReportGenerator("QuantityChangeReport.xml", locale, bos)
      }

      gen.addResource("net.metrosystems.base.web.config.reports")
      gen.addResource("net.metrosystems.base.web.config.reports", new Locale("en", "US"))
      if (documentType == RootAppConstants.PRE_ORDER_DISTRIBUTION_UPDATE_DOCUMENT && filterEnty.isDeliveryDateUpdate) gen.add("showOldDeliveryDate", true)

      val hdr = new HeaderDataReflector()
      hdr.setDistributionCenterNumber(scEnty.supNo.toString)
      //Hdr.setDistributionCenterName(distributionCenterName)

      val groupedArticles = new TreeMap[OrderArticleEntity, ListBuffer[OrderArticleEntity]](SCComparators)

      // Gruppieren der Daten
      for (oa <- orderArticles) {
        if (groupedArticles.containsKey(oa)) {
          val artList = groupedArticles.get(oa)
          artList.add(oa)
        } else {
          val artList = ListBuffer[OrderArticleEntity]()
          val vo = UFMUtils.deepCopy(oa)
          vo.setActualQuantity(new JBigDecimal(0))
          artList.add(oa)
          groupedArticles.put(vo, artList)
        }
      }
      // Sortierte Modelle f. Excel bauen
      val keys = groupedArticles.keySet()
      for (orderArticleVO <- keys) {
        val storeDataList = groupedArticles.get(orderArticleVO)
        for (oa3 <- storeDataList) {
          val act = orderArticleVO.getActualQuantity()
          orderArticleVO.setActualQuantity(act.add(oa3.getActualQuantity()))
        }

        val ele = ListBuffer[OrderArticleEntity]()
        ele.add(orderArticleVO)
        gen.addDataModelReflector(getDataModelReflector(ele.toList, hdr, "REP1"))
        storeDataList.sortWith((a, b) => (a.storeNumber.compareTo(b.storeNumber) < 0))
        gen.addDataModelReflector(getDataModelReflector(storeDataList.toList, hdr, "REP2"))
      }
      gen.run(ReportType.XLS)
      output = new Array[Byte](bos.size())
      output = bos.toByteArray()
      bos.close()
      log.info("End: SCOpreationHandler Build Quantity Change Excel Document " + getLogDuration(startTime))
    } catch {
      case e: Exception => log.error("buildQuantityChangeExcelDocument creation faild due to : " ,e)
    }
    output
  }

  

  /**
   * prepares and returns ReportGenarator used by Report Framework
   */
  def getReportGeneration(rptDescName: String, rd: ReportDescription): ReportGenerator = {
    val gen = new ReportGenerator(rptDescName, locale, new ReportsOutputStream(rd))
    gen.addResource("net.metrosystems.base.web.config.reports")
    gen.addResource("net.metrosystems.base.web.config.reports", new Locale("en", "US"))
    gen
  }

  /**
   * prepares and returns DataModelReflector used by Report Framework
   */
  def getDataModelReflector[T](reportData: List[T], hdr: HeaderDataReflector, repName: String): DataModelReflector[T] = {
    val dmr = new DataModelReflector[T](reportData.toList, repName)
    dmr.addAdditionalProperties(hdr)
    dmr
  }

  /** Remove Special Character from project Name*/
  def removeSpeChar4ProName(proName: String): String = {
    proName.replace("/", "")
    proName.replace("?", "")
    proName.replace(":", "")
    proName.replace("*", "")
    proName.replace("<", "")
    proName.replace(">", "")
    proName

  }

  /**  Concating String with Blank*/

  def concatStringWithBlank(s1: String, s2: String): String = {
    val stringBuffer = new StringBuffer()
    if (s1 != null) {
      stringBuffer.append(s1)
      stringBuffer.append(" ")
    }
    if (s2 != null) stringBuffer.append(s2)
    stringBuffer.toString()
  }

  /**Get CountryTimeZone*/
  def getCountryTimeZone = TimeZone.getTimeZone(RootApp.timeZone)

  /** Set The MD  Article search for Information Report*/
  def setMDArticleAddleInfo4SearchRep(orderArticles: ListBuffer[OrderArticleEntity], con: Connection) = {
    /**1EGT151323 - ES MCC UFM Online article description*/
    (RootApp.articleOnline.equalsIgnoreCase(RootAppConstants.OPTION_YES)) match {
      case true => {
        orderArticles.nonEmpty match {
          case true => {
            val mdArts = RootApp.proxyMD.getArticleInfoMap().values.toList
            orderArticles.foreach(ele => {
              val enty = mdArts.filter(_.avg == ele.avg)
              enty.nonEmpty match {
                case true => {
                  val mdArt = enty.head
                  ele.setArticleDescription(mdArt.articleDescription)
                  ele.setVariantDescription(mdArt.varDescription)
                }
                case false => /* Do nothing*/
              }
            })
          }
          case _ => /* Do nothing*/
        }
      }
      case _ => /* Do nothing*/
    }
  }

  def createSplitOrd(): ListBuffer[Long] = scGlue.createSplitOrd()
  
  
   def getSuppDcForOrders(orderNums:String,suppNo:Long):  List[(Long, Int)] = {
      var con:Connection = null
      var suppDcList=List[(Long,Int)]()
       try {
         con = RootApp.datasource.getConnection()
           
        val pstmt = con.prepareStatement("select distinct lief_nr, lager_lief_nr from zb_bestellung where bestell_nr in ("+orderNums+") and lief_nr=? ")
       
        pstmt.setInt(1,suppNo.toInt)
        
        val rs = pstmt.executeQuery()
        while(rs.next)
        {
          val suppNo=rs.getLong("lief_nr")
          val dcNo=rs.getInt("lager_lief_nr")
          suppDcList =(suppNo,dcNo) :: suppDcList
       }
         if(rs!=null)
          rs.close();
        if(pstmt!=null)
          pstmt.close()
    }catch{
   
      case sqlE: SQLException => {
        log.error("  unable to load getSuppDcForOrders  due to sql exception", sqlE)

      }
      case e: Throwable => {
        log.error(" failed to getSuppDcForOrders ", e)

      }

    
    }
    finally {
      if (con != null) con.close()
    } //end of try       
  suppDcList
   } //end of getSuppDcForOrders
  
   /* to get SID */
  def getSID(dcCommunication: SCEntity, con: Connection): Int = {
    var sid: Int = 0
    var dcHierlfd: Int = 0
    var prst: PreparedStatement = null
    var prstmt: PreparedStatement = null
    try {
      /* to get dc_hier_lfd & SID value*/
      prst = con.prepareStatement(scGlue.dcHierLfdQury)
      prst.setInt(1, dcCommunication.supNo.toInt)
      val rs = prst.executeQuery()
      if (rs.next) {
        dcHierlfd = rs.getInt("hier_lfd_dc")
      }
      if (rs != null) rs.close()
      if (dcHierlfd != 0) {
        prstmt = con.prepareStatement(scGlue.sidQuery)
        prstmt.setInt(1, dcHierlfd)
        val resultSet = prstmt.executeQuery()
        if (resultSet.next) {
          sid = resultSet.getInt("bkz")
        }
        if (resultSet != null) resultSet.close()
      }
    } catch {
      case sqlE: SQLException => {
        log.error("get hier_lfd_dc & get sid failed:", sqlE)
        throw sqlE
      }
      case e: Exception => {
        log.error("get hier_lfd_dc & get sid failed:", e)
        throw e
      }
    } finally {
      if (prst != null) prst.close()
      if (prstmt != null) prstmt.close()
    }
    sid
  }
  
  
  
  def runReport(desc: ReportDescription): Unit = {
    var outputStream: ReportsOutputStream = null
    var con:Connection =null
    try {
      con = RootApp.datasource.getConnection()
      log.info("Start: ScOpreationHandler Run Report with Report Description"); //val startTime = getLogTime

      var returnMessageList = desc.props.get("MESSAGES").get.asInstanceOf[ListBuffer[String]]
      val documentType = desc.props.get("TYPE").get.asInstanceOf[Int]

      //val actualParamConfig = SCCommonUtil.getSteeringAndOrdRptsParams(con)
      val country = SCCommonUtil.findCountry(con)
      val companyAddressData = SCCommonUtil.findCompanyInfo(con)
      val scSelFilEnty = desc.props.get("PARAMETERVO").get.asInstanceOf[SCFilterEntity]

      if (documentType == RootAppConstants.BBXD_ORDER_DOCUMENT || documentType == RootAppConstants.BBXD_ORDER_NOTIFY_DOCUMENT
        || documentType == RootAppConstants.RUSH_ORDER_DOCUMENT || documentType == RootAppConstants.RUSH_ORDER_NOTIFY_DOCUMENT
        || documentType == RootAppConstants.BBXD_ORDER_UPDATE_DOCUMENT || documentType == RootAppConstants.RUSH_ORDER_UPDATE_DOCUMENT) {

        val selectedSuppliers = desc.props.get("SUPPLIERS").get.asInstanceOf[ListBuffer[SCEntity]]

        outputStream = new ReportsOutputStream(desc)
        returnMessageList = buildBBXDRUSHOrderNotifyUpdateDocument(documentType, selectedSuppliers, outputStream, scSelFilEnty, ReportType.PDF, country, companyAddressData, actualParamConfig, con, returnMessageList)

      } 
      else if (documentType == RootAppConstants.PRE_ORDER_DOCUMENT || documentType == RootAppConstants.PRE_ORDER_NOTIFY_DOCUMENT
        || documentType == RootAppConstants.PRE_ORDER_NOTIFY_DOCUMENT_OM || documentType == RootAppConstants.PRE_ORDER_UPDATE_DOCUMENT) {

        val selectedSuppliers = desc.props.get("SUPPLIERS").get.asInstanceOf[ListBuffer[SCEntity]]
        outputStream = new ReportsOutputStream(desc)

        if (scSelFilEnty.parentView == RootAppConstants.OM_ORDER_VIEW_PREORDER)
          returnMessageList = buildStockOrderNotifyUpdateDocument(documentType, selectedSuppliers, outputStream, scSelFilEnty, true, ReportType.PDF, country, companyAddressData, actualParamConfig, con, returnMessageList)
        else
          returnMessageList = buildStockOrderNotifyUpdateDocument(documentType, selectedSuppliers, outputStream, scSelFilEnty, false, ReportType.PDF, country, companyAddressData, actualParamConfig, con, returnMessageList)
      } else if (documentType == RootAppConstants.DSD_ORDER_DOCUMENT || documentType == RootAppConstants.DSD_ORDER_NOTIFY_DOCUMENT) {
        val selectedSupplier = desc.props.get("SUPPLIERS").get.asInstanceOf[SCEntity]
        outputStream = new ReportsOutputStream(desc)
        returnMessageList = buildDSDOrderNotifyDocument(documentType, selectedSupplier, outputStream, scSelFilEnty, ReportType.PDF, country, companyAddressData, actualParamConfig, con, returnMessageList)

        if (documentType == RootAppConstants.DSD_ORDER_DOCUMENT && (returnMessageList == null || returnMessageList.size() < 1)) {
          // val selectedOrder = dsdSelectedOrderMap.get(scSelFilEnty.supNo.toString() + scSelFilEnty.sid.toString() + scSelFilEnty.deliveryDate.toString())
          val selectedOrder = dsdOrderArticleMap.get(scSelFilEnty.supNo.toString() + scSelFilEnty.sid.toString() + scSelFilEnty.deliveryDate.toString())
          selectedOrder.isDefined match {
            //case true => scGlue.DSDGlue.updateOrderDate(selectedOrder.get.orderNumber.toBigInteger(), con)
            case true => scGlue.DSDGlue.updateOrderDate(new JBigInteger(filterEnty.ordNoInCondition), con)
            case false => log.error("Select Order is not Found in runReport method of SCOperation handler")
          }
        }
      }
      log.info("runreport stop in Supplier Communication")
    } catch {
      case e: Exception => {
        log.error("runReport has failed")
        throw e
      }
    } finally {
      if (con != null) con.close()
      if (outputStream != null) {
        try {
          outputStream.close()
        } catch {
          case e: IOException => {
            log.error("runReport has failed")
            throw e
          }
        }
      }
    }
  }
  
}