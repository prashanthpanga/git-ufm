package net.metrosystems.ufm.preorderingDistribution

import java.sql.Connection
import java.sql.SQLException
import java.util.Date
import scala.annotation.serializable
import scala.collection.JavaConversions.bufferAsJavaList
import scala.collection.mutable.HashMap
import scala.collection.mutable.ListBuffer
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.markup.html.image.Image
import org.apache.wicket.request.mapper.parameter.PageParameters
import org.apache.wicket.request.resource.ContextRelativeResource

import net.metrosystems.base.util.DateUtil
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.RootApp
import net.metrosystems.base.web.RootAppConstants
import net.metrosystems.base.web.RootWebpage
import net.metrosystems.base.web.session.RootSession
import net.metrosystems.ufm.common.masterdata.AssortmentEntity
import net.metrosystems.ufm.preorderingDistribution.comp.PreOrderSupplierAssignArtPanel
import net.metrosystems.ufm.preorderingDistribution.comp.PreOrderYellowPanel
import net.metrosystems.ufm.preorderingDistribution.entity.PreOrderArticleInfo
import net.metrosystems.ufm.preorderingDistribution.entity.PreOrderDelDatePeriodInfo
import net.metrosystems.ufm.preorderingDistribution.entity.PreOrderDistributionGlue
import net.metrosystems.ufm.preorderingDistribution.entity.PreOrderExport
import net.metrosystems.ufm.preorderingDistribution.entity.PreOrderExportEntity
import net.metrosystems.ufm.preorderingDistribution.entity.PreOrderOperations
import net.metrosystems.ufm.preorderingDistribution.entity.PreOrderSelFilterEntity
import net.metrosystems.ufm.preorderingDistribution.entity.PreOrderStoreCapturingEntity
import javax.servlet.http.HttpServletResponse
import org.apache.wicket.request.IRequestHandler
import org.apache.wicket.request.IRequestCycle
import java.util.Locale
import java.text.NumberFormat
import net.metrosystems.ufm.preorderingDistribution.entity.PreOrderReportDataGlue
import net.metrosystems.ufm.preorderingDistribution.entity.PreOrderReportDataEntity
import net.metrosystems.ufm.preorderingDistribution.entity.PreOrderDefinitionEntity
import net.metrosystems.ufm.preorderingDistribution.comp.PreOrderDefinitionPanel
import java.text.SimpleDateFormat

class PreOrderingDistScreen(val pageParameters: PageParameters = new PageParameters()) extends RootWebpage(pageParameters) {
  def pageCaption: String = getKeyVal("pre_ordering_dist_screen")
  def content(): String = { "PreOrderingDistScreen" }
  var filterImg = false
  var isAtrtOrderable = false
  var isdeldayOrderable = false
  var isDefBlockVisible = false
  var isArtBlcokVisible = false
  var selectedDefTabIndex=0L
  
  var status = ""
  var isSelectedDef: PreOrderDefinitionEntity = null
  val assrtProdutMap = new HashMap[String, Int]
  var lbPFArtList = ListBuffer[PreOrderArticleInfo]()
  var defLb =  ListBuffer[PreOrderDefinitionEntity]()
  /** Get the list of available Assortments  w.r.t user rights from the database */
  val assrtdbList: List[AssortmentEntity] = rootSession.userAssortments
  val session = getSession().asInstanceOf[RootSession]
  val od = session.dateFormat format new Date(System.currentTimeMillis())
  var od1 = session.dateFormat format (DateUtil.getNextDayDate())
  val preOrderGlue = new PreOrderDistributionGlue()
  val preOrderOperations = new PreOrderOperations()
  var PreOrderExport: PreOrderExport = null
  var cot=""
  var defId=0L
  def getPreOrderExport(): PreOrderExport = {
    if (PreOrderExport == null) PreOrderExport = new PreOrderExport(this)
    PreOrderExport
  }
  

  lazy val pageParams = loadPageParams

  for (assortment <- assrtdbList) {
    assrtProdutMap += (assortment.assrtName) -> assortment.projektID
  } //end of assortment list 
  var tempFltrEnty: PreOrderSelFilterEntity = null
  def loadPageParams = {
    /** Initial values (puar and valid from) assigned to PMYellow panel */
    
    (!pageParameters.get("paramPUAR").isNull) match {
      case true => rootPageParameters.set("paramPUAR", pageParameters.get("paramPUAR").toString)
      case false => {
        val selPuarOpt = rootSession.capture.get(rootSession.sel_puar)
        val selPuar = (selPuarOpt != None) match {
          case true  => checkEksg(selPuarOpt.get.asInstanceOf[Int])
          case false => rootSession.getEksg()
        }
        val saPuarSet = assrtdbList.sortWith((a, b) => a.puar < b.puar).groupBy(_.puar).keySet
        rootPageParameters.set("paramPUAR", saPuarSet.contains(selPuar) match {
          case true => selPuar
          case _    => (saPuarSet.size >= 1) match { case true => saPuarSet.head; case false => 0 }
        })
      }
    }
    
    var selAssort = if (rootSession.capture.get(rootSession.sel_assort).isDefined) rootSession.capture.get(rootSession.sel_assort).get
    rootPageParameters.set("paramAssortment", selAssort)
    rootPageParameters.set("paramSalesPeriod", if (!pageParameters.get("paramSalesPeriod").isNull()) pageParameters.get("paramSalesPeriod").toString() else "")
    rootPageParameters.set("paramCapturePeriod", if (!pageParameters.get("paramCapturePeriod").isNull()) pageParameters.get("paramCapturePeriod").toString() else "")
    rootPageParameters.set("paramSalesDesc", if (!pageParameters.get("paramSalesDesc").isNull()) pageParameters.get("paramSalesDesc").toString() else "")
    rootPageParameters.set("paramStatus", if (!pageParameters.get("paramStatus").isNull()) pageParameters.get("paramStatus").toString() else "")
    rootPageParameters.set("paramDefId", if (!pageParameters.get("paramDefId").isNull()) pageParameters.get("paramDefId").toString() else "")

    // rootPageParameters.set("paramOnlyZero", if (!pageParameters.get("prmZeroQtyCheck").isNull()) pageParameters.get("prmZeroQtyCheck").toBoolean() else false)
    
    /* Capture the selected puar and set it to session * */
    val testxy = pageParameters.get("paramPUAR")
    val selPuarStrValue = rootPageParameters.get("paramPUAR")
     rootSession.capture.put(rootSession.sel_puar, (selPuarStrValue.isNull()) match {
       case true => rootSession.getEksg(); 
        case false => (selPuarStrValue.toString().toInt) })
        
    /* Capture the selected assortment and set it to session * */
     val selAssortStrValue = rootPageParameters.get("paramAssortment")
     val reqAssortment = (selAssortStrValue.isNull()) match {
        case true => ""
        case false => selAssortStrValue.toString()
      }
      rootSession.capture.put(rootSession.sel_assort, reqAssortment)
      //val selPuarOpt = rootSession.capture.get(rootSession.sel_puar)
    
    rootPageParameters
  } //end of determinePageParam 

  // var suppAssignGlue = new MultiSupplierAssignGlue()

  val df = rootSession.dateFormat

  /** To decide whether the search results need to be shown or not */
  var showData = false;

  /** Yellow Panel --Button Panel and Empty image */
  var yelPanel: PreOrderYellowPanel = null
  def yellowPanel = getYellowPanel
  def getYellowPanel(): PreOrderYellowPanel = {
    if (yelPanel == null) { yelPanel = new PreOrderYellowPanel("yellowPanel", pageParams, this) }
    yelPanel
  } //end getYellowpanel

  var btnPanel: PreOrderButtonPanel = null
  def buttonPanel = getButtonPanel
  def getButtonPanel: PreOrderButtonPanel = {
    if (btnPanel == null) { btnPanel = new PreOrderButtonPanel("buttonPanel", this) }
    btnPanel
  } //end getButtonPanel

  val img = new Image("empty", new ContextRelativeResource("/img/emptySet.png"))
  img.setVisible(!showData)
  this.add(img)

  /**create Glue object with selected filter entity*/

  /**
   * Switch webmarkupcontainer's On/Off
   */
  def setVisibilityStatus(): Unit = {
    (defLb.size == 0) match {
      case true =>
        isDefBlockVisible = false
        isArtBlcokVisible = false
        img.setVisible(true)
      case false =>
        isDefBlockVisible = true
       img.setVisible(!isDefBlockVisible)
    showDataDefWmc.setVisible(isDefBlockVisible)
    }
 }
//end of setVisibilityStatus

  /**
   * To get the filter entity
   */
  def getSelFilterEntity(): Option[PreOrderSelFilterEntity] = {
    var entity: Option[PreOrderSelFilterEntity] = None
    /** main filter criteria */
    var prmPuar = pageParameters.get("paramPUAR").toString()
    var prmAssortment = pageParameters.get("paramAssortment").toString()
    var paramSalesDesc = pageParameters.get("paramSalesDesc").toString()
    var paramSalesPeriod = pageParameters.get("paramSalesPeriod").toString()
    var paramCapturePeriod = pageParameters.get("paramCapturePeriod").toString()
    var paramEksg = pageParameters.get("paramEksg").toString()
    var paramProjId =  pageParameters.get("paramProjId").toString()
    var paramStatus = pageParameters.get("paramStatus").toString()
    var paramDefId = pageParameters.get("paramDefId").toString()

    if(paramSalesDesc!=null && !paramSalesDesc.isEmpty()) paramSalesDesc=paramSalesDesc.replace("'","")

    /** create filter panel with selected data */
    entity = Some(PreOrderSelFilterEntity(
      if (prmPuar != null) prmPuar.toInt else 0,
      prmAssortment,
      paramSalesPeriod,
      paramCapturePeriod,
      paramSalesDesc,paramStatus,paramDefId))

    entity.get.eksg = if (paramEksg != null) paramEksg.toInt else 0
    entity.get.assortmentID = if (paramProjId!=null && paramProjId != "0") paramProjId.toInt else 0
    
    
    entity
  } //end of getFilterEntity

  val selFLEnty = getSelFilterEntity
  
  def getSelFlEntyInfo(): ListBuffer[PreOrderDefinitionEntity] = {
    val isFromFilter = pageParameters.get("isFromFilter").toString
    var defsList = ListBuffer[PreOrderDefinitionEntity]()
    if (isFromFilter != null && isFromFilter.equals("true")) {
      try {
        defsList = preOrderGlue.getPreOrderDefList(selFLEnty.get)
        val res = sortingEntities(defsList)
      defsList.clear()
      defsList.++=(res)
        
      }
      catch {
        case se: SQLException =>
          log.error("Loading article is failed :", se)
          defsList = ListBuffer[PreOrderDefinitionEntity]()
        case e: Exception =>
          log.error(" Loading article is failed :", e)
          defsList = ListBuffer[PreOrderDefinitionEntity]()
          showMsg("Please wait, while the Pre Ordering Screen is Loading...", "error")
      }
  }
    defsList
  }
  
  /**Get the selected filter data information*/
  defLb =getSelFlEntyInfo()
   /**
   * creating the DIV Blocks, so one can address the Storegroup Block
   */
  val showDataDefWmc = new WebMarkupContainer("showDataDefWmc") {
    override protected def onConfigure() = {
      setVisibilityAllowed(isDefBlockVisible)
    }
  } //end of artBlock wmc def   
  showDataDefWmc.setOutputMarkupId(true)
  showDataDefWmc.setOutputMarkupPlaceholderTag(true)

  val defPanel = new PreOrderDefinitionPanel("defpanel", defLb, this)
  defPanel.setOutputMarkupId(true)
  showDataDefWmc add defPanel

  def getdefArtListInfo(isSelectedDef:PreOrderDefinitionEntity): Unit = {
       try {

        lbPFArtList.clear()
        lbPFArtList = preOrderGlue.getPreorderListForsalesPeriod(selFLEnty.get, isSelectedDef)
        }
        catch {
        case se: SQLException =>
          log.error("Loading article is failed :", se)
          lbPFArtList = ListBuffer[PreOrderArticleInfo]()
        case e: Exception =>
          log.error(" Loading article is failed :", e)
          lbPFArtList = ListBuffer[PreOrderArticleInfo]()
          showMsg("Please wait, while the Pre Ordering Screen is Loading...", "error")
      }
    }
 

  val showDataArtWmc = new WebMarkupContainer("showDataArtWmc") {
    override protected def onConfigure() = {
      setVisibilityAllowed(isArtBlcokVisible)
    }
  } //end of showDataWmc  def   
  showDataArtWmc.setOutputMarkupId(true)
  showDataArtWmc.setOutputMarkupPlaceholderTag(true)
  //  preOrderGlue.getPreorderListForsalesPeriod(Date, Date,0)
  //lbPFArtList= getsalesPeriodInfo.artInfo
  var preOrdersuppArtPanel: PreOrderSupplierAssignArtPanel = getSupplierAssignArtPanel

  def getSupplierAssignArtPanel: PreOrderSupplierAssignArtPanel = {
    if (isSelectedDef != null) {
     // val buffer = preOrderGlue.getDescriptionAndCapturingPeriod(selFLEnty.get,false)
      getPreOrdStoreEntities(isSelectedDef)
      getdefArtListInfo(isSelectedDef)
      cot=isSelectedDef.cot
      defId=isSelectedDef.periodId
      preOrdersuppArtPanel = new PreOrderSupplierAssignArtPanel("suppAssignArtPanel", lbPFArtList, isSelectedDef, this)
      //suppArtPanel.selectedRow = suppArtPanel._masterList.head
      showDataArtWmc.addOrReplace(preOrdersuppArtPanel)
      //buttonPanel.isBtnPanelVisiable = true
    }
    preOrdersuppArtPanel
  }
  /* convert string into int without this(: of HH:mm) */
  def StringHHmmToIntHHmm(hhmm: String): Int = {
    val time = Integer.parseInt(hhmm.replace(":", "").substring(0, 4)) // convert string into int without this(: of HH:mm) 
    time
  }

  def getPreOrdStoreEntities(preOrderDefEnty: PreOrderDefinitionEntity): Unit = {
   
     try {
      val currentDate = DateUtil.getCurrentDate()
      
       ((currentDate.after(preOrderDefEnty.capturePeriodTo) && currentDate.before(preOrderDefEnty.salesPeriodTo)) || (DateUtil.isSameDay(currentDate, preOrderDefEnty.salesPeriodTo) ||  DateUtil.isSameDay(currentDate, preOrderDefEnty.capturePeriodTo)))
       match {
        case true => {
          DateUtil.isSameDay(currentDate, preOrderDefEnty.capturePeriodTo) match {
            case true  => if (StringHHmmToIntHHmm(DateUtil.getLocalDateTime(DateUtil.dateTimewithSecsFormat.format(new Date().getTime - 0)).substring(0, 5)) > StringHHmmToIntHHmm(preOrderDefEnty.cot + ":00")) {
             
              /* when cot of capture  period crossed then we have to check captureto and sales from are same day ...only on same day we will make it sales open ..
               *  if salesfrom is not current day then we will put capture close
               */
              if(DateUtil.isSameDay(preOrderDefEnty.salesPeriodFrom, preOrderDefEnty.capturePeriodTo)){ 
                isAtrtOrderable=(true)
                
                } else isAtrtOrderable=(true)
              
              } else { isAtrtOrderable=false}
            case false =>  if( DateUtil.isSameDay(currentDate, preOrderDefEnty.salesPeriodFrom) || currentDate.after(preOrderDefEnty.salesPeriodFrom))
            {
              isAtrtOrderable=true 
            }
            else  {isAtrtOrderable=true }
          }
        }
        case false => {
          (currentDate.before(preOrderDefEnty.capturePeriodTo)) match {
            case true => isAtrtOrderable=false  
            case false =>  if(currentDate.after(preOrderDefEnty.salesPeriodTo))isAtrtOrderable=false 
          }
          
        }
      }
    }  
    
    
    
    
    
    
    
    catch {
      case se: SQLException =>
        log.error("getPreOrdStoreEntities() is failed :", se)
      case e: Exception =>
        log.error(" getPreOrdStoreEntities() is failed :", e)
    }
  }// end of getPreOrdStoreEntities
  //change the visibility
  setVisibilityStatus

 def getStoreDeldayCheck(storeEnty: PreOrderDelDatePeriodInfo,flowType:String,oldval:Boolean): Unit = {
    try {
      val currentDate = new Date()
      //(currentDate.after(preOrderDefEnty.salesPeriodFrom) && (currentDate.before(preOrderDefEnty.capturePeriodTo) || DateUtil.isSameDay(currentDate, preOrderDefEnty.capturePeriodTo)))
     var sysgendate=storeEnty.delDayStore
     if(flowType.equalsIgnoreCase("STAS")){
        sysgendate=storeEnty.delDayDc
      }  
      (oldval)
       match {
        case true => (currentDate.before(sysgendate))
       match {
        case true => { isdeldayOrderable = true;}
        case false => {
          DateUtil.isSameDay(currentDate, sysgendate) match {
            case true  => { isdeldayOrderable = true;}
            case false =>  { isdeldayOrderable = false;} 
          }
        }
      }
        case false => {/* isAtrtOrderable = false;*/}
      }
      
    } catch {
      case se: SQLException =>
        log.error("getPreOrdStoreEntities() is failed :", se)
      case e: Exception =>
        log.error(" getPreOrdStoreEntities() is failed :", e)
    }
  }// end of getPreOrdStoreEntities
  
  def doDefRefresh(target: AjaxRequestTarget) = {
    log.info("Pre Ordering called doRefresh() method......")
    removeMsg(target)
    var defsList = ListBuffer[PreOrderDefinitionEntity]()
    defsList = preOrderGlue.getPreOrderDefList(selFLEnty.get)
    val res = sortingEntities(defsList)
    
      defPanel.masterList.clear()
      defLb.clear()
      defLb.++=(res)
      defPanel.masterList.++=(res)
      target add defPanel
      //display the record information message
    setVisibilityStatus
 
  } //end of doRefresh
  
  /**
   * updates order panel and yellow panel
   * called when save button is clicked on button panel
   */
  def doArtRefresh(target: AjaxRequestTarget) = {
    log.info("Pre Ordering called doRefresh() method......")
    removeMsg(target)

    lbPFArtList.clear()
    lbPFArtList = preOrderGlue.getPreorderListForsalesPeriod(selFLEnty.get,isSelectedDef)
    if (!lbPFArtList.isEmpty) {

      if (preOrdersuppArtPanel._masterList != null) preOrdersuppArtPanel._masterList.clear()

      preOrdersuppArtPanel._masterList.++=(lbPFArtList)
      preOrdersuppArtPanel.selectedArticle = preOrdersuppArtPanel._masterList.head
      preOrdersuppArtPanel.isAllSelected=false
      if (preOrdersuppArtPanel.alldeldaysExported == 0) {
        preOrdersuppArtPanel.isAllSelected = true
        preOrdersuppArtPanel.enableforAll = false
      } else {
        preOrdersuppArtPanel.isAllSelected = false
      }
      target.add(preOrdersuppArtPanel.mainwmc)
      //display the record information message
      target.appendJavaScript("$(document).ready(function(){highletTable();normalizeTable();});")
    }
    buttonPanel.setSendOrderBtnStatus(false, target)
    
  } //end of doRefresh

  def doSync(target: AjaxRequestTarget,isFromExport:Boolean) {
    try {
      var result = 1
      var masterListToSave = ListBuffer[PreOrderArticleInfo]()
      var userId = getSession().asInstanceOf[RootSession].userId
      if (userId.length() > 12) {
        userId = userId.substring(0, 12)
      }
      //* getting of articles which to be deleted when user made percentage to zero from 100/
      masterListToSave = preOrdersuppArtPanel._masterList.filter(ele => ele.stateChange == true)
      masterListToSave.foreach(artenty => {

        artenty.deldateList = artenty.deldateList.filter { ele => ele.stateChange == true }

        artenty.deldateList.foreach(delDateEnty => {

          delDateEnty.storesInfoList = delDateEnty.storesInfoList.filter { ele => (ele.stateChange == true ||ele.storeQty>0) }

        })

      })

      if (masterListToSave.size > 0) {
        result = preOrderGlue.doSaveOrUpdate(masterListToSave, userId)
      }

      result match {
        case 0 => {
          log.info("Preordering quanties saved/updated successfully ")
          showInfoMsg(getKeyVal("omsdSaveArticleSuccess"), target)
          buttonPanel.isSaveEnabled = false
          buttonPanel.enableSendOrdStatus = false
          target.add(buttonPanel.buttonSaveDisabled)
          target.add(buttonPanel.buttonSave)
          target.add(buttonPanel.sendOrder)
          target.add(buttonPanel.sendOrderDisable)

        }
        case -1 => showErrorMsg("Save is aborted", target)
        case _ => {
          log.info("no changes to Orders for saved/update ")
         // showInfoMsg(getKeyVal("nochangesToSave"), target)
        }
      } // end of match
     if(!isFromExport){ preOrdersuppArtPanel._masterList.foreach(a => {
        a.stateChange = false
        a.deldateList.map { ele => ele.stateChange = false }
        a.deldateList.foreach { ele => ele.storesInfoList.map { ele => ele.stateChange = false } }
       doArtRefresh(target)
      })}
      
    } catch {
      case e: Exception => {
        log.error(" doSave() save failed ", e)
        showErrorMsg("Save Operation Aborted " + e, target)

      }
    }
  }
  
  def sortingEntities(definitionList: ListBuffer[PreOrderDefinitionEntity]) = {
    val partionedBufffer = definitionList.partition(ele => ele.getStatus == RootAppConstants.OPEN)
    val openList = partionedBufffer._1.sortWith((a, b) => a.capturePeriodFrom.before(b.capturePeriodFrom) || a.capturePeriodTo.before(b.capturePeriodTo))
    val mixedBuffer = partionedBufffer._2.partition(ele => ele.getStatus == RootAppConstants.PUBLISH)
    val publishList = mixedBuffer._1.sortWith((a, b) => a.capturePeriodFrom.before(b.capturePeriodFrom) || a.capturePeriodTo.before(b.capturePeriodTo))
    val closeList = mixedBuffer._2.sortWith((a, b) => a.capturePeriodFrom.before(b.capturePeriodFrom) || a.capturePeriodTo.before(b.capturePeriodTo))
    (openList ++ publishList ++ closeList)
  }
  
  def doSendOrder(target: AjaxRequestTarget) {
    var con: Connection = null
    try {
     
      val session = getSession().asInstanceOf[RootSession]
      var userId = session.userId
     /* if (userId.length() > 12) {
        userId = userId.substring(0, 12)
      }*/
      val filtertedMasterList = preOrdersuppArtPanel._masterList.filter(_.stateChange==true)
      filtertedMasterList.foreach(ele =>{
        ele.deldateList = ele.deldateList.filter { ele => ele.stateChange == true }
        ele.deldateList = ele.deldateList.filter {dleEle => dleEle.storesInfoList.filter(_.storeQty>0).size>0 }
      })
      
      val flowTypeFilteredMap = filtertedMasterList.groupBy { ele => (ele.flowType) }
      
      var bbxdExportEnttites = ListBuffer[PreOrderExportEntity]()
      var stasExportEnttites = ListBuffer[PreOrderExportEntity]()
      var dsdExportEnttites = ListBuffer[PreOrderExportEntity]()
      var filterBBXDExportEntyList = ListBuffer[PreOrderExportEntity]()
      var filterSTASExportEntyList = ListBuffer[PreOrderExportEntity]()
      var filterDSDExportEntyList = ListBuffer[PreOrderExportEntity]()
      
      var stocOrdersForProj =ListBuffer[Long]()

      flowTypeFilteredMap.foreach(flowTypeMap => {
        flowTypeMap._1 match {
          case "BBXD" | "BBXDDSD" => {
            val projListMap = flowTypeMap._2.groupBy { ele => ele.projID }
            log.info(" Pre ordering Projects to be Exported" +projListMap.keys)

            projListMap.foreach(ele => {
              
              ele._2.foreach(artEnty => {
                
                artEnty.deldateList.filter(ele => (ele.exportCheckdelDateLevel == true && ele.isExported== false)).foreach(delEnty => {
                  filterBBXDExportEntyList.clear()
                  if (bbxdExportEnttites.size > 0) filterBBXDExportEntyList.++=( bbxdExportEnttites.filter(exportEnty => (exportEnty.proId.toInt == artEnty.projID && exportEnty.delDate == delEnty.delDayStore) ))
                  log.info("BBXD Record insertions" + ele + " del date has started")
                  val result = preOrderOperations.InsertIntoTransitionTableBBXD(delEnty, artEnty, selFLEnty.get, userId)
                  if ((result == 0 ||result == 1) && filterBBXDExportEntyList.size == 0) {
                    val preOrderExportEnty = new PreOrderExportEntity(true, artEnty.projID.toString(), "", 1, selFLEnty.get.puar, RootApp.vl_HierLfd, RootApp.vl, DateUtil.today, delEnty.delDayStore, delEnty.delDayDc, "BBXD", "NOTIFY_MODE", "SUPPLIER_ASSIGNMENT_VIEW", false, false, true, artEnty.projType,artEnty.preordID)
                    bbxdExportEnttites.+=(preOrderExportEnty)
                    log.debug("List of Export BBXD assorments with del dates" + artEnty.projID + " del date" + delEnty.delDayStore)

                  }
                 if(result==0 || result==1) preOrderOperations.updatePreOrderdelDateExportStattus(delEnty.preOrderDelDayId,delEnty.preordArtID,userId)
                 
                })

              })
            })
          }
          case "STAS" => {
            val projListMap = flowTypeMap._2.groupBy { ele => ele.projID }
            projListMap.foreach(ele => {
             
              ele._2.foreach(artEnty => {
                
                artEnty.deldateList.filter(ele =>(ele.exportCheckdelDateLevel == true && !ele.isExported)).foreach(delEnty => {
                  filterSTASExportEntyList.clear()
                  if (stasExportEnttites.size > 0) filterSTASExportEntyList.++=( stasExportEnttites.filter(exportEnty => (exportEnty.proId.toInt == artEnty.projID && exportEnty.delDate == delEnty.delDayStore)))
                  log.info("STAS Record insertions" + ele + " del date has started")
                  val result = preOrderOperations.InsertIntoTransitionTableSTAS(delEnty, artEnty, selFLEnty.get, userId)
                  if ((result._1 == 0 ||result._1 == 1) && filterSTASExportEntyList.size == 0) {
                    val preOrderExportEnty = new PreOrderExportEntity(true, artEnty.projID.toString(), "", 1, selFLEnty.get.puar, RootApp.vl_HierLfd, RootApp.vl, DateUtil.today, delEnty.delDayStore, delEnty.delDayDc, "STAS", "NOTIFY_MODE", "SUPPLIER_ASSIGNMENT_VIEW", false, false, true, artEnty.projType,artEnty.preordID)
                    preOrderExportEnty.stocOrdersForDelDay=result._2
                    stasExportEnttites.+=(preOrderExportEnty)
                    log.debug("List of Export BBXD assorments with del dates" + artEnty.projID + " del date" + delEnty.delDayDc)

                  }
                  if(result._1==0 || result._1==1) preOrderOperations.updatePreOrderdelDateExportStattus(delEnty.preOrderDelDayId,delEnty.preordArtID,userId)
                  stocOrdersForProj.++=(result._2) 
                  
                })

              })
              
              log.debug("PreOrdering Stock Orders Export Process Started for Project" + ele)
              if(stocOrdersForProj.size >0) getPreOrderExport().callSupplierCommForStocOrders(selFLEnty.get.puar, stocOrdersForProj, RootAppConstants.SEND_ORDER_MODE,session,userId,target)
              log.debug("PreOrdering Stock Orders Export Process ended for Project" + ele)
            })

          }
          case "DSD" => {
            
           val projListMap = flowTypeMap._2.groupBy { ele => ele.projID }
            log.info(" Pre ordering Projects to be Exported" +projListMap.keys)

            projListMap.foreach(ele => {
              
              ele._2.foreach(artEnty => {
                
                artEnty.deldateList.filter(ele => (ele.exportCheckdelDateLevel == true && ele.isExported== false)).foreach(delEnty => {
                  delEnty.storesInfoList.filter(ele => ((ele.stateChange==true || (ele.storeQty>0 && ele.dc!=0) ))).foreach(strEnty =>{
                  filterDSDExportEntyList.clear()
                  if (dsdExportEnttites.size > 0) filterDSDExportEntyList.++=( dsdExportEnttites.filter( exportEnty => (exportEnty.proId.toInt == artEnty.projID && exportEnty.delDate == delEnty.delDayStore && exportEnty.strlfd ==strEnty.hier_lfd ) ))
                  log.info("DSD Record insertions" + ele + " del date has started")
                  val result = preOrderOperations.insertDSDRecords(delEnty,strEnty, artEnty, selFLEnty.get, userId)
                  if ((result == 0 ||result == 1) && filterDSDExportEntyList.size == 0) {
                    val preOrderExportEnty = new PreOrderExportEntity(true, artEnty.projID.toString(), "", 1, selFLEnty.get.puar, RootApp.vl_HierLfd, RootApp.vl, DateUtil.today, delEnty.delDayStore, delEnty.delDayDc, "DSD", "NOTIFY_MODE", "SUPPLIER_ASSIGNMENT_VIEW", false, false, true, artEnty.projType,artEnty.preordID)
                    preOrderExportEnty.strlfd = strEnty.hier_lfd
                    dsdExportEnttites.+=(preOrderExportEnty)
                    log.debug("List of Export DSD assorments with del dates" + artEnty.projID + " del date" + delEnty.delDayStore)

                  }
                 if(result==0|| result==1) preOrderOperations.updatePreOrderdelDateExportStattus(delEnty.preOrderDelDayId,delEnty.preordArtID,userId)
                 })
                 
                 
                 
                 
                })

              })
            }) 
            
            

          }
          case _ => {
            log.info("Nothing")
          }

        }
      })
      
     
     if(bbxdExportEnttites.size>0)
       {
       log.info(s"${RootAppConstants.TRANS_BEGIN} PreOrder Supplier Assignment  exportBbxdProjects clicked started.")
       getPreOrderExport.exportBbxdProjects(bbxdExportEnttites,userId,session,target)
       log.info(s"${RootAppConstants.TRANS_END} PreOrder Supplier Assignment exportBbxdProjects clicked ended.")
       }
     if(stasExportEnttites.size>0)
     {
      log.info(s"${RootAppConstants.TRANS_BEGIN} PreOrder Supplier Assignment  exportStasProjects clicked started.")
      getPreOrderExport.exportStasProjects(stasExportEnttites,userId, this,target)
      log.info(s"${RootAppConstants.TRANS_END} PreOrder Supplier Assignment exportStasProjects clicked ended.")
     }
     if(dsdExportEnttites.size>0)
     {
      log.info(s"${RootAppConstants.TRANS_BEGIN} PreOrder Supplier Assignment  exportStasProjects clicked started.")
      getPreOrderExport.exportDSDProjects(dsdExportEnttites,userId, session,target)
      log.info(s"${RootAppConstants.TRANS_END} PreOrder Supplier Assignment exportStasProjects clicked ended.")
     }
     
     doArtRefresh(target)

    } catch {
      case e: Exception => {
        //retResult = -1
        log.error(" doSendOrder() is failed:", e)
        showErrorMsg((getKeyVal("omsdArtExportFailed") + e.getMessage()), target)
        con.rollback()
        throw e
      }
    } finally {
      /* do finally operations */
      if (con != null) con.close()
    } //end of try
  }

  def showMsg(msg: String, msgType: String): Unit = {
    msgType match {
      case "info"  => info(msg)
      case "error" => error(msg)
      case _       => "Not supported type"
    } //end of match
    add(feedbackPanel)
  } //end of showMsg 
  
  /**
   * generates a CSV Report 
   * 
   */
  def doReport() {  
      log.debug("preOrderAssigenment doReport called....")   
     log.info(s"${RootAppConstants.TRANS_BEGIN} preOrderAssigenment report generation process started")
            getRequestCycle().scheduleRequestHandlerAfterCurrent(new IRequestHandler() {
                                                                        
          override def detach( requestCycle : IRequestCycle) {}
    
          override def respond(requestCycle : IRequestCycle) {
        try {
                val httpResponse = requestCycle.getResponse().getContainerResponse().asInstanceOf[HttpServletResponse]
                httpResponse.setContentType("text/csv; charset=UTF-8")
                httpResponse.setCharacterEncoding("UTF-8")
                httpResponse.setHeader("Content-disposition", "attachment; filename=" + "preOrderAssigenmentReport.csv" )
                val bom = Array(239.toByte, 187.toByte, 191.toByte)
                val res =   httpResponse.getOutputStream()
                res.write(bom)
                res.write(createExportData.toString().getBytes("UTF-8"))
          } catch { 
            case e: IllegalStateException => log.error("Error in Report" ,e)
            case ex:Exception => log.error("Error in Report" ,ex)
              case _:Throwable => log.error("")
          }
        }
        });
    log.info(s"${RootAppConstants.TRANS_END} preOrderAssigenment report generation process ended")
  }// end of doReport
  
  /**
   * Prepares the data for exporting the report to csv file
   */
   def createExportData() : StringBuffer = {
     
    val preOrdId = defId.toInt
    val PreOrderReportData = new PreOrderReportDataGlue().getarticlesList(preOrdId)
    val numFormater = NumberFormat.getInstance(RootApp.getDBLocale4Number)
    val sdf = new SimpleDateFormat("dd.MM.yyyy")
    val liExport = new ListBuffer[Any]()
    val quotes = """""""

    liExport.clear()
    var sb = new StringBuffer()
    val lblId_no = getKeyVal("id_noLnk")
    val lblSales_desc = getKeyVal("sales_descLnk")
    val lblSt_cap_from  = getKeyVal("st_cap_fromLnk")
    val lblSt_cap_to  = getKeyVal("st_cap_toLnk")
    val lblSt_sale_from  = getKeyVal("st_sale_fromLnk")
    val lblSt_sale_to  = getKeyVal("st_sale_toLnk")
    val lblProjekt_name  = getKeyVal("projekt_nameLnk")
    val lblFlow  = getKeyVal("flowLnk")
    val lblArt_nr  = getKeyVal("art_nrLnk")
    val lblVar  = getKeyVal("varLnk")
    val lblSbn  = getKeyVal("sbnLnk")
    val lblBbn  = getKeyVal("bbnLnk")
    val lblArt_description  = getKeyVal("art_descriptionLnk")
    val lblDc_del_day  = getKeyVal("dc_del_dayLnk")
    val lblSt_del_day  = getKeyVal("st_del_dayLnk")
    val lblSid  = getKeyVal("sidLnk")
    val lblStore_desc  = getKeyVal("store_descLnk")
    val lblDc  = getKeyVal("dcLLnk")
    val lblSuppl = getKeyVal("supplLnk")
    val lblQty  = getKeyVal("pre_qtyLnk")
    val lblPt  = getKeyVal("ptLnk")

    sb.append(lblId_no + ";"+ lblSales_desc + ";"+ lblSt_cap_from + ";"+ lblSt_cap_to + ";"+ lblSt_sale_from + ";")
    sb.append(lblSt_sale_to + ";"+ lblProjekt_name + ";"+ lblFlow + ";"+ lblArt_nr + ";"+ lblVar + ";")
    sb.append(lblSbn+ ";"+lblBbn + ";"+ lblArt_description + ";"+ lblDc_del_day + ";"+ lblSt_del_day + ";" )
    sb.append(lblSid+ ";"+lblStore_desc + ";"+ lblDc + ";"+lblSuppl + ";"+ lblQty + ";"+ lblPt )
    sb.append("\n")
    
    PreOrderReportData.foreach(ele => {
      liExport.clear() 
      liExport.append(ele.id_no)
      liExport.append(quotes+ele.id_description+quotes)
      liExport.append(sdf.format(ele.st_cap_from))
      liExport.append(sdf.format(ele.st_cap_to))
      liExport.append(sdf.format(ele.st_sale_from))
      liExport.append(sdf.format(ele.st_sale_to))
      liExport.append(quotes+ele.projekt_name+quotes)
      liExport.append(ele.flowtype)
      liExport.append(ele.art_nr)
      liExport.append(ele.var_nr)
      liExport.append(ele.sbn)
      liExport.append(ele.bbn)
      liExport.append(quotes+ele.art_description+quotes)
      liExport.append(if(ele.dc_del_day !=null) sdf.format(ele.dc_del_day) else  "")
      liExport.append(sdf.format(ele.st_del_day))
      liExport.append(ele.sid)           
      liExport.append(quotes+ele.store_desc+quotes)
      liExport.append(ele.dc)
      liExport.append(ele.supp)
      liExport.append(numFormater.format(ele.qty))
      liExport.append(ele.pt)
      log.debug ("Report values " + sb.toString())
      sb.append(liExport.mkString(";") + "\n")
      liExport.clear()
    })
    sb
   }// End of createReportData
   
    def getStatusComment(enty :PreOrderDefinitionEntity):String ={
    var comment = ""
    
    enty.getStatus match {
      case "PUB" =>  comment=getKeyVal("PUB")
      case "CAP-OPE" =>  comment=getKeyVal("CAP-OPE")
      case "CAP-CLO" =>  comment=getKeyVal("CAP-CLO")
      case "SAP-OPE" =>  comment=getKeyVal("SAP-OPE")
      case "SAP-CLO" =>  comment=getKeyVal("SAP-CLO")
      case _ => //Nothing 
    }
   comment
  }

  /**
   * To do the initial operations of a page
   */
  override def onInitialize() {
    log.info("entering onInitialize()")
    super.onInitialize()
    this add showDataDefWmc
    this add showDataArtWmc
    log.info("leaving onInitialize()")
  } //end of onInitialize

}