package net.metrosystems.ufm.suppliercommunication

import net.metrosystems.base.web.{RootWebpage,RootAppConstants,RootApp}
import org.apache.wicket.request.mapper.parameter.PageParameters
import net.metrosystems.base.web.component.panel.EmptyPanel
import org.apache.wicket.markup.html.WebMarkupContainer
import net.metrosystems.ufm.suppliercommunication.comp.SCPanel
import net.metrosystems.ufm.suppliercommunication.entity.{SCEntity,SCGlue,SCFilterEntity}
import net.metrosystems.base.util.UFMLogger.log
import scala.collection.mutable.ListBuffer
import java.sql.SQLException
import net.metrosystems.base.web.RootAppConstants._
import java.util.Date
import org.apache.wicket.markup.html.image.Image
import org.apache.wicket.request.resource.ContextRelativeResource
import net.metrosystems.ufm.suppliercommunication.handlers.SCOperationHandler
import net.metrosystems.ufm.common.util.UFMUtils
import org.apache.wicket.request.http.handler.RedirectRequestHandler
import net.metrosystems.base.web.session.RootSession
import net.metrosystems.ufm.supplierassignment.SAScreen

class SCScreen(val pageParameters: PageParameters = new PageParameters()) extends RootWebpage(pageParameters) {

   def pageCaption(): String =  getKeyVal("mainmenu_suppliercommunication")

  /** Yellow Panel and Button Panel */
  var yellowPanel = new EmptyPanel("yellowPanel")

  var showData = false

  val img = new Image("empty", new ContextRelativeResource("/img/emptySet.png"))
  img.setVisible(!showData)
  this.add(img)

  val dateFormat = RootApp.dateFormat
  var scGlue: SCGlue = null
  var scOpeHandler: SCOperationHandler = null

  /** Create an empty list and then re-assign the list with doInitialiye method*/
  
  val scEntityLb = ListBuffer[SCEntity]()
  val session = getSession().asInstanceOf[RootSession]
  val hostname=session.hostName
  

  var btnPanel: SCButtonPanel = null
  def buttonPanel = getButtonPanel
  def getButtonPanel: SCButtonPanel = {
    if (btnPanel == null) btnPanel = new SCButtonPanel("buttonPanel", this)
    btnPanel
  }

  lazy val pageParam = loadPageParams

  /** load Page Parameters*/
  def loadPageParams = {
    rootPageParameters.set("paramOrdType", DSD_TYP)
    log.debug("created rootPageParameters: " + rootPageParameters)
    rootPageParameters
  } //end of loadPageParams

  val articlesWithQuantitiesEnabled = if(!pageParameters.get("articlesWithQuantitiesEnabled").isEmpty()) pageParameters.get("articlesWithQuantitiesEnabled").toBoolean() else true
  val storesWithQuantitiesEnabled = if(!pageParameters.get("storesWithQuantitiesEnabled").isEmpty()) pageParameters.get("storesWithQuantitiesEnabled").toBoolean() else true
  /* UFM-789 To know whether it is from to Notify order or to Confirm Notify order  */
  var omStockOrderNotify = if(pageParameters.get("paramOmStcokOrdNotify").isNull())false else pageParameters.get("paramOmStcokOrdNotify").toBoolean()
  var omStockOrderConfirmNotify = if(pageParameters.get("paramOmStcokOrdConfirmNotify").isNull())false else pageParameters.get("paramOmStcokOrdConfirmNotify").toBoolean()

 /**WebContainer hold the data of button components*/ 
  
  val showDataWmc = new WebMarkupContainer("showDataWmc") {
    override protected def onConfigure() = {
      setVisibilityAllowed(showData)
    }
  } //end of showDataWmc  def   
  showDataWmc.setOutputMarkupId(true)
  showDataWmc.setOutputMarkupPlaceholderTag(true)
  /**Get The Supplier Communication Filter Entity*/
  def getScFilterEntity(): SCFilterEntity = {
    var entity: SCFilterEntity = null
    val paramOrdType = pageParameters.get("paramOrdType").toString()
    val paramParentView = pageParameters.get("paramView").toString()
      if (paramOrdType != null && paramParentView != null) {
        entity = SCFilterEntity(paramOrdType, paramParentView)
        prepareEntity(entity)
      entity.userID_=(rootSession.userId())
      }
     else {
      log.error("Missing required parameters in supplier communication entity")
    }
    entity
  }
  
  /**Prepare Entity with ScFilterEntity*/
  def prepareEntity(entity: SCFilterEntity) = {
    try {
      entity.mode_=(pageParameters.get("paramMode").toString())
      entity.puar_=( if(pageParameters.get("paramPuar").isNull())0 else pageParameters.get("paramPuar").toInt())
      entity.slHierNo_=(pageParameters.get("paramSlHierNo").toInt())
      entity.slNo_=(pageParameters.get("paramSlNo").toInt())
      entity.omStockOrderNotifyFlag = if(pageParameters.get("paramOmStcokOrdNotify").isNull())false else pageParameters.get("paramOmStcokOrdNotify").toBoolean()
      entity.ordNoInCondition_=(pageParameters.get("paramOrdNoInCondition").toString())
      entity.ordNoInCondition4Stock_=(pageParameters.get("paramOrdNoInCondition4Stock").toString())
      entity.ordNoInCondition4StockSupEx_=(pageParameters.get("ordNoInCondition4StockSupEx").toString())
      val pOrdDate = pageParameters.get("paramOrdDate").toString()
      entity.ordDate_=(if (pOrdDate != null && !pOrdDate.equals("EMPTY") && !pOrdDate.equals("")) dateFormat.parse(pOrdDate) else null)
      val pDelDate = pageParameters.get("paramdelDate").toString()
      entity.deliveryDate_=(if (pDelDate != null && !pDelDate.equals("EMPTY") && !pDelDate.equals("")) dateFormat.parse(pDelDate) else null)
      val pDelDateUntil = pageParameters.get("paramDelDateUntil").toString()
      entity.delDateUntil_=(if (pDelDateUntil != null && !pDelDateUntil.equals("EMPTY") && !pDelDateUntil.equals("")) dateFormat.parse(pDelDateUntil) else null)
      entity.isSplitAllowed_=(pageParameters.get("isSplitAllowed").toBoolean())
       entity.isResendOnly_=(if(pageParameters.get("paramResend").isNull()) false else pageParameters.get("paramResend").toBoolean())
      if(!pageParameters.get("isDeliveryDateUpdate").isNull())entity.isDeliveryDateUpdate_=(pageParameters.get("isDeliveryDateUpdate").toBoolean())
      val  isBBXD_DSD=pageParameters.get("isBBXD_DSD").toBoolean()
      
      log.debug("entity.isSplitAllowed:" + entity.isSplitAllowed)
      log.debug("entity.isResend:" + entity.isResendOnly) 
      
      entity.ordType match {
        case DSD_TYP => {
          val supNo = pageParameters.get("paramSupNo").toString()
          entity.supNo_=(if (supNo != null && !supNo.equals("")) supNo.toInt else 0)
          entity.storeHierNo_=(pageParameters.get("paramStoreHierNo").toInt())
          entity.sid_=(pageParameters.get("paramSid").toInt())
          entity.sidName_=(pageParameters.get("paramSidName").toString())
        }
        case RUSH_TYP | RUSH_TYP_UPDT | BBXD_TYP_UPDT => {
          val multiDc=pageParameters.get("paramDcNo").toString().contains(",")
          if (!multiDc){
            entity.dcNo_=(pageParameters.get("paramDcNo").toInt())
          }else{
            entity.dcNos_=(pageParameters.get("paramDcNo").toString())
          }
          if (entity.ordType == RUSH_TYP_UPDT || entity.ordType == BBXD_TYP_UPDT) {
            val supNos = pageParameters.get("paramSup").toString().trim
            if (supNos != null && !supNos.equals("")) entity.supList = supNos.split("\\s+").mkString(",")
          }
          /*val dcCloseChecks = getSCGlue.findDCSatSunHoliChecksForDC(entity.dcNo)
          entity.isDCCloseOnSatDay = dcCloseChecks._1
          entity.isDCCloseOnSunDay = dcCloseChecks._2
          entity.isDCCloseOnHoliDay = dcCloseChecks._3*/
          val supNo = pageParameters.get("paramSupNo").toString()
          entity.supNo_=(if (supNo != null && !supNo.equals("EMPTY") && !supNo.equals("")) supNo.toInt else 0)
          entity.dcDeldateForDcs=  pageParameters.get("delDatesForDCs").toString()
          entity.dcDeldateForDcMap= entity.dcDeldateForDcsStrToMap(entity.dcDeldateForDcs)
          if (entity.mode == RootAppConstants.UPDATE_MODE_QUANTITY) entity.reqAdlMailAdrses_=(true)
          log.debug("prepareEntity for " + entity.ordType + " : " + entity)
        }
        case STOC_TYP => {
          entity.dcNo_=(if (!pageParameters.get("paramDcNo").toString().equals("EMPTY")) 
            pageParameters.get("paramDcNo").toInt else 0)

          log.debug("prepareEntity for " + entity.ordType + " : " + entity)
        }
        case PRE_TYP_UPDT => {
          entity.dcNo_=(pageParameters.get("paramDcNo").toInt())

          log.debug("prepareEntity for " + entity.ordType + " : " + entity)
        }
        case PRED_TYP | SSSO_TYP => {
          entity.dcNo_=(pageParameters.get("paramDcNo").toInt())

          if (entity.mode == RootAppConstants.UPDATE_MODE_QUANTITY) entity.reqAdlMailAdrses_=(true)
          log.debug("prepareEntity for " + entity.ordType + " : " + entity)

        } 
        case RootAppConstants.BBXD_TYP => {
          val proId = if (pageParameters.get("paramProId").isNull()) 0 else pageParameters.get("paramProId").toInt()
          entity.projectID_= (proId)
          val supNo = if (pageParameters.get("paramSupNo").isNull()) 0 else pageParameters.get("paramSupNo").toInt()
          entity.supNo_=(supNo)
          val cutoffTime = if (pageParameters.get("paramCutOff").isNull()) 0 else pageParameters.get("paramCutOff").toInt() 
          entity.cutoffTime_=(cutoffTime)
          //entity.projectName_=(if (!pageParameters.get("paramProName").isNull()) pageParameters.get("paramProName").toString()  else "")
          if(isBBXD_DSD==true)
             entity.isBBXDDSDSupplier_= (true)  
        //  entity.corrDelDateDC_=(if (!pageParameters.get("paramCorrDcDelDay").isNull()) dateFormat.parse(pageParameters.get("paramCorrDcDelDay").toString()) else null)
          entity.dcDeldateForDcs=  pageParameters.get("delDatesForDCs").toString()
          entity.selStGroupId_=(pageParameters.get("storeGroupID").toString())
          entity.dcDeldateForDcMap= entity.dcDeldateForDcsStrToMap(entity.dcDeldateForDcs)
           }
        case _ => {
          log.error("No matching order type for " + entity.ordType)
        }
      } //end of match
    } catch {
      case e: Exception => {
        log.error("supplier communication loading process failed:" ,e)
      }
    }

  } //end of prepareEntity

  val scFilterEnty = getScFilterEntity()

  getScEntities()

  /**Get The Supplier Communication Entities*/
  def getScEntities() = {
    if (scFilterEnty != null) {
      try {     
        scEntityLb.++=(getSCGlue.findOrderingCommunicationData()) 
        if(scFilterEnty.ordNoInCondition4Stock!=null && scFilterEnty.ordNoInCondition4Stock.size>0){
        val omList=  getSCGlue.findOrderingCommunicationData4Stock()
        omList.foreach { ele => 
          if(scEntityLb.filter { scEle => scEle.supNo==ele.supNo }.size<=0)
             scEntityLb.+=(ele)
          }
     val omList4=getSCGlue.findOrderingCommunicationData4StockSuppEx()
     omList4.foreach { ele => 
          if(scEntityLb.filter { scEle => scEle.supNo==ele.supNo }.size<=0)
             scEntityLb.+=(ele)
          }
        }
        buttonPanel.enableSAExpStatus = scFilterEnty.saAssortExpStatus
      } catch {
        case sqlE: SQLException => {
          log.error("Load all supplier information failed:" ,sqlE)
        }
        case e: Exception => {
          log.error("Load all supplier information failed:" ,e)
        }
      }
    }
  }

  var scPanel: SCPanel = getSCPanel

  /**Get The Supplier Communication Panel*/
  
  def getSCPanel: SCPanel = {
    if (scEntityLb != null && !scEntityLb.isEmpty) {
      scPanel = new SCPanel("scpanel", scEntityLb.toList, this)
      showDataWmc.add(scPanel)
    }
    scPanel
  } //end of getSCPanel

  setVisibilityStatus
  
  /**Get The Supplier Communication Glue*/
  
  def getSCGlue = {
    if (scGlue == null) scGlue = new SCGlue(scFilterEnty)
    scGlue
  }

  getSCOperationHandler

  /**Get The Supplier Communication Handler*/
  def getSCOperationHandler = {
    if (scOpeHandler == null) scOpeHandler = new SCOperationHandler(this)
    scOpeHandler
  }

  /**
   * Switch webmarkupcontainer's On/Off
   */
  
  def setVisibilityStatus(): Unit = {
    if (scEntityLb.size == 0) {
      this.showData = false
      img.setVisible(true)
    } else {
      this.showData = true
      img.setVisible(false)
    }
  } //end of setVisibilityStatus

  /** Generates dynamic tool tip for back button*/
  
  def backBtnTooltip(): String = {
    scFilterEnty.parentView match {
      case RootAppConstants.DSD_ORDER_VIEW => "Back to DSD"
      case RootAppConstants.SUPPLIER_ASSIGNMENT_VIEW => "Back to Supplier Assignment"
      case RootAppConstants.ORDER_MAINTENANCE => "Back to Order Maintenance"
      case RootAppConstants.STOCK_ORDER_NEW => "Back to Stock Order"
      case RootAppConstants.STOCK_ASSIGNMENT_REDIRECT => "Back to Stock Assignment"
    }
  }
  
  val backBtnStockAssignmentTooltip: String = "Back to Stock Assignment"
    
  
  
  
   def backToSupplierAssignment() = {
     setResponsePage(classOf[SAScreen], pageParameters)
  }
  
  /**
   * This method will take care to put all necessary information into the session and then build up 
   * an URL for supplier assignment and call that URL
   */
   
  /*def callSupplierAssignment() = {
    
    val appUrl = session.appURL
    val legacyUrl = appUrl.substring(0, appUrl.indexOf("/new"))
    val utils = new UFMUtils()
    val menu = "call_supplier_assignment_from_supp_comm"
    val url = legacyUrl + "/new.do?menu=" + menu + "&locale=" + session.getLocale().toString()

    //Set the required data
    setParametersIntoContext (session.userId(), scFilterEnty.deliveryDate, scFilterEnty.cutoffTime, articlesWithQuantitiesEnabled, storesWithQuantitiesEnabled)
    
    //Call Supplier Communication
    log.debug("calling Suppl Communication with following URL: " + url)
    getRequestCycle().scheduleRequestHandlerAfterCurrent(new RedirectRequestHandler(url))    
  }*/
 
  /**Set The Parameters Into Context Object*/
  
  def setParametersIntoContext (userId : String , delDay : Date, cutOff : Int, articlesWithQuantitiesEnabled : Boolean, storesWithQuantitiesEnabled: Boolean) = {
    val ctx = UFMUtils.getContext()

    ctx.unbind(userId + "delDayStore")
    ctx.bind(userId + "delDayStore", delDay)

    ctx.unbind(userId + "cutOff")
    ctx.bind(userId + "cutOff", cutOff)
    
    ctx.unbind(userId + "articlesWithQuantitiesEnabled")
    ctx.bind(userId + "articlesWithQuantitiesEnabled", articlesWithQuantitiesEnabled)

    ctx.unbind(userId + "storesWithQuantitiesEnabled")
    ctx.bind(userId + "storesWithQuantitiesEnabled", storesWithQuantitiesEnabled)

  }
  

  override def onInitialize() {
    super.onInitialize()
    this add showDataWmc
   // this.menulv.setVisibilityAllowed(false)
  }

}