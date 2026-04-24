package net.metrosystems.ufm.dsd

import java.util.Locale
import scala.collection.JavaConversions.mutableMapAsJavaMap
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.markup.html.image.Image
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.model.Model
import org.apache.wicket.request.http.handler.RedirectRequestHandler
import org.apache.wicket.request.mapper.parameter.PageParameters
import org.apache.wicket.request.resource.ContextRelativeResource
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.util.DateUtil
import net.metrosystems.base.web.session.RootSession
import net.metrosystems.base.web.{ RootAppConstants, RootWebpage, RootApp }
import net.metrosystems.ufm.dsd.comp.{ DSDOrdYellowPanel, DSDOrdPanel }
import java.util.Date
import scala.collection.mutable.ListBuffer
import net.metrosystems.ufm.dsd.entity.{ DSDOrdSelFilterEntity, DSDOrdEntity, DSDOrdGlue }
import net.metrosystems.ufm.common.calc.ArtVarGeb
import scala.collection.immutable.HashMap
import scala.collection.mutable.ListMap
import net.metrosystems.ufm.common.util.UFMUtils
import java.sql.SQLException
import net.metrosystems.ufm.common.user.UserRole

class DSDOrdScreen(val pageParameters: PageParameters = new PageParameters()) extends RootWebpage(pageParameters) {

  def pageCaption(): String = { "DSD Order" }
  def content(): String = { "DSD Screen" }

  var tranEnd = ""
  var filterImg = false
  /** To decide whether the order no is displayed or not */
  var ordLink = false
  /**collect the database entities*/
  var lbDsdArtList = ListBuffer[DSDOrdEntity]()
  /**keep the initial list of the dsd entities*/
  var tempDsdArtLb = ListBuffer[DSDOrdEntity]()

  var tempFltrEnty: DSDOrdSelFilterEntity = null
  var tempDsdFltrEnty = ListBuffer[DSDOrdSelFilterEntity]()

  /** To decide whether the search results need to be shown or not */
  var showData = false;
   var dsdOrdGlue:DSDOrdGlue = null

  var validate = new DSDOrdValidation(this)
  /** to get logged in user */
  val dsdUserRole = validate.getDsdUserRole

  /**Get the store information in the form Hash map ,store id and store name*/
  var storeInfo = ListMap(rootSession.userStoresInfo.toSeq.sortBy(_._1).reverse: _*)

  /** Yellow Panel --Button Panel and Empty image */
  var yelPanel: DSDOrdYellowPanel = null
  def yellowPanel = getYellowPanel
  def getYellowPanel(): DSDOrdYellowPanel = {
     if (yelPanel == null) {
      yelPanel = new DSDOrdYellowPanel("yellowPanel", pageParams, this)
      yelPanel.vSid.equals("") match {
        case true => showMsg("This User has no stores assigned to create DSD order", "info")
        case _ =>
        /**Nothing do*/
      }
    }
    yelPanel
  } //end getYellowpanel

  var btnPanel: DSDOrdButtonPanel = null
  def buttonPanel = getButtonPanel
  def getButtonPanel: DSDOrdButtonPanel = {
    if (btnPanel == null) { btnPanel = new DSDOrdButtonPanel("buttonPanel", this) }
    btnPanel
  } //end getButtonPanel

  val img = new Image("empty", new ContextRelativeResource("/img/emptySet.png"))
  img.setVisible(!showData)
  this.add(img)

  /**
   * Retrieve the selected DSD Order filter entity from supplier communication screen on return
   */
  val preSelFlEnty = new UFMUtils().getDSDAssignFilter(rootSession.userId())

  /**Get the user name*/
  val userId = rootSession.userId()
  /**Trim the supllier name up to 12 characters...*/
  def getUserName() = if (userId != null && userId.length() > 12) userId.substring(0, 11) else userId
  
  /**
   * Switch webmarkupcontainer's On/Off
   */
  def setVisibilityStatus(): Unit = {
    if (lbDsdArtList.size == 0) {
      this.showData = false
      img.setVisible(true)
    } else {
      this.showData = true
      img.setVisible(false)
    }
  } //end of setVisibilityStatus

  /**
   * The lazy val is initialized on demand when first time they are used.
   * The pageParams variable calls determinePageParam method to set all the
   * parameters that are needed for Stock Assignment. If determinePageParam
   * is defined as variable it will not be available to pass it to yellow panel
   * so it is defined as a method
   */
  lazy val pageParams = loadPageParams

  def loadPageParams = {
    if (preSelFlEnty != null) {
      /** Set the page parameters when coming back from supplier communication screen */
      pageParameters.set("paramPUAR", preSelFlEnty.puar)
      pageParameters.set("paramSL", preSelFlEnty.sl)
      pageParameters.set("paramSid", preSelFlEnty.sid)
      pageParameters.set("paramSidName", preSelFlEnty.sidName)
      pageParameters.set("paramDelDay", RootApp.dateFormat format (preSelFlEnty.delDay))
      pageParameters.set("paramSupNo", preSelFlEnty.supNo)
      pageParameters.set("paramSupName", preSelFlEnty.supName)
      pageParameters.set("paramOrdNoInCondition", preSelFlEnty.orderNo)
      pageParameters.set("paramArtNos", preSelFlEnty.artNos)
      pageParameters.set("paramSubsysNos", preSelFlEnty.subsysNos)
      pageParameters.set("paramArtDesc", preSelFlEnty.artDesc)
      rootPageParameters = pageParameters
      log.debug("created rootPageParameters: " + rootPageParameters)
    } else if (rootPageParameters.getValues("paramPUAR").isEmpty()) {
      //In Store2 case store may not be available.
      val stInfo = storeInfo.headOption
       val (sid, sidName) = stInfo match {
        case Some(x) => (stInfo.get._1.toString(), stInfo.get._2)
        case _ => (0, 0)
      }
      /** Initial values (puar and valid from) assigned to DSD yellow panel */
      val selPuarOpt = rootSession.capture.get(rootSession.sel_puar)
      val selPuar = (selPuarOpt != None) match { case true => checkEksg(selPuarOpt.get.asInstanceOf[Int]); case false => rootSession.getEksg() }
      rootPageParameters.set("paramPUAR", selPuar)
      rootPageParameters.set("paramSL", RootApp.vl)
      rootPageParameters.set("paramSid", sid)
      rootPageParameters.set("paramSidName", sidName)
      rootPageParameters.set("paramSupNo", "")
      rootPageParameters.set("paramSupName", "")
      /* The Order day is set to current date */
      val paramDelDay = RootApp.dateFormat format new Date(System.currentTimeMillis())
      rootPageParameters.set("paramDelDay", paramDelDay)
      rootPageParameters.set("paramOrdNoInCondition", "")
      rootPageParameters.set("paramArtNos", "")
      rootPageParameters.set("paramSubsysNos", "")
      rootPageParameters.set("paramArtDesc", "")
      log.debug("created rootPageParameters: " + rootPageParameters)
      rootPageParameters
    } else {
      log.debug("got rootPageParameters: " + rootPageParameters)
      rootPageParameters
    } //end of setting parameters 
    rootPageParameters
  } //end of determinePageParam 

  /**
   * To get the filter entity
   */
  def getSelFilterEntity(): DSDOrdSelFilterEntity = {
    var entity: DSDOrdSelFilterEntity = null
    val isFromFilter = pageParameters.get("isFromFilter").toString
    log.debug("isFromFilter:" + isFromFilter + " preSelFlEnty:" + preSelFlEnty)
    //If entity is available in context(back to DSD functionality) , it assigned.
    if (preSelFlEnty != null) {
      entity = preSelFlEnty
      /**set user name*/
      entity.userID_=(getUserName())
    } else if (isFromFilter != null && isFromFilter.equals("true")) {
      var paramDelDay: Date = null
      /** main filter criteria */
      val paramPUAR = pageParameters.get("paramPUAR").toString()
      val paramSL = pageParameters.get("paramSL").toString()
      val paramSid = pageParameters.get("paramSid").toString()
      val paramSidName = pageParameters.get("paramSidName").toString()

      if (pageParameters.get("paramDelDay").toString().trim().equals("")) paramDelDay = null
      else paramDelDay = DateUtil.dateFormat.parse(pageParameters.get("paramDelDay").toString())

      val paramSupNo = pageParameters.get("paramSupNo").toString()
      val paramSupName = pageParameters.get("paramSupName").toString()
      val paramOrdsLst = pageParameters.get("paramOrdsLst").toString()
      val paramOrdNo = pageParameters.get("paramOrdNoInCondition").toString()
      val paramArtNos = pageParameters.get("paramArtNos").toString()
      val paramSubsysNos = pageParameters.get("paramSubsysNos").toString()      
      val paramArtDesc = pageParameters.get("paramArtDesc").toString()
      val prmsidsname = paramSid +" - " + paramSidName
          tranEnd = pageParameters.get("tranEnd").toString()
      
      /** create filter panel with selected data */
      entity = DSDOrdSelFilterEntity(paramSL.toInt, paramPUAR.toInt, paramSid.toInt, paramSidName, prmsidsname, paramDelDay, paramSupNo, paramSupName, paramOrdNo, paramArtNos,paramSubsysNos, paramArtDesc, paramOrdsLst)
      
      /**set user name*/
      entity.userID_=(getUserName())
      
      /** setting the selected puar and assortment into rootsession */
	  rootSession.capture.put(rootSession.sel_puar, paramPUAR.toInt)
    }
    entity
  } //end of getFilterEntity

  val selFLEnty = getSelFilterEntity

  //Get the DSD data from database
  getDsdOrderEntities()

  def getDsdOrderEntities(): Unit = {
    if (selFLEnty != null) {
      try {
        if (DateUtil.isPastDate(selFLEnty.delDay)) 
        	lbDsdArtList= getDsdGlue.getDsdOrdEntitiesByFilterParams() 
		else 
			lbDsdArtList = getDsdGlue.getDsdOrdEntities()
        setOrdNoInYellowPanel;
        tempDsdArtLb.clear
        //To avoid the unnecessary DB call, save the initially values of the objects.
        if (!lbDsdArtList.isEmpty) tempDsdArtLb.++=(UFMUtils.deepCopy(lbDsdArtList))
      } catch {
        case se: SQLException =>
          log.error("Loading article is failed :" , se)
          lbDsdArtList = ListBuffer[DSDOrdEntity]()
          showMsg("In memory data not loaded.Please contact Administrator...", "error")
        case e: Exception =>
          log.error(" Loading article is failed :" ,e)
          lbDsdArtList = ListBuffer[DSDOrdEntity]()
          showMsg("In memory data not loaded.Please wait for while...", "error")
      }
    }
  }

  /**set the order no in yellow panel*/
  def setOrdNoInYellowPanel() {
    if (selFLEnty.orderNo != null && !selFLEnty.orderNo.trim.equals("")) {
    	pageParams.set("paramOrdNoInCondition", selFLEnty.orderNo);
    	yellowPanel.setOrderNo
    }
  }

  /** clears the yellow panel mandatory data when user enters the order no that does not exist and it is not used any more*/
  def clearYPanelData() {
    val (sid, sidName) = storeInfo.head
    pageParams.set("paramPUAR", rootSession.getEksg())
    pageParams.set("paramSL", RootApp.vl)
    pageParams.set("paramSid", sid)
    pageParams.set("paramSidName", sidName)
    pageParams.set("paramSupNo", "")
    pageParams.set("paramSupName", "")
    val paramDelDay = RootApp.dateFormat format new Date(System.currentTimeMillis())
    pageParams.set("paramDelDay", paramDelDay)
    pageParams.set("paramArtNos", "")
    pageParams.set("paramArtDesc", "")
    yellowPanel.clearData
  }

  /**
   * creating the DIV Blocks, so one can address the DSD article Block
   */
  val showDataWmc = new WebMarkupContainer("showDataWmc") {
    override protected def onConfigure() = {
      setVisibilityAllowed(showData)
    }
  } //end of DSDartBlock wmc def   
  showDataWmc.setOutputMarkupId(true)
  showDataWmc.setOutputMarkupPlaceholderTag(true)

  var ordPanel: DSDOrdPanel = getDSDOrdPanel

  def getDSDOrdPanel: DSDOrdPanel = {
    if (lbDsdArtList != null && !lbDsdArtList.isEmpty) {
      ordPanel = new DSDOrdPanel("dsdOrdPanel", lbDsdArtList.toList,selFLEnty, this)
      showDataWmc.add(ordPanel)
      /** to set button panel according to Order status*/
      buttonPanel.isBtnPanelVisiable = if (!DateUtil.isPastDate(selFLEnty.delDay)) true else false
      buttonPanel.setButtonStatus(validate.getCurrentStatus(lbDsdArtList))
    }
    ordPanel
  } //end of getDSDOrdPanel

  //change the visibility
  setVisibilityStatus

  /**create Glue object with selected filter entity*/
  def getDsdGlue = {
   if (dsdOrdGlue == null) dsdOrdGlue = new DSDOrdGlue(selFLEnty)
    dsdOrdGlue
  } //end of getDsdGlue

  def showMsg(msg: String, msgType: String): Unit = {
    msgType match {
      case "info" => info(msg)
      case "error" => error(msg)
      case _ => "Not supported type"
    } //end of match
    add(feedbackPanel)
  } //end of showMsg  

  /**
   * To do the initial operations of a page
   */
  override def onInitialize() {
    log.debug("entering onInitialize()")
    super.onInitialize()
    this add showDataWmc
    log.debug("leaving onInitialize()")
   
    if(tranEnd !="" || tranEnd !=null){
    log.info(s"${tranEnd} submitparameters: " + pageParameters)
    pageParameters.remove("tranBegin", RootAppConstants.TRANS_BEGIN)
    }    
  } //end of onInitialize

  /**check user role is full access or read access */
  def isFullAccess: Boolean = if (dsdUserRole == UserRole.FULLACCESS) true else false

}//end of class.