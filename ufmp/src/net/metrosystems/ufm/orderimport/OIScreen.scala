package net.metrosystems.ufm.orderimport

import java.text.NumberFormat
import scala.annotation.serializable
import scala.collection.mutable.HashMap
import scala.collection.mutable.ListBuffer
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.markup.html.image.Image
import org.apache.wicket.request.mapper.parameter.PageParameters
import org.apache.wicket.request.resource.ContextRelativeResource
import net.metrosystems.base.util.DateUtil
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.RootApp
import net.metrosystems.base.web.RootAppConstants
import net.metrosystems.base.web.RootWebpage
import net.metrosystems.base.web.component.MSModalWindow
import net.metrosystems.base.web.component.util.MSCompSettings
import net.metrosystems.base.web.component.wmc.MSWebMarkupContainer
import net.metrosystems.base.web.session.RootSession
import net.metrosystems.ufm.common.masterdata.AssortmentEntity
import net.metrosystems.ufm.orderimport.comp.OIFileUploadModalPanel
import net.metrosystems.ufm.orderimport.comp.OIPanel
import net.metrosystems.ufm.orderimport.entity.OIFilterEntity
import net.metrosystems.ufm.orderimport.entity.OIInfoEntity
import net.metrosystems.ufm.orderimport.entity.OIReadGlue
import net.metrosystems.ufm.orderimport.entity.OICUDGlue
import net.metrosystems.ufm.orderimport.comp.OIHolidayPanel
import net.metrosystems.ufm.orderimport.entity.OIEntity

/**
 * Main screen for OrderImport, based on the selected type the respective panels will be loaded.
 */
class OIScreen(val pageParameters: PageParameters = new PageParameters()) extends RootWebpage(pageParameters) {
  def pageCaption(): String = { getKeyVal("oiTitle") }
  def content(): String = { "OI Screen" }
  val NO_TYP = "*"
  var tranEnd = ""
  var numFormat = NumberFormat.getNumberInstance(RootApp.getDBLocale4Number)
  
   var oiREADGlue:OIReadGlue = null
   var oicudglue:OICUDGlue =null

   /* Load all existing stores */

  var validate = new OIValidation(this)
  val assrtLi: List[AssortmentEntity] = rootSession.userAssortments
  val MoqPermap=RootApp.moqPercmap(assrtLi)

  val assortNameIdMap = HashMap(assrtLi map { a => (a.assrtName, a.projektID) }: _*)

  val oiUserRole = validate.getOMUserRole(this)
  var filterImg = false
  var btnPanel: OIButtonPanel = null
  var showData = false;
  var lbOIInfoList = ListBuffer[OIInfoEntity]()

  /* To decide whether the empty image need to be shown or not */
  var isDataExists = true;
  var dcDBList = RootApp.proxyMD.getDCInfoMap().keys.toList.map(s => s.toString())

  /* Filter -- Yellow Panel */
  var yelPanel: OIYellowPanel = null
  def yellowPanel = getYellowPanel
  def getYellowPanel(): OIYellowPanel = {
    if (yelPanel == null) { yelPanel = new OIYellowPanel("yellowPanel", pageParam, this) }
    yelPanel
  }

  val img = new Image("empty", new ContextRelativeResource("/img/emptySet.png"))
  img.setVisible(false)
  this.add(img)

  /* Button panel, get the required button panel */
  def buttonPanel = getButtonPanel
  def getButtonPanel() = new OIButtonPanel("buttonPanel", this)
  
  //end getButtonPanel
  
  val modalform = new Form("modalform")
  val modal = new MSModalWindow("fileUploadPanel")

  modalform add modal
  this add modalform
  
  
  
  
  /** Opens a dialog to perform upload the data files*/
  def openFileUploadModel(target: AjaxRequestTarget) {
    var addPanel = new OIFileUploadModalPanel(modal.getContentId(), modal,  this)
    modal.setInitialWidth(565)
    modal.setInitialHeight(400)
    modal.setContent(addPanel)
    
     /* To set the focus component */
      modal.setTitle(getKeyVal("oiFileUploadTiltle"))
      target.focusComponent(addPanel)
    /*
     * The Reason for:
     * 		target.append.....
     * is to avoid the Warning "Do you want to navigate away from this page"
     * Which opens up upon reloading the current page with a modal dialog open
     * Source: http://apache-wicket.1842946.n4.nabble.com/How-to-redirect-from-a-ModalWindow-td1889646.html
     */
    target.appendJavaScript("Wicket.Window.unloadConfirmation = false;");
     modal.show(target)
  } //end openModal
  
  
   def openFileUploadModelDateChange(target: AjaxRequestTarget,sdr:OIInfoEntity) {
    var addPanel = new OIHolidayPanel(modal.getContentId(), modal,  this,sdr)
    modal.setInitialWidth(1150)
    modal.setInitialHeight(400)
    modal.setContent(addPanel)
    
    /* To set the focus component */
    modal.setTitle(getKeyVal("oiHolidayPanelTitle"))
    target.focusComponent(addPanel)
      
    /*
     * The Reason for:
     *    target.append.....
     * is to avoid the Warning "Do you want to navigate away from this page"
     * Which opens up upon reloading the current page with a modal dialog open
     * Source: http://apache-wicket.1842946.n4.nabble.com/How-to-redirect-from-a-ModalWindow-td1889646.html
     */
    target.appendJavaScript("Wicket.Window.unloadConfirmation = false;");
     modal.show(target)
  } //end openModal
  
  
  /* 
   * Retrieve the selected filter entity from supplier communication screen on return
   */
  val preSelFlEnty = if (pageParameters.getValues("isFromfilter").isEmpty()) null else pageParameters.get("isFromfilter").toString()

  /* The lazy val is initialized on demand when first time they are used.
   * The pageParam variable calls determinePageParam method to set all the 
   * parameters that are needed for Stock Assignment. If determinePageParam
   * is defined as variable it will not be available to pass it to yellow panel
   * so it is defined as a method */
  lazy val pageParam = loadPageParams

  def loadPageParams = {

    if (preSelFlEnty != null) {
      pageParameters.set("paramPUAR", pageParameters.get("paramPUAR").toString())
      pageParameters.set("paramAssortment", pageParameters.get("paramAssortment").toString())
      pageParameters.set("paramOrderDay", pageParameters.get("paramOrderDay").toString)

    } else {
      /* Capture the selected puar */
      val selPuarOpt = rootSession.capture.get(rootSession.sel_puar)
      val selPuar = (selPuarOpt.isDefined) match { case true => checkEksg(selPuarOpt.get.asInstanceOf[Int]); case false => rootSession.getEksg() }
      rootPageParameters.set("paramPUAR", selPuar )
      rootSession.capture.put(rootSession.sel_puar,selPuar)

      /* Capture the selected assortment */
      val selAssort = if (rootSession.capture.get(rootSession.sel_assort).isDefined) rootSession.capture.get(rootSession.sel_assort).get + "" else ""
      val reqAssortment = validate.getPuarAssortment(rootPageParameters.get("paramPUAR").toInt(), assrtLi, selAssort)
      rootPageParameters.set("paramAssortment", reqAssortment)
      rootSession.capture.put(rootSession.sel_assort, rootPageParameters.get("paramAssortment").toString())

      rootPageParameters.set("paramOrderDay", rootSession.dateFormat format (DateUtil.getDate("")))
    }

    rootPageParameters
  } //end of determinePageParam 
  
  val selFLEnty = getFilterEntity

  /**
   * To get the filter entity
   */
  def getFilterEntity(): OIFilterEntity= {
    var entity: OIFilterEntity = null
    try {
      if (!rootPageParameters.getValues("paramPUAR").isEmpty()) {
        val selPuar = pageParameters.get("paramPUAR").toString().toInt
        val selAssortment = pageParameters.get("paramAssortment").toString()
        
         tranEnd = pageParameters.get("tranEnd").toString()

        val selOrdDay = {
          if (pageParameters.get("paramOrderDay").toString == null || pageParameters.get("paramOrderDay").toString == "") null
          else getSession().asInstanceOf[RootSession].dateFormat.parse(pageParameters.get("paramOrderDay").toString)
        }
        entity = OIFilterEntity(selPuar,  selOrdDay, "FileName")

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
  } //end of getFilterEntity
  
   /**create Glue object with selected filter entity*/
  def getOIReadGlue = {
    if (oiREADGlue == null) oiREADGlue = new OIReadGlue(Option(selFLEnty))
    oiREADGlue
  } //end of getOIReadGlue
  
  
  
  def getOICUDGlue={
    if (oicudglue == null) oicudglue = new OICUDGlue(Option(selFLEnty))
    oicudglue
    
  }
  

  /**
   * creating the DIV Blocks, so one can address the article and DC block in one call and the store Block
   */
  val showDataWmc = MSWebMarkupContainer("showData")(MSCompSettings(() => isDataExists, () => true))
  showDataWmc.setOutputMarkupId(true)
  showDataWmc.setOutputMarkupPlaceholderTag(true)
  
  
  /**
   * Switch additional filter image webmarkupcontainer's On/Off
   */
  def setVisibilityStatus(isEmpty:Boolean): Unit = {
    if (isEmpty) {
      this.showData = false
      img.setVisible(true)
    } else {
      this.showData = true
      img.setVisible(false)
    }
  } //end of setVisibilityStatus

  var oiPanel: OIPanel = getRequiredPanel
  oiPanel.setOutputMarkupId(true)
  showDataWmc add (oiPanel)

  def getRequiredPanel(): OIPanel = {
    var result: OIPanel = new OIPanel("OrdTypePanel", this)
    result.setVisibilityAllowed(showData)
    result
  } //end of getRequiredPanel 
  

  /**
   * To do the initial operations of a page
   */
  override def onInitialize() {
    log.info("entering onInitialize()")
    super.onInitialize()
    this add showDataWmc

    log.info("leaving onInitialize()")
    if(tranEnd !="" || tranEnd !=null){
    log.info(s"${tranEnd} submitparameters: " + pageParameters)
    pageParameters.remove("tranBegin", RootAppConstants.TRANS_BEGIN)
    }
  } //end of onInitialize	

  /* Utility methods to fetch the required data/objects */
  def getSelDc = pageParameters.get("paramDc").toString().toInt
  def getSelOrdType = pageParameters.get("paramOrderType").toString()
  def isNewDist: Boolean = {
    val isNewDist = pageParameters.get("paramIsNewDist")
    if (!isNewDist.isNull() && !isNewDist.isEmpty()) isNewDist.toBoolean()
    else false
  }

  /* Check user role is full access or read access, and is it history. */
  def isFullAccess: Boolean = validate.isFullAccess

  /* To check only whether user has full access or not */
  def isValiduser: Boolean = validate.isValidUser
}//end of class.