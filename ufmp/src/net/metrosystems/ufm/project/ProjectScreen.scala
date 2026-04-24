package net.metrosystems.ufm.project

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
import java.util.Date
import scala.collection.mutable.ListBuffer
import net.metrosystems.ufm.common.calc.ArtVarGeb
import scala.collection.immutable.HashMap
import scala.collection.mutable.ListMap
import net.metrosystems.ufm.common.util.UFMUtils
import java.sql.SQLException
import net.metrosystems.ufm.common.user.UserRole
import net.metrosystems.ufm.project.entity.ProjectEntity
import net.metrosystems.ufm.project.entity.ProjectSelFilterEntity
import net.metrosystems.ufm.project.comp.ProjectYellowPanel
import net.metrosystems.ufm.project.comp.ProjectPanel
import net.metrosystems.ufm.project.entity.InitialProjectEntity
import net.metrosystems.ufm.project.entity.ProjectGlue
import net.metrosystems.ufm.project.entity.InitialProjectEntity
import org.apache.wicket.Component
import net.metrosystems.ufm.project.entity.InitialProjectEntity
import net.metrosystems.ufm.project.entity.InitialProjectEntity
import net.metrosystems.ufm.project.comp.ProjectAddPanel
import net.metrosystems.base.web.component.MSModalWindow
import org.apache.wicket.markup.html.form.Form
import net.metrosystems.ufm.project.entity.ProjectOperations

class ProjectScreen(val pageParameters: PageParameters = new PageParameters()) extends RootWebpage(pageParameters) {

 
  def content(): String = { "Assortment Screen" }
 ///def pageCaption(): String = { "Assortment Overview" }
  def pageCaption(): String =  getKeyVal("mainmenu_projectoverview")
  var filterImg = false
  /**collect the database entities*/
  var lbProjectList = ListBuffer[ProjectEntity]()

  var tempFltrEnty: ProjectSelFilterEntity = null
  var proGlue: ProjectGlue = null

  val vlHierLfd = RootApp.vl_HierLfd

  /** To decide whether the search results need to be shown or not */
  var showData = false
  val session = getSession().asInstanceOf[RootSession]
  val assrtdbList = session.userAssortmentsWthAllStatus
  val allPuarList =session.getAllEksg

  val validate = new ProjectValidation(this)
  /** to get logged in userrole */
  val projectUserRole = validate.getProjectUserRole
  var userRoles1 =  ListBuffer[Int]()
  session.userRoles.foreach(ue => userRoles1.append(ue.funcID))
  var operation = new ProjectOperations(this)
  
  /** To get Preferred puar's based on user permissions */
  val responsiblePuars = session.preferredPuars

  /** Yellow Panel --Button Panel and Empty image */
  var yelPanel: ProjectYellowPanel = null
  def yellowPanel = getYellowPanel
  def getYellowPanel(): ProjectYellowPanel = {
    if (yelPanel == null) { yelPanel = new ProjectYellowPanel("yellowPanel", pageParams, this) }
    yelPanel
  } //end getYellowpanel

  var btnPanel: ProjectButtonPanel = null
  def buttonPanel = getButtonPanel
  def getButtonPanel: ProjectButtonPanel = {
    if (btnPanel == null) { btnPanel = new ProjectButtonPanel("buttonPanel", this) }
    btnPanel
  } //end getButtonPanel

  val img = new Image("empty", new ContextRelativeResource("/img/emptySet.png"))
  img.setVisible(!showData)
  this.add(img)

  var btnPanelShown =false 

  val initVaules = InitialProjectEntity()

  /**
   * Switch webmarkupcontainer's On/Off
   */
  def setVisibilityStatus(): Unit = {
    if (lbProjectList.size == 0) {
      this.showData = false
      img.setVisible(true)
    } else {
      this.showData = true
      img.setVisible(false)
    }
  } //end of setVisibilityStatus

  

  /**
   * To update the status of project based on their validity
   */
  def getUpdateStatus(): Unit = {
    if (selFLEnty != null) {
      try {
        getprojectGlue.getUpdateStatus()
      } catch {
        case se: SQLException =>
          log.error("Loading project status are failed :" , se)
        case e: Exception =>
          log.error(" Loading project status  is failed :" ,e)
          showMsg("Loading project status  is failed...", "error")
      }
    }
  }

  /**
   * The lazy val is initialized on demand when first time they are used.
   * The pageParams variable calls determinePageParam method to set all the
   * parameters that are needed for Stock Assignment. If determinePageParam
   * is defined as variable it will not be available to pass it to yellow panel
   * so it is defined as a method
   */
  lazy val pageParams = loadPageParams

  def loadPageParams = {
    val isFromFilter = pageParameters.get("isFromFilter").toString
    if (isFrmReportScreen) {
      /** Initial status values assigned to Project yellow panel */
      rootPageParameters.set("paramNew", if (pageParameters.get("paramNew").isNull) initVaules._new else pageParameters.get("paramNew").toBoolean())
      rootPageParameters.set("paramOpen", if (pageParameters.get("paramOpen").isNull) initVaules.open else pageParameters.get("paramOpen").toBoolean())
      rootPageParameters.set("paramInWork", if (pageParameters.get("paramInWork").isNull) initVaules.inWork else pageParameters.get("paramInWork").toBoolean())
      rootPageParameters.set("paramInPrep", if (pageParameters.get("paramInPrep").isNull) initVaules.inPrep else pageParameters.get("paramInPrep").toBoolean())
      rootPageParameters.set("paramClosed", if (pageParameters.get("paramClosed").isNull) initVaules.closed else pageParameters.get("paramClosed").toBoolean())
      rootPageParameters.set("paramSelDay", if (pageParameters.get("paramSelDay").isNull) initVaules.selDay else pageParameters.get("paramSelDay"))
      rootPageParameters.set("paramProName", if (pageParameters.get("paramProName").isNull) initVaules.proName else pageParameters.get("paramProName"))
      log.debug("created rootPageParameters: " + rootPageParameters)
      buttonPanel.setButtonStatus("REPORTSCREEN")
      rootPageParameters

    } else if (isFromFilter == null || !isFromFilter.equals("true")) {
      /** Initial status values assigned to Project yellow panel */
      rootPageParameters.set("paramNew", initVaules._new)
      rootPageParameters.set("paramOpen", initVaules.open)
      rootPageParameters.set("paramInWork", initVaules.inWork)
      rootPageParameters.set("paramInPrep", initVaules.inPrep)
      rootPageParameters.set("paramClosed", initVaules.closed)
      rootPageParameters.set("paramSelDay", initVaules.selDay)
      rootPageParameters.set("paramProName", initVaules.proName)
      log.debug("created rootPageParameters: " + rootPageParameters)
      rootPageParameters
    } else {
      log.debug("got rootPageParameters: " + rootPageParameters)
      rootPageParameters
    } //end of setting parameters 
    rootPageParameters
  } //end of determinePageParam 

  /** To decide screen is loaded from reports screen or not*/
  def isFrmReportScreen(): Boolean = !pageParameters.get("isReprotScreen").isEmpty()
  def isReportAvailableFilter(): Boolean = !pageParameters.get("isReportFilter").isEmpty()

  /**
   * Retrieve the selected project entity from context
   */
  val selProEnty = new UFMUtils().getProjectData(session.userId())

  /**
   * To get the filter entity
   */
  def getSelFilterEntity(): ProjectSelFilterEntity = {
    var entity: ProjectSelFilterEntity = null
    val isFromFilter = pageParameters.get("isFromFilter").toString
    log.debug("isFromFilter:" + isFromFilter)
    /** from report screen criteria */
    if (isFrmReportScreen && initVaules != null) {
      if (isReportAvailableFilter) {
        var paramSelDay: Date = null
        val paramNew = pageParameters.get("paramNew").toBoolean()
        val paramOpen = pageParameters.get("paramOpen").toBoolean()
        val paramInWork = pageParameters.get("paramInWork").toBoolean()
        val paramInPrep = pageParameters.get("paramInPrep").toBoolean()
        val paramClosed = pageParameters.get("paramClosed").toBoolean()
        val paramProName = pageParameters.get("paramProName").toString()
        if (!pageParameters.get("paramSelDay").toString().trim().equals("")) paramSelDay = DateUtil.dateFormat.parse(pageParameters.get("paramSelDay").toString())
        entity = ProjectSelFilterEntity(paramNew, paramOpen, paramInWork, paramInPrep, paramClosed, paramSelDay, paramProName)
      } else { entity = ProjectSelFilterEntity(initVaules._new, initVaules.open, initVaules.inWork, initVaules.inPrep, initVaules.closed, null, "") }
      entity.userID_=(session.userId()) //set the user id
      entity.userRole_=(userRoles) //set the user role 
      entity.resPuars_=(responsiblePuars) //set the responsible puar of login user. 
    } else if (isFromFilter != null && isFromFilter.equals("true")) {
      var paramSelDay: Date = null
      /** main filter criteria */
      val paramNew = pageParameters.get("paramNew").toBoolean()
      val paramOpen = pageParameters.get("paramOpen").toBoolean()
      val paramInWork = pageParameters.get("paramInWork").toBoolean()
      val paramInPrep = pageParameters.get("paramInPrep").toBoolean()
      val paramClosed = pageParameters.get("paramClosed").toBoolean()
      val paramProName = pageParameters.get("paramProName").toString()

      if (!pageParameters.get("paramSelDay").toString().trim().equals("")) paramSelDay = DateUtil.dateFormat.parse(pageParameters.get("paramSelDay").toString())
      /** create filter panel with selected data */
      entity = ProjectSelFilterEntity(paramNew, paramOpen, paramInWork, paramInPrep, paramClosed, paramSelDay, paramProName)
      entity.userID_=(session.userId())
       entity.userRole_=(userRoles) //set the user role 
      entity.resPuars_=(responsiblePuars) //set the responsible puar of login user. 
    } else if (initVaules != null) {
      entity = ProjectSelFilterEntity(initVaules._new, initVaules.open, initVaules.inWork, initVaules.inPrep, initVaules.closed, null, "")
      entity.userID_=(session.userId()) //set the user id
      entity.userRole_=(userRoles) //set the user role 
      entity.resPuars_=(responsiblePuars) //set the responsible puar of login user. 
    } else {
      log.error("Intially data not found")
    }
    entity
  } //end of getFilterEntity

  val selFLEnty = getSelFilterEntity

  //getUpdateStatus() checking  at application level, no need to check here. 
  getProjectEntities()

  /** To get All Projects data Based on input data*/
  def getProjectEntities(): Unit = {
    if (selFLEnty != null) {
      try {
        lbProjectList = getprojectGlue.getprojectEntities
        btnPanelShown=true
      } catch {
        case se: SQLException =>
          log.error("Loading projects are failed :" , se)
          lbProjectList = ListBuffer[ProjectEntity]()
          showMsg("Assortment data loaded process failed.", "error")
        case e: Exception =>
          log.error(" Loading article is failed :" ,e)
          lbProjectList = ListBuffer[ProjectEntity]()
          showMsg("Assortment data loaded process failed.", "error")
      }
    }
  }

  //change the visibility
  setVisibilityStatus

  /**
   * creating the DIV Blocks, so one can address the Project Block
   */
  val showDataWmc = new WebMarkupContainer("showDataWmc") {
    override protected def onConfigure() = {
      setVisibilityAllowed(showData)
    }
  } //end of showDataWmc    
  showDataWmc.setOutputMarkupId(true)
  showDataWmc.setOutputMarkupPlaceholderTag(true)

  var ordPanel: ProjectPanel = getProjectPanel

  def getProjectPanel: ProjectPanel = {
    if (lbProjectList != null && !lbProjectList.isEmpty) {
      ordPanel = new ProjectPanel("projectPanel", lbProjectList.toList, this)
      if (ordPanel.selectedRow != null) buttonPanel.setButtonStatus(ordPanel.selectedRow.status,ordPanel.selectedRow.validUntil)
      showDataWmc.add(ordPanel)
      // for given additional criteria to check  any project exists or not !
      validate.isValidAdlFilterCriteria(selFLEnty, lbProjectList)
    }
    ordPanel
  } //end of getProjectPanel
  
   val modalform = new Form("modalform")
  val modal = new MSModalWindow("proAddPanel")

  modalform add modal
  this add modalform

  /** Opens a dialog to perform operations on selected assortment and to create a new assortment*/
  def openAddProModel(target: AjaxRequestTarget, mode: String) {
   val selectedRow =   if(ordPanel != null && ordPanel.selectedRow != null) ordPanel.selectedRow else ProjectEntity(null, 0, DateUtil.getNextDayDate(), DateUtil.getNextDayDate(), null, 0, RootApp.vl, true, 0, false,false,null,null,null,null,false,false,false,0,0,0)
    var addPanel = new ProjectAddPanel(modal.getContentId(), selectedRow, this, mode, modal)
    modal.setInitialWidth(565)
    modal.setInitialHeight(600)
    modal.setContent(addPanel)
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
   
    /**
   * To open the search article panel.
   */
  def callSelProject(target: AjaxRequestTarget, mode: String): Unit = {
    try {
      removeMsg(target)
      openAddProModel(target, mode)
    } catch { case e: Throwable => log.error("",e) }

  }

  /**create Glue object with selected filter entity*/
  def getprojectGlue = {
    if (proGlue == null) proGlue = new ProjectGlue(selFLEnty)
    proGlue
  } //end of getprojectGlue

  /** Display info and error messages in feedback panel.*/
  def showMsg(msg: String, msgType: String): Unit = {
    msgType match {
      case "info" => info(msg)
      case "error" => error(msg)
      case _ => "Not supported type"
    } //end of match
    add(feedbackPanel)
  } //end of showMsg  

  /**Assortment Mode*/
  val MODE_NEW = "NEW"
  val MODE_EDIT = "EDIT"
 // val MODE_CHNG_PER = "CHANGE_PERIOD"
  val MODE_COPY = "COPY"

  /**
   * To do the initial operations of a page
   */
  override def onInitialize() {
    log.info("entering onInitialize()")
    super.onInitialize()
    this add showDataWmc
    log.info("leaving onInitialize()")
  } //end of onInitialize

  /**check user role is full access or read access */
  def isFullAccess: Boolean = if (projectUserRole == UserRole.FULLACCESS) true else false

}//end of class.