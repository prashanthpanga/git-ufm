package net.metrosystems.ufm.palfactor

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
import net.metrosystems.base.web.{ RootApp, RootAppConstants, RootWebpage }
import java.util.Date
import scala.collection.mutable.ListBuffer
import scala.collection.immutable.HashMap
import scala.collection.mutable.ListMap
import net.metrosystems.ufm.common.util.UFMUtils
import java.sql.SQLException
import net.metrosystems.ufm.common.user.UserRole
import net.metrosystems.ufm.projectarticle.ProjectArtScreen
import net.metrosystems.ufm.palfactor.entity.{ PalFactorEntity, PalFactorSelFilterEntity }
import net.metrosystems.ufm.palfactor.comp.{ PalFactorYellowPanel, PalFactorPanel }
import org.apache.wicket.spring.injection.annot.SpringBean
import net.metrosystems.ufm.palfactor.service.PalFactorService
import net.metrosystems.base.util.StateChangeType

class PalFactorScreen(val pageParameters: PageParameters = new PageParameters()) extends RootWebpage(pageParameters) {

  def pageCaption(): String = { "Pallet Factor" }
  def content(): String = { "Pallet Factor" }

  var filterImg = false

  var lbPFArtList = List[PalFactorEntity]()

  var tempFltrEnty: PalFactorSelFilterEntity = null
  var tempModalFltrEnty: PalFactorEntity = null
  //  var glue: PalFactorGlue = null
  @SpringBean
  var palFactorService: PalFactorService = _

  lazy val pageParams = loadPageParams

  def loadPageParams = {
    if (isArtTermAvailable) {
      val eksg = pageParameters.get("eksg")
      pageParameters.set("paramPUAR", eksg)
      //call the  CheckBubpToCB
      /* The Validfrom is set to current date if paramValidfrom is null or empty */
     pageParameters.set("paramArtNos", pageParameters.get("paramArtNos"))
      pageParameters.set("paramArtDesc", if (pageParameters.get("paramArtDesc").isNull()) "" else pageParameters.get("paramArtDesc"))
      pageParameters.set("paramSupNos", if (pageParameters.get("paramSupNos").isNull()) "" else pageParameters.get("paramSupNos"))
      pageParameters.set("paramBlockingCode", "0 + 2")
      rootPageParameters = pageParameters
      rootPageParameters
    } else if (rootPageParameters.getValues("paramPUAR").isEmpty()) {
      /** Initial values (puar and valid from) assigned to PMYellow panel */
      val eksg = rootSession.getEksg()
      rootPageParameters.set("paramPUAR", eksg)
      rootPageParameters.set("paramBlockingCode", "0 + 2")
      rootPageParameters.set("paramAssortment", " ")
      
      log.debug("created rootPageParameters: " + rootPageParameters)
      rootPageParameters
    } else {
      log.debug("got rootPageParameters: " + rootPageParameters)
      rootPageParameters
    } //end of setting parameters 
    rootPageParameters
  } //end of determinePageParam 

  def isArtTermAvailable(): Boolean = !pageParameters.get("isAA").isEmpty
  def isArtAvailableFilter(): Boolean = !pageParameters.get("isAAFilter").isEmpty()

  val session = getSession().asInstanceOf[RootSession]

  val df = rootSession.dateFormat
  /** To decide whether the search results need to be shown or not */
  var showData = false;

  var validate = new PalFactorValidation(this)
  /** to get logged in user */
  val PFUserRole = validate.getPFUserRole

  /** Yellow Panel --Button Panel and Empty image */
  var yelPanel: PalFactorYellowPanel = null
  def yellowPanel = getYellowPanel
  def getYellowPanel(): PalFactorYellowPanel = {
    if (yelPanel == null) { yelPanel = new PalFactorYellowPanel("yellowPanel", pageParams, this) }
    yelPanel
  } //end getYellowpanel

  var btnPanel: PalFactorButtonPanel = null
  def buttonPanel = getButtonPanel
  def getButtonPanel: PalFactorButtonPanel = {
    if (btnPanel == null) { btnPanel = new PalFactorButtonPanel("buttonPanel", this) }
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
    if (lbPFArtList.size == 0) {
      this.showData = false
      img.setVisible(true)
    } else {
      this.showData = true
      img.setVisible(false)
    }
  } //end of setVisibilityStatus

  /**
   * To get the filter entity
   */
  def getSelFilterEntity(): Option[PalFactorSelFilterEntity] = {
    var entity: Option[PalFactorSelFilterEntity] = None
    /** main filter criteria */
    var prmPuar = pageParameters.get("paramPUAR").toString()
    var prmAssortment = pageParameters.get("paramAssortment").toString()
    var prmArtNos = pageParameters.get("paramArtNos").toString()
    var prmArtVariant = pageParameters.get("paramArtVariant").toString()
    var prmArtBundle = pageParameters.get("paramSupBundle").toString()
    var prmSupNos = pageParameters.get("paramSupNos").toString()
    var prmBlockingCode = pageParameters.get("paramBlockingCode").toString()

    /** create filter panel with selected data */
    entity = Some(PalFactorSelFilterEntity(
      if (prmPuar != null) prmPuar.toInt else 0,
      prmAssortment,
      prmArtNos,
      prmArtVariant,
      prmArtBundle,
      prmSupNos,
      prmBlockingCode))
    /**set user name*/
    //      entity.get.userID_=(getUserName())
    //set the update bubp value in isBubpToCB
    entity
  } //end of getFilterEntity

  val selFLEnty = getSelFilterEntity

  /**Get the selected filter data information*/
  getSelFlEntyInfo()

  def getSelFlEntyInfo(): Unit = {
    if (selFLEnty != None) {
      try {
        lbPFArtList = palFactorService.doLoadAll(getSelFilterEntity.get)
      } catch {
        case se: SQLException =>
          log.error("Loading article is failed :" , se)
          lbPFArtList = List[PalFactorEntity]()
        case e: Exception =>
          log.error(" Loading article is failed :" ,e)
          lbPFArtList = List[PalFactorEntity]()
          showMsg("Please wait, while the Price Maintenance is Loading...", "error")
      }
    }
  }

  val showDataWmc = new WebMarkupContainer("showDataWmc") {
    override protected def onConfigure() = {
      setVisibilityAllowed(showData)
    }
  } //end of showDataWmc  def   
  showDataWmc.setOutputMarkupId(true)
  showDataWmc.setOutputMarkupPlaceholderTag(true)

  var pfPanel: PalFactorPanel = getPFPanel

  def getPFPanel: PalFactorPanel = {
    if (lbPFArtList != null && !lbPFArtList.isEmpty) {
      pfPanel = new PalFactorPanel("pfPanel", lbPFArtList, this)
      pfPanel.selectedRow = pfPanel.masterList.head
      //buttonPanel.isEditEnabled = true
      if (pfPanel.selectedRow.isUFMValue) {
        buttonPanel.isDeleteEnabled = true
        }else {
          buttonPanel.isDeleteEnabled = false
        }
      showDataWmc.add(pfPanel)
      //display the record information message 
      validate.DisplayMsg
    } else {
      buttonPanel.isEditEnabled = false
      buttonPanel.isDeleteEnabled = false
    }
    pfPanel
  }

  //change the visibility
  setVisibilityStatus

  /**
   * updates order panel and yellow panel
   * called when save button is clicked on button panel
   */
  def doRefresh(target: AjaxRequestTarget) = {
    log.info("Palet factor called doRefresh() method......")
    try{
    removeMsg(target)
    lbPFArtList = Nil
    lbPFArtList = palFactorService.doLoadAll(getSelFilterEntity.get)
    if (!lbPFArtList.isEmpty && pfPanel != null) {
      if (pfPanel.masterList!=null) pfPanel.masterList.clear()
      var temp = lbPFArtList.sortWith((a, b) => (a.artNr < b.artNr))
      if (temp.size > 1000) temp = temp.dropRight(1)
      pfPanel.masterList.++=(temp)
      target.add(pfPanel.mainwmc)
      //display the record information message
      validate.DisplayMsg
      pfPanel.selectedRow = pfPanel.masterList.head
      buttonPanel.isEditEnabled = true
      if (pfPanel.selectedRow.isUFMValue) {buttonPanel.isDeleteEnabled = true}
    }
    setVisibilityStatus
    }catch{
      case ex:Exception => log.error("PalFactor refresh button failed", ex)
      
    }
  } //end of doRefresh

  /**Get the user name*/
  val userId = rootSession.userId()
  /**Trim the supllier name up to 12 characters...*/
  def getUserName() = if (userId != null && userId.length() > 12) userId.substring(0, 11) else userId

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
    log.info("entering onInitialize()")
    super.onInitialize()
    this add showDataWmc
    log.info("leaving onInitialize()")
  } //end of onInitialize

  /**check user role is full access or read access */
  def isFullAccess: Boolean = if (PFUserRole == UserRole.FULLACCESS) true else false

  def doSync(target: AjaxRequestTarget) {
  var userId = getSession().asInstanceOf[RootSession].userId
      if (userId.length() > 12) {
        userId = userId.substring(0, 12)
      }

    palFactorService.doSync(pfPanel.masterList, userId)
    pfPanel.masterList.foreach(a => a.setChangeType(StateChangeType.NONE))
    doRefresh(target)
  }
}