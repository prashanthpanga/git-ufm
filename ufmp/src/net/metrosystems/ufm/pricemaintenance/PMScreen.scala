package net.metrosystems.ufm.pricemaintenance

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
import net.metrosystems.ufm.pricemaintenance.entity.{ PMGlue, PMSelFilterEntity, PMEntity }
import net.metrosystems.ufm.pricemaintenance.comp.{ PMPanel, PMYellowPanel }
import net.metrosystems.ufm.pricemaintenance.entity.PMGlue
import net.metrosystems.ufm.pricemaintenance.entity.PMEntity
import net.metrosystems.ufm.projectarticle.ProjectArtScreen

/**
 * Main screen for PMScreen, based on the selected information the data  will be loaded.
 */
class PMScreen(val pageParameters: PageParameters = new PageParameters()) extends RootWebpage(pageParameters) {

  def pageCaption(): String = { "Price Maintenance" }
  def content(): String = { "PM Screen" }

  var filterImg = false

  var lbPMArtList = List[PMEntity]()

  var tempFltrEnty: PMSelFilterEntity = null
  var tempModalFltrEnty: PMEntity = null
  var pmGlue: PMGlue = null
  var isBubpToCB = false
  
  val session = getSession().asInstanceOf[RootSession]

  val df = rootSession.dateFormat
  /** To decide whether the search results need to be shown or not */
  var showData = false;

  var validate = new PMValidation(this)
  /** to get logged in user */
  val PMUserRole = validate.getPMUserRole

  /** Yellow Panel --Button Panel and Empty image */
  var yelPanel: PMYellowPanel = null
  def yellowPanel = getYellowPanel
  def getYellowPanel(): PMYellowPanel = {
    if (yelPanel == null) { yelPanel = new PMYellowPanel("yellowPanel", pageParams, this) }
    yelPanel
  } //end getYellowpanel

  var btnPanel: PMButtonPanel = null
  def buttonPanel = getButtonPanel
  def getButtonPanel: PMButtonPanel = {
    if (btnPanel == null) { btnPanel = new PMButtonPanel("buttonPanel", this) }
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
    if (lbPMArtList.size == 0) {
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
    if (isArtTermAvailable) {
      val eksg = pageParameters.get("eksg")
      val ibcType= pageParameters.get("paramIbc")
      pageParameters.set("paramPUAR", eksg)
      pageParameters.set("paramIbc", ibcType)
      //call the  CheckBubpToCB
      CheckBubpToCB(eksg.toInt())
      /* The Validfrom is set to current date if paramValidfrom is null or empty */
      try {
       var paramValidFrom = if (!pageParameters.get("paramValidFrom").isNull() && !pageParameters.get("paramValidFrom").equals("") )  pageParameters.get("paramValidFrom").toString()
       else  RootApp.dateFormat format new Date(System.currentTimeMillis())
       rootPageParameters.set("paramValidFrom", paramValidFrom)
       } catch {
        case _: Throwable => log.error("Unable to parse the date:")
      } //end of catch.
      pageParameters.set("paramArtNos",pageParameters.get("paramArtNos"))
      pageParameters.set("paramBubpToCB", isBubpToCB)
      pageParameters.set("paramArtDesc", if (pageParameters.get("paramArtDesc").isNull()) "" else pageParameters.get("paramArtDesc"))
      pageParameters.set("paramSupNos", if (pageParameters.get("paramSupNos").isNull()) "" else pageParameters.get("paramSupNos") )
      pageParameters.set("paramSupName", if (pageParameters.get("paramSupName").isNull()) "" else pageParameters.get("paramSupName"))
      rootPageParameters = pageParameters
      buttonPanel.isAAVisibile = true
      rootPageParameters
    } else if (rootPageParameters.getValues("paramPUAR").isEmpty()) {
      /** Initial values (puar and valid from) assigned to PMYellow panel */
      val eksg = rootSession.getEksg()
      rootPageParameters.set("paramPUAR", eksg)
      /* The Validfrom is set to current date */
      val paramValidFrom = RootApp.dateFormat format new Date(System.currentTimeMillis())
      rootPageParameters.set("paramValidFrom", paramValidFrom)
      //call the  CheckBubpToCB
      CheckBubpToCB(eksg)
      rootPageParameters.set("paramBubpToCB", isBubpToCB)
      log.debug("created rootPageParameters: " + rootPageParameters)
      rootPageParameters
    } else {
      log.debug("got rootPageParameters: " + rootPageParameters)
      rootPageParameters
    } //end of setting parameters 
    rootPageParameters
  } //end of determinePageParam 

  
  def isArtTermAvailable():Boolean = ! pageParameters.get("isAA").isEmpty
  def isArtAvailableFilter():Boolean = !pageParameters.get("isAAFilter").isEmpty()

  def CheckBubpToCB(eksg: Int): Boolean = {
    isBubpToCB_=(getPmGlue.getBubpToCBValue(eksg))
    isBubpToCB
  }

  /**
   * To get the filter entity
   */
  var isFromPoject: String = null  
  
   def getSelFilterEntity(): Option[PMSelFilterEntity] = {
    var entity: Option[PMSelFilterEntity] = None
    isFromPoject = pageParameters.get("isFromPoject").toString  
    val isFromFilter = pageParameters.get("isFromFilter").toString
    log.debug("isFromFilter:" + isFromFilter)
    if (isFromFilter != null && isFromFilter.equals("true") && !isArtTermAvailable) {
      var paramValidFrom: Date = null
      /** main filter criteria */
      val paramPUAR = pageParameters.get("paramPUAR").toString()
      if (pageParameters.get("paramValidFrom").toString().trim().equals("")) paramValidFrom = null
      else {
        try {
          paramValidFrom = DateUtil.dateFormat.parse(pageParameters.get("paramValidFrom").toString())
        } catch {
          case e:Throwable => log.error("Unable to parse the date:");
        } //end of try.
      } //end of else.

      val paramBubpToCB = pageParameters.get("paramBubpToCB").toBoolean()
      val paramArtNos = pageParameters.get("paramArtNos").toString()
      val paramArtDesc = pageParameters.get("paramArtDesc").toString()
      val paramSupNos = pageParameters.get("paramSupNos").toString()
      val paramSupName = pageParameters.get("paramSupName").toString()

      /** create filter panel with selected data */
      entity = Some(PMSelFilterEntity(
        paramPUAR.toInt,
        paramValidFrom,
        paramBubpToCB,
        paramArtNos,
        paramArtDesc,
        paramSupNos,
        paramSupName))
      /**set user name*/
      entity.get.userID_=(getUserName())
      //set the update bubp value in isBubpToCB
      isBubpToCB_=(paramBubpToCB)
    } 
    /* if PM is called from Assortment article then PMSelFilterEntity is filled with url data...*/ 
    else if (isArtTermAvailable) {
      val selArtnrs = session.capture.get(session.pm_artNrs)
	   if (isArtAvailableFilter) {
        val paramArtNos = pageParameters.get("paramArtNos").toString()
        var CheckedArtNos: StringBuffer = new StringBuffer()
        var artNos = UFMUtils.doSplit(paramArtNos).split(",").foreach(artNo => {
          selArtnrs.get.toString().split(",").foreach(ele => {
            if (ele.equalsIgnoreCase(artNo)) CheckedArtNos.append(artNo + ",")
          })
        })
        if (CheckedArtNos.toString().trim().equals("")) {
          pageParameters.set("paramArtNos", if (selArtnrs != None) selArtnrs.get.toString() else "")
        } else {
          CheckedArtNos.deleteCharAt(CheckedArtNos.length() - 1)
          pageParameters.set("paramArtNos", CheckedArtNos.toString())
        }
      } else pageParameters.set("paramArtNos", if (selArtnrs != None) selArtnrs.get else "")
      
      var paramValidFrom: Date = null
      val paramPUAR = pageParameters.get("eksg").toString()
      CheckBubpToCB(paramPUAR.toInt)
      pageParameters.set("paramBubpToCB", isBubpToCB)

     try {
        paramValidFrom = if (!pageParameters.get("paramValidFrom").isNull() && !pageParameters.get("paramValidFrom").equals("") ) DateUtil.dateFormat.parse(pageParameters.get("paramValidFrom").toString()) 
       else  DateUtil.dateFormat.parse(RootApp.dateFormat format new Date(System.currentTimeMillis()))
       } catch {
        case _: Throwable => log.error("Unable to parse the date:")
      } //end of catch.     
      val paramBubpToCB = pageParameters.get("paramBubpToCB").toBoolean()
      val paramArtNos = pageParameters.get("paramArtNos").toString()
      val paramArtDesc = pageParameters.get("paramArtDesc").toString()
      val paramSupNos = pageParameters.get("paramSupNos").toString()
      val paramSupName = pageParameters.get("paramSupName").toString()
      /** create filter panel with selected data */
      entity = Some(PMSelFilterEntity(
        paramPUAR.toInt,
        paramValidFrom,
        paramBubpToCB,
        paramArtNos,
        paramArtDesc,
        paramSupNos,
        paramSupName))
      /**set user name*/
      entity.get.userID_=(getUserName())
      //set the update bubp value in isBubpToCB
      isBubpToCB_=(paramBubpToCB)
    }
    entity
  } //end of getFilterEntity
  
  val selFLEnty = getSelFilterEntity

  /**Get the selected filter data information*/
  getSelFlEntyInfo()

  def getSelFlEntyInfo(): Unit = {
    if (selFLEnty != None) {
      try {
        lbPMArtList = getPmGlue.getPmInfo()
      } catch {
        case se: SQLException =>
          log.error("Loading article is failed :" , se)
          lbPMArtList = List[PMEntity]()
        case e: Exception =>
          log.error(" Loading article is failed :" ,e)
          lbPMArtList = List[PMEntity]()
          showMsg("Please wait, while the Price Maintenance is Loading...", "error")
      }
    }
  }

  /**
   * creating the DIV Blocks, so one can address the Price Maintenance Block
   */
  val showDataWmc = new WebMarkupContainer("showDataWmc") {
    override protected def onConfigure() = {
      setVisibilityAllowed(showData)
    }
  } //end of showDataWmc  def   
  showDataWmc.setOutputMarkupId(true)
  showDataWmc.setOutputMarkupPlaceholderTag(true)

  var pmPanel: PMPanel = getPMPanel

  def getPMPanel: PMPanel = {
    if (lbPMArtList != null && !lbPMArtList.isEmpty) {
      pmPanel = new PMPanel("pmPanel", lbPMArtList, this)
      showDataWmc.add(pmPanel)
      buttonPanel.isBtnPanelVisiable = true
      //display the record information message 
      validate.DisplayMsg
    }
    pmPanel
  } //end of getPMPanel

  //change the visibility
  setVisibilityStatus

  /**
   * updates order panel and yellow panel
   * called when save button is clicked on button panel
   */
  def doRefresh(target: AjaxRequestTarget) = {
    log.info("Price maintenance called doRefresh() method......")
    removeMsg(target)
    lbPMArtList = Nil
    lbPMArtList = getPmGlue.getPmInfo
    if (!lbPMArtList.isEmpty) {
      pmPanel.masterList.clear()
      var temp = lbPMArtList.sortWith((a, b) => (a.artNr < b.artNr))
      if (temp.size > 1000) temp = temp.dropRight(1)
      pmPanel.masterList.++=(temp)
      target.add(pmPanel.mainwmc)
      //display the record information message
      validate.DisplayMsg
    }
  } //end of doRefresh

  /**
   * This method is used to call assortment article.
   */
 /* def callAssortmentArticle() = {
    log.info("Price maintenance called callAssortmentArticle() method......")
    val appUrl = rootSession.appURL
    val legacyUrl = appUrl.substring(0, appUrl.indexOf("/new"))
    val menu = "mainmenu_projectarticlexd"
    val url = legacyUrl + "/new.do?menu=" + menu + "&locale=" + rootSession.getLocale().toString()
    log.debug("calling Suppl Communication with following URL: " + url)

    getRequestCycle().scheduleRequestHandlerAfterCurrent(new RedirectRequestHandler(url))
  }*/
  
  def callAssortmentArticle() = {
     var submitParameters: PageParameters = new PageParameters

    submitParameters.set("isAA", rootPageParameters.get("isAA"))
    submitParameters.set("paramPuar", rootPageParameters.get("paramPuar"))
    submitParameters.set("paramProName", rootPageParameters.get("paramProName"))
    submitParameters.set("paramProId", rootPageParameters.get("paramProId"))
    submitParameters.set("paramIbc", rootPageParameters.get("paramIbc"))
     submitParameters.set("paramSgNr", if (rootPageParameters.get("paramSgNr").isNull()) "" else rootPageParameters.get("paramSgNr"))
    submitParameters.set("paramAaArtNos", if (rootPageParameters.get("paramAaArtNos").isNull()) "" else rootPageParameters.get("paramAaArtNos"))
    submitParameters.set("paramAaArtDesc", if (rootPageParameters.get("paramAaArtDesc").isNull()) "" else rootPageParameters.get("paramAaArtDesc"))
    submitParameters.set("artnr", if (rootPageParameters.get("artnr").isNull()) "0" else rootPageParameters.get("artnr") )
    submitParameters.set("varnr", if (rootPageParameters.get("varnr").isNull()) "0" else rootPageParameters.get("varnr"))
    submitParameters.set("gebinr", if (rootPageParameters.get("gebinr").isNull()) "0" else rootPageParameters.get("gebinr"))
    submitParameters.set("isFromPoject", isFromPoject)  
    submitParameters.set("isFromPM", "true")
    //To differentiate whether it is from main screen or from filter 
    log.info("submitparameter for Project article: " + submitParameters)
    setResponsePage(classOf[ProjectArtScreen], submitParameters)
  }
  
  /**Get the user name*/
  val userId = rootSession.userId()
  /**Trim the supllier name up to 12 characters...*/
  def getUserName() = if (userId != null && userId.length() > 12) userId.substring(0, 11) else userId

  def getPmGlue() = {
    if (pmGlue == null || selFLEnty != None) pmGlue = new PMGlue(selFLEnty)
    pmGlue
  }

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
  def isFullAccess: Boolean = if (PMUserRole == UserRole.FULLACCESS) true else false
}//end of class.