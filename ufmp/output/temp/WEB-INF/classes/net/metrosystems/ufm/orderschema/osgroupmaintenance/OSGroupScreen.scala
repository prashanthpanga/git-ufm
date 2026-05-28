package net.metrosystems.ufm.orderschema.osgroupmaintenance

import java.util.Locale
import scala.collection.JavaConversions.mutableMapAsJavaMap
import scala.collection.mutable.HashMap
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
import net.metrosystems.base.web.RootWebpage
import net.metrosystems.ufm.orderschema.osgroupmaintenance.comp.OSGroupPanel
import net.metrosystems.ufm.orderschema.osgroupmaintenance.comp.OSGroupYellowPanel
import net.metrosystems.ufm.orderschema.osdefinition.entity.OSDefinitionFilterEntity
import net.metrosystems.ufm.projectarticle.ProjectArtScreen
import net.metrosystems.base.web.RootAppConstants

class OSGroupScreen(val pageParameters: PageParameters = new PageParameters()) extends RootWebpage(pageParameters) {
  def pageCaption(): String = { getKeyVal("mainmenu_orderscheme_main") }
  val session = getSession().asInstanceOf[RootSession]
  var filterImg = false
  var btnPanel: OSGroupButtonPanel = null
  var showGroups = false
  var isCurrentDt = false
  var tranEnd = ""
  
  /* Filter -- Yello Panel */
  var yelPanel: OSGroupYellowPanel = null
  def yellowPanel = getYellowPanel
  /* To make the Yellow panel call singleton */
  def getYellowPanel(): OSGroupYellowPanel = {
    if (yelPanel == null) { yelPanel = new OSGroupYellowPanel("yellowPanel", pageParam, this) }
    yelPanel
  }

  val img = new Image("empty", new ContextRelativeResource("/img/emptySet.png"))
  img.setVisible(false)
  this.add(img)

  /* Button panel*/
  def buttonPanel = getButtonPanel

  /* To make the button panel call singleton */
  def getButtonPanel(): OSGroupButtonPanel = {
    if (btnPanel == null) { btnPanel = new OSGroupButtonPanel("buttonPanel", this) }
    btnPanel
  }

  /* The lazy val is initialized on demand when first time they are used.
   * The pageParam variable calls determinePageParam method to set all the 
   * parameters that are needed for Stock Assignment. If determinePageParam
   * is defined as variable it will not be available to pass it to yellow panel
   * so it is defined as a method */
  lazy val pageParam = determinePageParam

  def determinePageParam = {

    /* To set the visibility status of assortment article button */
    if (isArtTermAvailable && buttonPanel != null) buttonPanel.setAAVisible(true)

    if (rootPageParameters.getValues("paramPUAR").isEmpty()) {
      /* Initial values (puar and valid from) assigned to Order Schema */
      val selPuarOpt = session.capture.get(session.sel_puar)
      rootPageParameters.set("paramPUAR", if (selPuarOpt != None) selPuarOpt.get else session.getEksg(true))
      rootPageParameters.set("paramValidFrom", session.dateFormat format (DateUtil.getNextDayDate()))
      session.capture.put(session.sel_puar, session.getEksg())

      log.debug("created rootPageParameters: " + rootPageParameters)
      rootPageParameters
    } else {
      val selPuarStrValue = rootPageParameters.get("paramPUAR")
      session.capture.put(session.sel_puar, if (selPuarStrValue.isNull()) session.getEksg() else (selPuarStrValue.toString().toInt))

      log.debug("got rootPageParameters: " + rootPageParameters)
      rootPageParameters
    } //end of user id check.

    /* To know whether the selected validFrom date is todays date or not */
    isCurrentDt = (DateUtil.isCurrentDate(if (pageParameters.get("paramValidFrom").toString == null || pageParameters.get("paramValidFrom").toString == "") DateUtil.getNextDayDate()
    else getSession().asInstanceOf[RootSession].dateFormat.parse(pageParameters.get("paramValidFrom").toString)))

    log.debug("isCurrentDt:" + isCurrentDt)
    log.debug("##############################")

    rootPageParameters
  } //end of determinePageParam 

  /**
   * To get the filter entity
   */
  def getSelFilterEntity(): OSDefinitionFilterEntity = {
    var entity: OSDefinitionFilterEntity = null
    try {
      log.debug(" paramPUAR:" + pageParameters.get("paramPUAR"))
      log.debug(" paramValidFrom:" + pageParameters.get("paramValidFrom"))

      if (!rootPageParameters.getValues("paramPUAR").isEmpty()) {
        val selPuar = pageParameters.get("paramPUAR").toString().toInt
        
        tranEnd = pageParameters.get("tranEnd").toString()
        
        val selValidFrom = {
          if (pageParameters.get("paramValidFrom").toString == null || pageParameters.get("paramValidFrom").toString == "") DateUtil.getNextDayDate()
          else getSession().asInstanceOf[RootSession].dateFormat.parse(pageParameters.get("paramValidFrom").toString)
        }
             
        entity = OSDefinitionFilterEntity(selPuar, selValidFrom, -1, "", -1, "", "", "", -1)
        /** setting the selected puar and assortment into rootsession */
        rootSession.capture.put(rootSession.sel_puar, selPuar)
      } //end of puar check
    } catch {
      case e: Exception => log.debug("getSelFilterEntity failed:" ,e);
    } //end of try

    entity
  } //end of getSelFilterEntity

  def isArtTermAvailable() = !pageParameters.get("artnr").isEmpty()

  def content(): String = { "OSScreen" }

  /**
   * creating the DIV Blocks, so one can address the article and DC block in one call and the store Block
   */
  val osGroupDefBlock = new WebMarkupContainer("osGroupDefBlock") {
    override protected def onConfigure() = {
      setVisibilityAllowed(showGroups)
    }
  } //end of artDcBlock wmc def   
  osGroupDefBlock.setOutputMarkupId(true)
  osGroupDefBlock.setOutputMarkupPlaceholderTag(true)

  val osGroupPnl = new OSGroupPanel("OSGroupsPanel", getLoggedInUserID, this)
  osGroupDefBlock add (osGroupPnl)

  /**
   * Switch webmarkupcontainer's On/Off
   */
  def setVisibilityStatus(show: Boolean): Unit = {
    /*if (show) {
      img.setVisible(true)
      showGroups = false      
    } else {
      img.setVisible(false)
      showGroups = true      
    }*/

    /* Empty screen can't be shown as the user needs to 
     * add new os group for selected criteria */
    img.setVisible(false)
    showGroups = true
  } //end of setVisibilityStatus 	   

  /**
   * This method is used to call assortment article.
   */
  /*def callAssortmentArticle() = {
    val appUrl = session.appURL
    val legacyUrl = appUrl.substring(0, appUrl.indexOf("/new"))
    val menu = "mainmenu_projectarticlexd"
    val url = legacyUrl + "/new.do?menu=" + menu + "&locale=" + session.getLocale().toString()
    log.debug("calling Suppl Communication with following URL: " + url)
    getRequestCycle().scheduleRequestHandlerAfterCurrent(new RedirectRequestHandler(url))    
  }*/

  def callAssortmentArticle() = {
    var submitParameters: PageParameters = new PageParameters
    submitParameters.set("artnr", rootPageParameters.get("artnr"))
    submitParameters.set("varnr", rootPageParameters.get("varnr"))
    submitParameters.set("gebinr", rootPageParameters.get("gebinr"))
    submitParameters.set("paramPuar", pageParameters.get("paramPUAR"))
    submitParameters.set("paramProName", pageParameters.get("paramProName"))
    submitParameters.set("paramProId", pageParameters.get("paramProId"))
    submitParameters.set("paramSgNr", if (rootPageParameters.get("paramSgNr").isNull()) "" else rootPageParameters.get("paramSgNr"))
    submitParameters.set("paramAaArtNos", if (rootPageParameters.get("paramAaArtNos").isNull()) "" else rootPageParameters.get("paramAaArtNos"))
    submitParameters.set("paramAaArtDesc", if (rootPageParameters.get("paramAaArtDesc").isNull()) "" else rootPageParameters.get("paramAaArtDesc"))
    submitParameters.set("isFromOrdSchema", "true")
    //To differentiate whether it is from main screen or from filter 
    log.info("submitparameter for Project article: " + submitParameters)
    setResponsePage(classOf[ProjectArtScreen], submitParameters)
  }

  /**
   * To do the initial operations of a page
   */
  override def onInitialize() {
    log.info("entering onInitialize()")
    super.onInitialize()
    this add osGroupDefBlock
    //this add directStoreLnkWmc
    log.info("leaving onInitialize()")
     if(tranEnd !="" || tranEnd !=null){
    log.info(s"${tranEnd} submitparameters: " + pageParameters)
    pageParameters.remove("tranBegin", RootAppConstants.TRANS_BEGIN)
     }
  } //end of onInitialize	

}//end of class.