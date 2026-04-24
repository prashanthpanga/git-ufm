package net.metrosystems.ufm.storegroup

import net.metrosystems.base.web.RootWebpage
import org.apache.wicket.request.mapper.parameter.PageParameters
import net.metrosystems.ufm.common.masterdata.AssortmentEntity
import scala.collection.mutable.{ListBuffer, ListMap, ArrayBuffer}
import net.metrosystems.base.web.session.RootSession
import net.metrosystems.ufm.common.calc.ArtVarGeb
import org.apache.wicket.markup.html.WebMarkupContainer
import net.metrosystems.ufm.storegroup.comp.{STGYellowPanel, STGPanel, STGAddPanel}
import org.apache.wicket.request.resource.ContextRelativeResource
import java.sql.SQLException
import org.apache.wicket.markup.html.image.Image
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.RootApp
import java.util.Date
import net.metrosystems.ufm.storegroup.entity.{STGStoreEntity, StoreGroupEntity, STGFilterEntity}
import oracle.net.aso.f
import org.apache.wicket.ajax.AjaxRequestTarget
import net.metrosystems.base.web.component.MSModalWindow
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.Component
import net.metrosystems.ufm.storegroup.entity.STGGlue
import net.metrosystems.ufm.common.util.UFMUtils
import net.metrosystems.ufm.vkpricemaintenance.VKPMScreen

class STGScreen(val pageParameters: PageParameters = new PageParameters()) extends RootWebpage(pageParameters) {

  var filterImg = false
  var tempFltrEnty: STGFilterEntity = null
  var stgGlue: STGGlue = null
  val validate = new STGValidation(this)
  var mdArtLb = ListBuffer[STGStoreEntity]()
  val session = getSession().asInstanceOf[RootSession]
  val assrtdbList: List[AssortmentEntity] = session.userAssortments
  def pageCaption: String = { getKeyVal("mainmenu_pricestoregroup") }
  def content(): String = { getKeyVal("mainmenu_pricestoregroup") }

  /** To decide whether the search results need to be shown or not */
  var isArtBlockVisible = false

  /**Get the store information in the form Hash map ,store id and store name*/
  var storeInfo = ListMap(rootSession.userStoresInfo.toSeq.sortBy(_._1).reverse: _*)

  /** Yellow Panel --Button Panel and Empty image */
  var yelPanel: STGYellowPanel = null
  def yellowPanel = getYellowPanel
  def getYellowPanel(): STGYellowPanel = {
    if (yelPanel == null) { yelPanel = new STGYellowPanel("yellowPanel", pageParams, this) }
    yelPanel
  } //end getYellowpanel

  var btnPanel: STGButtonPanel = null
  def buttonPanel = getButtonPanel
  def getButtonPanel: STGButtonPanel = {
    if (btnPanel == null) { btnPanel = new STGButtonPanel("buttonPanel", this) }
    btnPanel
  } //end getButtonPanel

  val img = new Image("empty", new ContextRelativeResource("/img/emptySet.png"))
  img.setVisible(!isArtBlockVisible)
  img.setOutputMarkupId(true)
  img.setOutputMarkupPlaceholderTag(true)
  this.add(img)

  /**
   * Switch webmarkupcontainer's On/Off
   */
  def setVisibilityStatus(): Unit = {
    this.isArtBlockVisible = !(mdArtLb.size == 0)
    img.setVisible(!isArtBlockVisible)
    showDataWmc.setVisible(isArtBlockVisible)

  }

  lazy val pageParams = loadPageParams

  def loadPageParams = {
    if (!pageParameters.get("paramPUAR").isNull) { rootPageParameters.set("paramPUAR", pageParameters.get("paramPUAR").toString) }
    else {val selPuarOpt = rootSession.capture.get(rootSession.sel_puar)
    val selPuar = (selPuarOpt != None) match { case true => checkEksg(selPuarOpt.get.asInstanceOf[Int]); case false => rootSession.getEksg() }
    val saPuarSet = assrtdbList.sortWith((a, b) => a.puar < b.puar).groupBy(_.puar).keySet
    rootPageParameters.set("paramPUAR", saPuarSet.contains(selPuar) match {
      case true => selPuar
      case _    => if (saPuarSet.size >= 1) saPuarSet.head else 0
    })}
    rootPageParameters.set("paramProName", if (!pageParameters.get("paramProName").isNull()) pageParameters.get("paramProName").toString() else "")
    rootPageParameters.set("pid", if (!pageParameters.get("pid").isNull()) pageParameters.get("pid").toString else "0")
    rootPageParameters.set("paramOrderType",if (!pageParameters.get("paramOrderType").isNull()) pageParameters.get("paramOrderType").toString else "")
    rootPageParameters

  }

  def getSTGGlue() = {
    if (stgGlue == null) stgGlue = new STGGlue(selFLEnty)
    stgGlue
  }

  /**
   * To get the filter entity
   */
  def getSelFilterEntity(): STGFilterEntity = {
    var entity: STGFilterEntity = null
    val isFromFilter = pageParameters.get("isFromFilter").toString
    val isVKFormFilter = pageParameters.get("isVKFromfilter").toString
    if ((isFromFilter != null && isFromFilter.equals("true"))||(isVKFormFilter != null && isVKFormFilter.equals("true"))) {
      val paramPUAR = pageParameters.get("paramPUAR").toString()
      val paramProjName = pageParameters.get("paramProName").toString()
      val projektID = pageParameters.get("pid").toString()
      val paramOrderType = pageParameters.get("paramOrderType").toString()
      /** create filter panel with selected data */
      entity = STGFilterEntity(projektID.toInt, paramPUAR.toInt, paramProjName,paramOrderType)
      entity.userId = UFMUtils.trim(rootSession.userId(), 12)

      /** setting the selected puar and assortment into rootsession */
      rootSession.capture.put(rootSession.sel_puar, paramPUAR.toInt)
      rootSession.capture.put(rootSession.sel_assort, paramProjName)
      if(isVKFormFilter != null && isVKFormFilter.equals("true"))
      buttonPanel.enableVKPMScreenReq_=(true) 
    } /*else if (isVKFormFilter != null && isVKFormFilter.equals("true")) {
      val paramPUAR = pageParameters.get("paramPUAR").toString()
      val paramProjName = pageParameters.get("paramProName").toString()
      val projektID = pageParameters.get("pid").toString()

      var selectedVals = ArrayBuffer[String]()
      val paramDC = pageParameters.get("paramDC").toString()
      val paramDcList = pageParameters.get("paramDcList").toString()
      if (paramDcList != null && paramDcList.length() > 0) {
        selectedVals.clear()
        paramDcList.split(",").foreach((s: String) => selectedVals.append(s.trim))
      } else {
        selectedVals.clear()
      }

      *//** create filter panel with selected data *//*
      entity = STGFilterEntity(projektID.toInt, paramPUAR.toInt, paramProjName)
      entity.userId = UFMUtils.trim(rootSession.userId(), 12)
      entity.dcList = selectedVals
      entity.dcNr = paramDC
      entity.isFromVKPM= true

      *//** setting the selected puar and assortment into rootsession *//*
      rootSession.capture.put(rootSession.sel_puar, paramPUAR.toInt)
      rootSession.capture.put(rootSession.sel_assort, paramProjName)
      buttonPanel.enableVKPMScreenReq_=(true)
    }*/
    entity
  }

  var selFLEnty = getSelFilterEntity()

  getStoreGroupEntities()

  def getStoreGroupEntities(): Unit = {
    if (selFLEnty != null) {
      try {
        mdArtLb.++=(getSTGGlue().prepareStoreEntites())
      } catch {
        case se: SQLException =>
          log.error("Loading article is failed :", se)
        case e: Exception =>
          log.error(" Loading article is failed :", e)
      }
    }

  }

  def getArtData() = { mdArtLb }

  /**
   * creating the DIV Blocks, so one can address the Storegroup Block
   */
  val showDataWmc = new WebMarkupContainer("showDataWmc") {
    override protected def onConfigure() = {
      setVisibilityAllowed(isArtBlockVisible)
    }
  } //end of DSDartBlock wmc def   
  showDataWmc.setOutputMarkupId(true)
  showDataWmc.setOutputMarkupPlaceholderTag(true)

  //change the visibility
  setVisibilityStatus

  var storePanel: STGPanel = getStorePanel

  def getStorePanel: STGPanel = {
    if (mdArtLb != null && !mdArtLb.isEmpty) {
      storePanel = new STGPanel("storePanel", mdArtLb.toList, this)
      showDataWmc.add(storePanel)
    }

    storePanel
  } //end of 

  val modalform = new Form("modalform")
  val modal = new MSModalWindow("storegroupAddPanel")
  modalform add modal
  this add modalform

  /** Add article search functionality */

  def openModal(component: Component, target: AjaxRequestTarget) {
    target.focusComponent(component)
    target.appendJavaScript("Wicket.Window.unloadConfirmation = false;");
    modal.show(target)
  }

  /**
   * To open the search article panel.
   */
  def callModalPanel(target: AjaxRequestTarget): Unit = {
    log.debug("Add article Modal Panel  called......")
    try {
      var storeGroup = new STGAddPanel(modal.getContentId(), modal, this)
      modal.setInitialWidth(400)
      modal.setInitialHeight(200)
      modal.setTitle("AddStoreGroup Criteria")
      modal.setContent(storeGroup)
      openModal(storeGroup, target)
    } catch { case e: Throwable => log.error("Add Article callModalPanel failed..."); throw e }

  }

  /**
   * To do the initial operations of a page
   */
  override def onInitialize() {
    log.debug("entering onInitialize()")
    super.onInitialize()
    this add showDataWmc
    log.debug("leaving onInitialize()")
  } //end of onInitialize

  def getAssortInfoFromSession(): AssortmentEntity = {
    val proInfo = session.capture.get(session.sel_assortment)
    val enty = proInfo match {
      case Some(x) => proInfo.get.asInstanceOf[AssortmentEntity]
      case _       => null
    }
    enty
  }

  /**Set the Assortment in session*/
  def setProjectInSession(ae: AssortmentEntity) = {
    session.capture.put(session.sel_assortment, ae)
    session.capture.put(session.sel_assort, ae.assrtName)
  } //setProjectInSession

}