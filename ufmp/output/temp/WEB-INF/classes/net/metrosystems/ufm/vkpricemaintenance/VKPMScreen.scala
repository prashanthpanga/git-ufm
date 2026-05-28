package net.metrosystems.ufm.vkpricemaintenance

import java.sql.SQLException
import scala.annotation.serializable
import scala.collection.mutable.{ ArrayBuffer, ListBuffer }
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.markup.html.image.Image
import org.apache.wicket.request.mapper.parameter.PageParameters
import org.apache.wicket.request.resource.ContextRelativeResource
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.RootWebpage
import net.metrosystems.base.web.session.RootSession
import net.metrosystems.ufm.common.masterdata.AssortmentEntity
import net.metrosystems.ufm.common.util.UFMUtils
import net.metrosystems.ufm.vkpricemaintenance.comp.{ VKPMArtPanel, VKPMYellowPanel }
import net.metrosystems.ufm.vkpricemaintenance.entity.{ VKPMArticleEntity, VKPMFilterEntity, VKPMGlue }
import net.metrosystems.ufm.storegroup.STGScreen
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.extensions.ajax.markup.html.modal.ModalWindow
import net.metrosystems.ufm.vkpricemaintenance.entity.VKPMDCEntity
import net.metrosystems.ufm.vkpricemaintenance.comp.VKPMStorePanel
import net.metrosystems.base.web.component.MSModalWindow
import org.apache.wicket.markup.html.form.Form
import net.metrosystems.base.web.RootApp

class VKPMScreen(val pageParameters: PageParameters = new PageParameters()) extends RootWebpage(pageParameters) {

  var filterImg = false
  var tempFltrEnty: VKPMFilterEntity = null
  val validate = new VKPMValidation(this)
  var mdArtLb = ListBuffer[VKPMArticleEntity]()
  var isSAFilter=false
  var isSTASFilter=false
  val session = getSession().asInstanceOf[RootSession]
  val assrtdbList: List[AssortmentEntity] = session.userAssortments
  def pageCaption: String = { this.getKeyVal("mainmenu_sellingpricemaintenance") }
  def content(): String = { this.getKeyVal("mainmenu_sellingpricemaintenance") }

  /** To decide whether the search results need to be shown or not */
  var isArtBlockVisible = false
  
   val mainPage = this
   
   /** coms order */
   val comsOrdNUm = RootApp.comsOrderBy
  
   /**
   *  Create a promotional modal window component and add it to the Panel
   */
 /* var modalform = new Form("modalform")
  var modal = new MSModalWindow("modal")
  modal.setInitialWidth(600)
  modal.setInitialHeight(1400)
  modalform add modal
  mainPage add modalform*/

  /** Yellow Panel --Button Panel and Empty image */
  var yelPanel: VKPMYellowPanel = null
  def yellowPanel = getYellowPanel
  def getYellowPanel(): VKPMYellowPanel = {
    if (yelPanel == null) { yelPanel = new VKPMYellowPanel("yellowPanel", pageParams, this) }
    yelPanel
  } //end getYellowpanel

  var btnPanel: VKPMButtonPanel = null
  def buttonPanel = getButtonPanel
  def getButtonPanel: VKPMButtonPanel = {
    if (btnPanel == null) { btnPanel = new VKPMButtonPanel("buttonPanel", this) }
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
    else {
      val selAssort = if (rootSession.capture.get(rootSession.sel_assort).isDefined) rootSession.capture.get(rootSession.sel_assort).get + "" else "*"
      val selPuarOpt = rootSession.capture.get(rootSession.sel_puar)
      val selPuar = (selPuarOpt != None) match { case true => checkEksg(selPuarOpt.get.asInstanceOf[Int]); case false => rootSession.getEksg() }
      val PuarSet = assrtdbList.sortWith((a, b) => a.puar < b.puar).groupBy(_.puar).keySet
      rootPageParameters.set("paramPUAR", PuarSet.contains(selPuar) match {
        case true => selPuar
        case _    => if (PuarSet.size >= 1) PuarSet.head else 0
      })
    }
    rootPageParameters.set("paramProName", if (!pageParameters.get("paramProName").isNull()) pageParameters.get("paramProName").toString() else "")
    rootPageParameters.set("pid", if (!pageParameters.get("pid").isNull()) pageParameters.get("pid").toString else "0")
	rootPageParameters.set("paramSgNos", if (!pageParameters.get("paramSgNos").isNull()) pageParameters.get("paramSgNos").toString() else "")
    rootPageParameters.set("paramartNos", if (!pageParameters.get("paramartNos").isNull()) pageParameters.get("paramartNos").toString() else "")
    rootPageParameters.set("paramartDesc", if (!pageParameters.get("paramartDesc").isNull()) pageParameters.get("paramartDesc").toString else "")
    rootPageParameters.set("paramstoreGroups", if (!pageParameters.get("paramstoreGroups").isNull()) pageParameters.get("paramstoreGroups").toString() else "")
    rootPageParameters.set("paramDC", if (!pageParameters.get("paramDC").isNull()) pageParameters.get("paramDC").toString() else "")
    rootPageParameters.set("paramstoreGroupId", if (!pageParameters.get("paramstoreGroupId").isNull()) pageParameters.get("paramstoreGroupId").toString else "0")
    rootPageParameters.set("paramVarNos", if (!pageParameters.get("paramVarNos").isNull()) pageParameters.get("paramVarNos").toString() else "")
    rootPageParameters.set("paramisAllArticles", if (!pageParameters.get("paramisAllArticles").isNull()) pageParameters.get("paramisAllArticles").toString() else "false")
    rootPageParameters.set("paramisDcTreeHide", if (!pageParameters.get("paramisDcTreeHide").isNull()) pageParameters.get("paramisDcTreeHide").toString() else "false")
    
	rootPageParameters.set("varMerGroupId", if (!pageParameters.get("varMerGroupId").isNull()) pageParameters.get("varMerGroupId").toString() else "")
  }

  /**
   * To get the filter entity
   */
  def getSelFilterEntity(): VKPMFilterEntity = {
    var entity: VKPMFilterEntity = null
    val isFromFilter = pageParameters.get("isFromFilter").toString
    val isSTGFilter = pageParameters.get("isSTGFilter").toString
    val isSAFilter = pageParameters.get("isSAFilter").toString
    val isSTASFilter = pageParameters.get("isSTASFilter").toString
    if ((isFromFilter != null && isFromFilter.equals("true")) || (isSTGFilter != null && isSTGFilter.equals("true")) || (isSAFilter != null && isSAFilter.equals("true")) || (isSTASFilter != null && isSTASFilter.equals("true"))) {
      val paramPUAR = pageParameters.get("paramPUAR").toString()
      val paramProName = pageParameters.get("paramProName").toString()
      val projektID = pageParameters.get("pid").toString()
      val paramStoreGroupName = pageParameters.get("paramstoreGroups").toString()
      val paramStoreGroupId = pageParameters.get("paramstoreGroupId").toString()
	  val paramSgNos = pageParameters.get("paramSgNos").toString()
      val paramArtNos = pageParameters.get("paramartNos").toString()
      val paramArtDesc = pageParameters.get("paramartDesc").toString()
	  val varMerGroupId = pageParameters.get("paramMerGroupId").toString()

      val paramNaviMap = pageParameters.get("paramNaviMap").toString()

      val paramDC = pageParameters.get("paramDC").toString()

      val paramVarNo = pageParameters.get("paramVarNos").toString()

      var paramIsAllArticles = (if (!pageParameters.get("paramisAllArticles").isNull()) pageParameters.get("paramisAllArticles").toString() else "false").toBoolean
      var paramisDcTreeHide = (if (!pageParameters.get("paramisDcTreeHide").isNull()) pageParameters.get("paramisDcTreeHide").toString() else "false").toBoolean

      var selectedVals = ArrayBuffer[String]()
      val paramDcList = pageParameters.get("paramDcList").toString()
      if (paramDcList != null && paramDcList.length() > 0) {
        selectedVals.clear()
        paramDcList.split(",").foreach((s: String) => selectedVals.append(s.trim))
      } else {
        selectedVals.clear()
      }

      /** create filter panel with selected data */
      entity = VKPMFilterEntity(projektID.toInt, paramPUAR.toInt, paramProName, paramStoreGroupName, paramDcList, selectedVals, paramSgNos, paramArtNos, paramArtDesc, paramStoreGroupId.toInt, paramVarNo, paramIsAllArticles,varMerGroupId,paramisDcTreeHide)
      entity.userId = UFMUtils.trim(rootSession.userId(), 12)

      entity.paramNaviMap = paramNaviMap

    
      if (isSAFilter != null && isSAFilter.equals("true")) {
        val pageNo = if (!pageParameters.get("pageNo").isNull()) pageParameters.get("pageNo").toString else "0"
        entity.isFromSA = true
        entity.pageNo = pageNo.toInt
      }
      if (isSTASFilter != null && isSTASFilter.equals("true")) {
        entity.isFromSTAS = true
        val pageNo = if (!pageParameters.get("pageNo").isNull()) pageParameters.get("pageNo").toString else "0"
        entity.pageNo = pageNo.toInt
      }

    }
    entity
  }

  

  val selFLEnty = getSelFilterEntity()
  var vkpmGlue: VKPMGlue = null
  def getVKPMGlue() = {
    if (vkpmGlue == null) vkpmGlue = new VKPMGlue(selFLEnty)
    vkpmGlue
  }

  def getVKPMOrdEntities(): Unit = {
    if (selFLEnty != null) {
      try {
        mdArtLb = getVKPMGlue.getVKPMArtList()
      } catch {
        case se: SQLException =>
          log.error("Loading article is failed :", se)
        case e: Exception =>
          log.error(" Loading article is failed :", e)
      }
    }

  }

  getVKPMOrdEntities()
  
  
  val isSAFilter1 = pageParameters.get("isSAFilter").toString
    val isSTASFilter1=pageParameters.get("isSTASFilter").toString
  if(isSAFilter1 != null && isSAFilter1.equals("true"))
      isSAFilter=true 
      if(isSTASFilter1 != null && isSTASFilter1.equals("true"))
      isSTASFilter=true 
  
  
  
  
  
 // println(buttonPanel.isDataExists)
  //println(buttonPanel.isArtBlockVisible)
  

  /**
   * creating the DIV Blocks, so one can address the VKPM article Block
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

  var vkpmArtPanel: VKPMArtPanel = getvkpmArtPanel

  def getvkpmArtPanel: VKPMArtPanel = {
    if (mdArtLb != null && !mdArtLb.isEmpty) {
      vkpmArtPanel = new VKPMArtPanel("vkpmArtPanel", mdArtLb, this)
      showDataWmc.add(vkpmArtPanel)
      //buttonPanel.setSaveButtonStatus("refresh")
    }

    vkpmArtPanel
  } //end of 
  
  //, modal: ModalWindow
 /* def showStorePanel(target: AjaxRequestTarget, vkpmArtEntity: VKPMArticleEntity, vkpmDcEntity: VKPMDCEntity, parent:VKPMArtPanel) = {
    parent.setEnabled(false)
    target.appendJavaScript("Wicket.Window.unloadConfirmation = false;");
    val modalpanel = new VKPMStorePanel(modal, modal.getContentId, vkpmArtEntity, vkpmDcEntity, this)
    modal.setContent(modalpanel)
    modal.setTitle("Store Panel")
    modal.setWindowClosedCallback(new ModalWindow.WindowClosedCallback() {
      def onClose(target: AjaxRequestTarget) = {parent.setEnabled(true)}
    })
    modal.setAutoSize(true)
    modal.show(target)
  }*/ // end of showStorePanel

  /**
   * To do the initial operations of a page
   */
  override def onInitialize() {
    log.debug("entering onInitialize()")
    super.onInitialize()
    this add showDataWmc
    log.debug("leaving onInitialize()")
  } //end of onInitialize

}
