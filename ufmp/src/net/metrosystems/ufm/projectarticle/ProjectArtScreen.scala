package net.metrosystems.ufm.projectarticle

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
import scala.collection.immutable.HashMap
import scala.collection.mutable.ListMap
import net.metrosystems.ufm.common.util.UFMUtils
import java.sql.SQLException
import net.metrosystems.ufm.common.user.UserRole
import org.apache.wicket.Component
import net.metrosystems.ufm.projectarticle.comp.{ ProjectArtYellowPanel, ProjectArtPanel }
import net.metrosystems.ufm.projectarticle.entity.{ ProjectArtEntity, ProjectArtSelFilterEntity, ProjectArtGlue }
import net.metrosystems.ufm.common.masterdata.AssortmentEntity
import net.metrosystems.ufm.common.util.articlesearch.ArtSearchUtil._
import net.metrosystems.ufm.common.util.articlesearch.entity.ArtResultEntity
import net.metrosystems.ufm.common.util.articlesearch.entity.ArtSearchParentParamEntity
import net.metrosystems.base.util.StateChangeType
import net.metrosystems.ufm.common.util.articlesearch.comp.ArtSearchPanel
import net.metrosystems.base.web.component.MSModalWindow
import org.apache.wicket.markup.html.form.Form
import net.metrosystems.ufm.project.entity.ProjectEntity
import net.metrosystems.ufm.projectarticle.comp.ProjectArtMovePanel
import java.sql.PreparedStatement
import java.sql.ResultSet

class ProjectArtScreen(val pageParameters: PageParameters = new PageParameters()) extends RootWebpage(pageParameters) {

  def pageCaption(): String = { "Assortment Article" }
  def content(): String = { "Assortment Article Screen" }

  var filterImg = false
  /**collect the database entities*/
  var lbProjectArtList = ListBuffer[ProjectArtEntity]()
  //val assrtLi: List[AssortmentEntity] = getSession().asInstanceOf[RootSession].userAssortments

  var tempFltrEnty: ProjectArtSelFilterEntity = null
  var proArtGlue: ProjectArtGlue = null
  var selProjectEnty:ProjectEntity = null

  /** To decide whether the search results need to be shown or 
 */
  var showData = false;

  val validate = new ProjectArtValidation(this)
  /** to get logged in userrole */
  val projectArtUserRole = validate.getProjectArtUserRole
  /***/
  //val responsiblePuars = rootSession.preferredPuars
  val session = getSession().asInstanceOf[RootSession]
  val assrtdbList = session.userAssortmentsWthAllStatus

  /** Yellow Panel --Button Panel and Empty image */
  var yelPanel: ProjectArtYellowPanel = null
  def yellowPanel = getYellowPanel
  def getYellowPanel(): ProjectArtYellowPanel = {
    if (yelPanel == null) { yelPanel = new ProjectArtYellowPanel("yellowPanel", pageParams, this) }
    yelPanel
  } //end getYellowpanel

  var btnPanel: ProjectArtButtonPanel = null
  def buttonPanel = getButtonPanel
  def getButtonPanel: ProjectArtButtonPanel = {
    if (btnPanel == null) { btnPanel = new ProjectArtButtonPanel("buttonPanel", this) }
    btnPanel
  } //end getButtonPanel
  var btnPanelShown = false

  val img = new Image("empty", new ContextRelativeResource("/img/emptySet.png"))
  img.setVisible(!showData)
  this.add(img)
  img.setOutputMarkupId(true)
  img.setOutputMarkupPlaceholderTag(true)

  /**
   * Switch webmarkupcontainer's On/Off
   */
  def setVisibilityStatus(): Unit = {
    if (lbProjectArtList.size == 0) {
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
    if (rootPageParameters.getValues("paramPuar").isEmpty()) {
      /** Initial status values assigned to Project yellow panel */
      rootPageParameters.set("paramPuar", rootSession.getEksg())
      rootPageParameters.set("paramProName", "*")
      rootPageParameters.set("paramProId", "")
      rootPageParameters.set("paramProNameWthStatus", "")
      rootPageParameters.set("paramIbc","")
      log.debug("created rootPageParameters: " + rootPageParameters)
      rootPageParameters
    } else {
      log.debug("got rootPageParameters: " + rootPageParameters)
      rootPageParameters
    } //end of setting parameters 
    rootPageParameters
  } //end of determinePageParam 

  def getProEntyFromSession(): ProjectArtSelFilterEntity = {
    val sessionPro = session.capture.get(session.sel_assortment)
    var entity: ProjectArtSelFilterEntity = null
    sessionPro match { case Some(x) => getData() case _ => log.debug("Data not found in session") }
    def getData() = {
      /**set the data from session to project art selected filter entity */
      if (sessionPro.get.isInstanceOf[AssortmentEntity]) {
        val proEnty = sessionPro.get.asInstanceOf[AssortmentEntity]
        pageParameters.set("paramPuar", proEnty.puar)
        pageParameters.set("paramProName", proEnty.assrtName)
        pageParameters.set("paramProId", proEnty.projektID)
        val paramProNameWthStatus = proEnty.assrtName + "-" + proEnty.status
        pageParameters.set("paramProNameWthStatus", "")
        /** create filter panel with selected data */
        entity = ProjectArtSelFilterEntity(proEnty.puar, proEnty.assrtName, "", "", "","", proEnty.projektID)
        entity.userID_=(rootSession.userId())
        //entity.proNameWthStatus_=(paramProNameWthStatus)
      }
    }
    entity
  }

  /**
   * To get the filter entity
   */
  var isFromPoject: String = null
  
  def getSelFilterEntity(): ProjectArtSelFilterEntity = {
    var entity: ProjectArtSelFilterEntity = null
    val isFromFilter = pageParameters.get("isFromFilter").toString
    val isFromOrdSchema = pageParameters.get("isFromOrdSchema").toString
    val isFromPM = pageParameters.get("isFromPM").toString
     isFromPoject = pageParameters.get("isFromPoject").toString
    log.debug("isFromFilter:" + isFromFilter)
    if (isFromFilter != null && isFromFilter.equals("true")) {
      /** main filter criteria */
      val paramPuar = pageParameters.get("paramPuar").toInt()
      val paramProName = pageParameters.get("paramProName").toString()
      val paramProId = pageParameters.get("paramProId").toInt()
      val paramProNameWthStatus = pageParameters.get("paramProNameWthStatus").toString()
      val paramSgNr = pageParameters.get("paramSgNr").toString()
      val paramArtNos = pageParameters.get("paramArtNos").toString()
      val paramArtDesc = pageParameters.get("paramArtDesc").toString()
      val paramIbc = pageParameters.get("paramIbc").toString()
      /** create filter panel with selected data */
      entity = ProjectArtSelFilterEntity(paramPuar, paramProName, paramSgNr, paramArtNos, paramArtDesc,paramIbc, paramProId)
      entity.userID_=(rootSession.userId())
      entity.proNameWthStatus_=(paramProNameWthStatus)
    } else if ((isFromOrdSchema != null && isFromOrdSchema.equals("true")) || (isFromPM != null && isFromPM.equals("true")) || (isFromPoject != null && isFromPoject.equals("true"))) {
      /** main filter criteria */
      val paramPuar = pageParameters.get("paramPuar").toInt()
      val paramProName = pageParameters.get("paramProName").toString()
      val paramProId = pageParameters.get("paramProId").toInt()
      val paramProNameWthStatus = pageParameters.get("paramProNameWthStatus").toString()
      val paramSgNr = pageParameters.get("paramSgNr").toString()
      val paramArtNos = pageParameters.get("paramAaArtNos").toString()
      val paramArtDesc = pageParameters.get("paramAaArtDesc").toString()
      val paramArtNr = pageParameters.get("artnr").toString()
      val paramVarNr = pageParameters.get("varnr").toString()
      val paramGebiNr = pageParameters.get("gebinr").toString()
      val paramIbc = pageParameters.get("paramIbc").toString()
      /*if(isFromPoject != null && isFromPoject.equals("true"))
      buttonPanel.enableProjOverviewScreenReq_=(true)*/ 

      /** create filter panel with selected data */
      entity = ProjectArtSelFilterEntity(paramPuar, paramProName, paramSgNr, paramArtNos, paramArtDesc,paramIbc, paramProId)
      entity.userID_=(rootSession.userId())
      entity.proNameWthStatus_=(paramProNameWthStatus)
      /**set the specific article information*/
      if (paramArtNr != null) entity.artNo_=(paramArtNr.toInt)
      if (paramVarNr != null) entity.varNo_=(paramVarNr.toInt)
      if (paramGebiNr != null) entity.gebiNo_=(paramGebiNr.toInt)

    } else {
      /**Get the data from session*/
      entity = getProEntyFromSession
      /**set the data in Yellow panel*/
      if (entity == null) log.error("selected data not found") 
    }
    entity
  } //end of getFilterEntity

  val selFLEnty = getSelFilterEntity

  getSelProjectEnty()
  getProjectArtEntities()

  def getProjectArtEntities(): Unit = {
    if (selFLEnty != null) {
      try {
        lbProjectArtList = getProjectArtGlue.getprojectArtEntities
        btnPanelShown = true
      } catch {
        case se: SQLException =>
          log.error("Loading project articles are failed :" , se)
          lbProjectArtList = ListBuffer[ProjectArtEntity]()
          showMsg("Assortment Article data loaded process failed.", "error")
        case e: Exception =>
          log.error(" Loading project article is failed :" ,e)
          lbProjectArtList = ListBuffer[ProjectArtEntity]()
          showMsg("Assortment Article data loaded process failed.", "error")
      }
    }
  }

  /**Change the visibility*/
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

  var artPanel: ProjectArtPanel = getProjectArtPanel()

  def getProjectArtPanel(lbProjectArtList: ListBuffer[ProjectArtEntity] = lbProjectArtList): ProjectArtPanel = {
    if (lbProjectArtList != null && !lbProjectArtList.isEmpty) {
      artPanel = new ProjectArtPanel("projectPanel", lbProjectArtList.toList, this)
      showDataWmc.add(artPanel)
      buttonPanel.setButtonStatus("INWORK")
    }
    artPanel
  } //end of getProjectArtPanel

  val modalform = new Form("modalform")
  val modal = new MSModalWindow("proAddPanel")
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
      var articleSearch = new ArtSearchPanel(modal.getContentId(), modal, this)
      modal.setInitialWidth(1150)
      modal.setInitialHeight(570)
      modal.setContent(articleSearch)
      openModal(articleSearch, target)
    } catch { case e: Throwable => log.error("Add Article callModalPanel failed..."); throw e }

  }

  def openArticleMoveModal(target: AjaxRequestTarget) {
    var artExchange = new ProjectArtMovePanel(modal.getContentId(), modal, this)//new OSModalArticleSwitch(osmodal.getContentId(), osmodal, mainPage)
    modal.setContent(artExchange)
    target.focusComponent(artExchange)
    /*
	     * The Reason for:
	     * 		target.append.....
	     * is to avoid the Warning "Do you want to navigate away from this page"
	     * Which opens up upon reloading the current page with a modal dialog open
	     * Source: http://apache-wicket.1842946.n4.nabble.com/How-to-redirect-from-a-ModalWindow-td1889646.html
	     */
    target.appendJavaScript("Wicket.Window.unloadConfirmation = false;");
    modal.show(target)
  }

  /** Method to show the article/articles selected on return from PriceMaintenance screen*/
  def getSelectedArtFromPM: Unit = {
    try {
      val selArtnrs = session.capture.get(session.pm_artNrs)
      var artnrs: String = if (selArtnrs != None) (selArtnrs.get).toString() else ""
      val isFromPM = pageParameters.get("isFromPM").toString
      if (artnrs != null && isFromPM != null && isFromPM.equals("true")) {
        if (artnrs.contains(",")) {
          var arr = artnrs.split(",")
          arr.foreach(art => {
            lbProjectArtList.foreach(ele => {
              if (ele.artNo.equals(art.toInt))
                ele.selected_=(true)
            })
          })
        } else {
          lbProjectArtList.foreach(ele => {
            if (ele.artNo.equals(artnrs.toInt))
              ele.selected_=(true)
          })
        }
      }
      if (lbProjectArtList.filter(_.selected).size > 0) btnPanel.setButtonStatus("SELECTED")
    } catch {
      case e: Exception =>
        log.error(" Loading project article is failed :" ,e)
        lbProjectArtList = ListBuffer[ProjectArtEntity]()
        //showMsg("Assortment Article data loaded process failed.", "error")
    }
  }

  /**create Glue object with selected filter entity*/
  def getProjectArtGlue = {
    if (proArtGlue == null) proArtGlue = new ProjectArtGlue(selFLEnty)
    proArtGlue
  } //end of getProjectArtGlue

  def showMsg(msg: String, msgType: String): Unit = {
    msgType match {
      case "info" => info(msg)
      case "error" => error(msg)
      case _ => "Not supported type"
    } //end of match
    add(feedbackPanel)
  } //end of showMsg  

  /**
   * Article search specific parameters (params which are loaded while screen launch )
   */
  override def getArtSearchSpecificParams: ArtSearchParentParamEntity = {
    loadPageParams
    val selPuar = pageParameters.get("paramPuar").toString().toInt
    val artSearchInfo = ArtSearchParentParamEntity(ProArtScreen, selPuar)
    val proEntiy = proArtGlue.proEnty
    artSearchInfo.parentParam_=(Option(proEntiy))
    artSearchInfo
  }

  /**
   * Article search specific parameters (params which are loaded dynamically based on some selection)
   */
  override def getArtSearchDymamicParams: Option[ArtSearchParentParamEntity] = {
    val selPuar = pageParameters.get("paramPuar").toString().toInt
    val artSearchInfo = ArtSearchParentParamEntity(ProArtScreen, selPuar)
    Option(artSearchInfo)
  }

  /**
   * Get the selected article list from art search dialog
   */
  override def setSelectedArticle(artSel: List[ArtResultEntity], target: AjaxRequestTarget) = {
    log.info("selected article size :" + artSel.size)
    // Set the btns status accordingly in button panel and reset the selection in article level for all orders
    var masterList = ListBuffer[ProjectArtEntity]()
    var newSelartList = ListBuffer[ProjectArtEntity]()
    var filteredArtSel = artSel
    if (artPanel != null) masterList = artPanel.masterList
    if (artSel.size > 0) {
      if (artPanel == null) {
        newSelartList = proArtGlue.getNewArticles(filteredArtSel, masterList)
        artPanel = getProjectArtPanel(newSelartList)
        img.setVisible(false)
        this.showData = true
        target.add(img)
        target.add(showDataWmc)
      } else {
        filteredArtSel = filteredArtSel.filter(art => {
        			var found=false
        			masterList.foreach(ent => if (art.avg.equals(ent.avg)) {
        			  found=true
        			  showInfoMsg(getKeyVal("assortmentArticle.article.not.added") , target)
        			  }) 
        			!found
        			})
        newSelartList = proArtGlue.getNewArticles(filteredArtSel, artPanel.masterList)
       }
      artPanel.masterList.clear()
      artPanel.masterList.++=:(newSelartList)
      if (filteredArtSel.size!=0){
    	  btnPanel.setButtonStatus("SAVE")
    	  artPanel.isEditEnable = false
      }
      target.add(artPanel.mainwmc)
      target.add(btnPanel.wmc)

    } //end of size check

  } // setSelectedArticle
  
  /** Getting selected project details*/
  def getSelProjectEnty(): Unit = {
    if (selFLEnty != null) {
      try {
        selProjectEnty = getProjectArtGlue.proEnty
      } catch {
        case se: SQLException =>
          log.error("Loading project Entity is failed :" , se)
        case e: Exception =>
          log.error(" Loading project Entity is failed :" ,e)
      }
    }
  }
  
  /**
   * To do the initial operations of a page
   */
  override def onInitialize() {
    log.info("entering onInitialize()")
    super.onInitialize()
    getSelectedArtFromPM
    this add showDataWmc
    log.info("leaving onInitialize()")
  } //end of onInitialize

  /**check user role is full access or read access */
  def isFullAccess: Boolean = if (projectArtUserRole == UserRole.FULLACCESS) true else false

}//end of class.