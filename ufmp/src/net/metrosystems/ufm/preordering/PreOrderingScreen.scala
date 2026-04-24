package net.metrosystems.ufm.preordering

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
import net.metrosystems.ufm.preordering.comp.PreOrderPanel
import net.metrosystems.ufm.project.ProjectButtonPanel
import net.metrosystems.ufm.preordering.comp.PreOrderPanel
import net.metrosystems.ufm.preordering.comp.PreOrderFilterPanel
import net.metrosystems.ufm.preordering.comp.PreOrderYellowPanel
import net.metrosystems.ufm.preordering.entity.PreOrderGlue
import net.metrosystems.ufm.preordering.entity.PreOrderSelFilterEntity
import net.metrosystems.ufm.preordering.entity.PreOrderGlue
import net.metrosystems.ufm.preordering.entity.PreOrderEntity
import net.metrosystems.ufm.preordering.entity.PreOrderOperations
import net.metrosystems.ufm.preordering.comp.PreOrderAddPanel
import net.metrosystems.base.web.component.wmc.MSWebMarkupContainer
import net.metrosystems.base.web.component.util.MSCompSettings
import net.metrosystems.ufm.preordering.comp.PreOrderArticlePanel
import net.metrosystems.ufm.common.util.articlesearch.ArtSearchUtil._
import net.metrosystems.ufm.common.util.articlesearch.entity.ArtResultEntity
import net.metrosystems.ufm.common.util.articlesearch.entity.ArtSearchParentParamEntity
import net.metrosystems.base.util.StateChangeType
import net.metrosystems.ufm.common.util.articlesearch.comp.ArtSearchPanel
import net.metrosystems.ufm.preordering.entity.PreOrderArticleEntity
import net.metrosystems.ufm.common.masterdata.AssortmentEntity
import net.metrosystems.ufm.preordering.comp.PreOrderSuppResultPanel
import net.metrosystems.ufm.preordering.comp.PreOrdSuppSearchPanel
import java.util.Calendar
import net.metrosystems.ufm.storegroup.entity.STGGlue
import net.metrosystems.base.util.DateUtil
import net.metrosystems.ufm.storegroup.entity.STGFilterEntity
import net.metrosystems.ufm.storegroup.entity.STGFlatEntity
import net.metrosystems.ufm.storegroup.entity._
import net.metrosystems.ufm.common.masterdata.ArticleInfoEntity

class PreOrderingScreen(val pageParameters: PageParameters = new PageParameters()) extends RootWebpage(pageParameters) {

  def content(): String = { "PreOrdering  Screen" }
  def pageCaption(): String = getKeyVal("menu_pre_ordering")
  var filterImg = false
  /**collect the database entities*/
  var lbProjectList = ListBuffer[PreOrderEntity]()
  var artProjectList = ListBuffer[PreOrderArticleEntity]()
  var isHistoryData = false
  var tempFltrEnty: PreOrderSelFilterEntity = null
  var preGlue: PreOrderGlue = null
  val stgList = ListBuffer[(Int, Int, String)]()
  val stgNameIdMap =scala.collection.mutable.HashMap[String, Int]()
  val stgNameList = ListBuffer[String]()
  var strg:STGGlue=null
  def getSTGInfo() {
    stgList.clear
     strg=   new STGGlue(STGFilterEntity(0, selFLEnty.puar, "Pre-Order"))
    stgList.++=((strg).getAllGroupsinfo4PRE)
  }

  def loadSTGInfo = {
    stgNameIdMap.clear; stgList.filter(_._1 == selFLEnty.projektID).map(ele => stgNameIdMap.+=(ele._3 -> ele._2))
    stgNameList.clear; stgNameList.append(""); stgNameIdMap.keySet.toList.sorted.map(stgNameList.append(_))

  }

  val dateFormat = DateUtil.dateFormat
  val vlHierLfd = RootApp.vl_HierLfd

  val session = getSession().asInstanceOf[RootSession]
  /** Get the list of available Assortments form the database related to BBXD,BBXDAUTO and BBXDDSD */
  val assrtdbList: List[AssortmentEntity] = session.userAssortments

  /** To decide whether the search results need to be shown or not */
  var showData = false
  var showArtView = false
  val allPuarList = session.getAllEksg

  val validate = new PreOrderValidation(this)
  val projectUserRole = validate.getProjectUserRole
  /** to get logged in userrole */
  var userRoles1 = ListBuffer[Int]()
  session.userRoles.foreach(ue => userRoles1.append(ue.funcID))
  var operation = new PreOrderOperations(this)

  /** To get Preferred puar's based on user permissions */
  val responsiblePuars = session.preferredPuars

  /** Yellow Panel --Button Panel and Empty image */
  var yelPanel: PreOrderYellowPanel = null
  def yellowPanel = getYellowPanel
  
  /**
   * To update the status of project based on their validity
   */

  /**
   * The lazy val is initialized on demand when first time they are used.
   * The pageParams variable calls determinePageParam method to set all the
   * parameters that are needed for Stock Assignment. If determinePageParam
   * is defined as variable it will not be available to pass it to yellow panel
   * so it is defined as a method
   */
  lazy val pageParams = loadPageParams
  def getYellowPanel(): PreOrderYellowPanel = {
    if (yelPanel == null) { yelPanel = new PreOrderYellowPanel("yellowPanel", pageParams, this) }
    yelPanel
  } //end getYellowpanel

  var selectedRow: PreOrderEntity = null
 
  var btnPanel: PreOrderButtonPanel = null
  def buttonPanel = getButtonPanel
  def getButtonPanel: PreOrderButtonPanel = {
    if (btnPanel == null) { btnPanel = new PreOrderButtonPanel("buttonPanel", this) }
    btnPanel
  } //end getButtonPanel

  val img = new Image("empty", new ContextRelativeResource("/img/emptySet.png"))
  img.setVisible(!showData)
  this.add(img)

  var btnPanelShown = false


  var lbProjectArtList = ListBuffer[PreOrderArticleEntity]()

  /**
   * Switch webmarkupcontainer's On/Off
   */
  def setVisibilityStatus(): Unit = {
    if (lbProjectList.size == 0) {
      this.showData = false
      this.showArtView = false
      img.setVisible(true)
      buttonPanel.enableAddProjStatus = true
    } else {
      this.showData = true
      img.setVisible(false)
      buttonPanel.isPublishEnable = false
    }
  } //end of setVisibilityStatus

  def caldate(nodays: Int, givendate: Date) = {
    var cal = Calendar.getInstance()
    cal.setTime(new Date(givendate.getTime))
    cal.add(Calendar.DATE, nodays)
    cal.getTime()
  }

  def loadPageParams = {
    val isFromFilter = pageParameters.get("isFromFilter").toString
    if (isFromFilter != null && isFromFilter.equals("true")) {
      val assortment = pageParameters.get("asrt").toString()
      val puar = pageParameters.get("puar").toString()

      val execId = if (!pageParameters.get("excId").isNull()) pageParameters.get("excId").toInt else 0
      val orderDay = new Date
      val storeGroupId=if (!pageParameters.get("paramstoreGroupID").isNull()) pageParameters.get("paramstoreGroupID").toInt else 0
      val status = pageParameters.get("status").toString()
      val stGropName = pageParameters.get("stgrpname").toString()
      var paramOrderDay = if (!pageParameters.get("paramSalesDayFrom").isNull() && !pageParameters.get("paramSalesDayFrom").equals("")) pageParameters.get("paramSalesDayFrom").toString()
      else RootApp.dateFormat format new Date(System.currentTimeMillis())
      var paramODayUntil = if (!pageParameters.get("paramSalesDayTo").isNull() && !pageParameters.get("paramSalesDayTo").equals("")) pageParameters.get("paramSalesDayTo").toString()
      else RootApp.dateFormat format DateUtil.getNextDayDate()//caldate(10, new Date(System.currentTimeMillis()))
      var paramDelDayFrom = if (!pageParameters.get("paramStoreCaptureFrom").isNull() && !pageParameters.get("paramStoreCaptureFrom").equals("")) pageParameters.get("paramStoreCaptureFrom").toString()
      else RootApp.dateFormat format caldate(10, new Date(System.currentTimeMillis()))
      var paramDeldayUntil = if (!pageParameters.get("paramStoreCaptureTo").isNull() && !pageParameters.get("paramStoreCaptureTo").equals("")) pageParameters.get("paramStoreCaptureTo").toString()
      else RootApp.dateFormat format DateUtil.getNextDayDate()//caldate(10, new Date(System.currentTimeMillis()))
      val od = DateUtil.df.parse(DateUtil.formatDate(new Date(System.currentTimeMillis())))
      val paramSalesDayFrom = if (!pageParameters.get("paramSalesDayFrom").isNull() && !pageParameters.get("paramSalesDayFrom").equals("")) pageParameters.get("paramSalesDayFrom").toString()
      else RootApp.dateFormat format new Date(System.currentTimeMillis())
      val paramSalesDayTo = if (!pageParameters.get("paramSalesDayTo").isNull() && !pageParameters.get("paramSalesDayTo").equals("")) pageParameters.get("paramSalesDayTo").toString()
      else RootApp.dateFormat format DateUtil.getNextDayDate() //caldate(10, new Date(System.currentTimeMillis()))
      val paramStoreCaptureFrom = if (!pageParameters.get("paramStoreCaptureFrom").isNull() && !pageParameters.get("paramStoreCaptureFrom").equals("")) pageParameters.get("paramStoreCaptureFrom").toString()
      else RootApp.dateFormat format DateUtil.getNextDayDate()//caldate(10, new Date(System.currentTimeMillis()))
      val paramStoreCaptureTo = if (!pageParameters.get("paramStoreCaptureTo").isNull() && !pageParameters.get("paramStoreCaptureTo").equals("")) pageParameters.get("paramStoreCaptureTo").toString()
      else RootApp.dateFormat format DateUtil.getNextDayDate()//caldate(10, new Date(System.currentTimeMillis()))
      val projektID = if (pageParameters.get("pid") == null && pageParameters.get("pid").equals("") ) 0 else pageParameters.get("pid").toInt()
      pageParameters.set("puar", puar)
      pageParameters.set("asrt", assortment)
      pageParameters.set("pid", projektID)
      pageParameters.set("stgrpname", stGropName)
      pageParameters.set("paramSalesDayFrom", paramSalesDayFrom)
      pageParameters.set("paramSalesDayTo", paramSalesDayTo)
      pageParameters.set("paramStoreCaptureFrom", paramStoreCaptureFrom)
      pageParameters.set("paramStoreCaptureTo", paramStoreCaptureTo)
      pageParameters.set("status", status)
      pageParameters.set("excId", execId)
      pageParameters.set("od", od)
      
      /* Capture the selected puar and set it to session * */
    val selPuarStrValue = pageParameters.get("puar")
     rootSession.capture.put(rootSession.sel_puar, (selPuarStrValue.isNull()) match {
       case true => rootSession.getEksg(); 
        case false => (selPuarStrValue.toString().toInt) })
        
    /* Capture the selected assortment and set it to session * */
     val selAssortStrValue = pageParameters.get("asrt")
     val reqAssortment = (selAssortStrValue.isNull()) match {
        case true => ""
        case false => selAssortStrValue.toString()
      }
      rootSession.capture.put(rootSession.sel_assort, reqAssortment)
      
      pageParameters
    } else {
      var selAssortEntity: AssortmentEntity = null
      var selAssort = if (rootSession.capture.get(rootSession.sel_assort).isDefined) rootSession.capture.get(rootSession.sel_assort).get + "" else "*"
      if (!selAssort.equals("*") && !selAssort.trim.equals("")) {
        val assortOption = assrtdbList.filter(_.assrtName.equals(selAssort)).headOption
        selAssortEntity = assortOption match { case Some(x) => assortOption.get; case _ => selAssort = "*"; null }
      }
      val od = DateUtil.df.parse(DateUtil.formatDate(new Date(System.currentTimeMillis())))

      val selPuarOpt = rootSession.capture.get(rootSession.sel_puar)
      val selPuar = (selPuarOpt != None) match { case true => checkEksg(selPuarOpt.get.asInstanceOf[Int]); case false => rootSession.getEksg() }
      val saPuarSet = assrtdbList.sortWith((a, b) => a.puar < b.puar).groupBy(_.puar).keySet
      rootPageParameters.set("puar", saPuarSet.contains(selPuar) match {
        case true => selPuar
        case _    => if (saPuarSet.size >= 1) saPuarSet.head else 0
      })
      
      

      rootPageParameters.set("asrt", selAssort)
      

      val paramSalesDayFrom = if (!pageParameters.get("paramSalesDayFrom").isNull() && !pageParameters.get("paramSalesDayFrom").equals("")) pageParameters.get("paramSalesDayFrom").toString()
      else RootApp.dateFormat format new Date(System.currentTimeMillis())
      val paramSalesDayTo = if (!pageParameters.get("paramSalesDayTo").isNull() && !pageParameters.get("paramSalesDayTo").equals("")) pageParameters.get("paramSalesDayTo").toString()
      else RootApp.dateFormat format DateUtil.getNextDayDate()
      val paramStoreCaptureFrom = if (!pageParameters.get("paramStoreCaptureFrom").isNull() && !pageParameters.get("paramStoreCaptureFrom").equals("")) pageParameters.get("paramStoreCaptureFrom").toString()
      else RootApp.dateFormat format DateUtil.getNextDayDate()
      val paramStoreCaptureTo = if (!pageParameters.get("paramStoreCaptureTo").isNull() && !pageParameters.get("paramStoreCaptureTo").equals("")) pageParameters.get("paramStoreCaptureTo").toString()
      else RootApp.dateFormat format DateUtil.getNextDayDate()

       val execId = if (!pageParameters.get("excId").isNull()) "" else pageParameters.get("excId")
        val status = if(!pageParameters.get("status").isNull())"" else pageParameters.get("status")
      val stGropName = if(!pageParameters.get("stgrpname").isNull())"" else pageParameters.get("stgrpname")
      rootPageParameters.set("pid", "")

      rootPageParameters.set("stgrpname","" )
      
      rootPageParameters.set("paramSalesDayFrom", paramSalesDayFrom)
      rootPageParameters.set("paramSalesDayTo", paramSalesDayTo)
      rootPageParameters.set("paramStoreCaptureFrom", paramStoreCaptureFrom)
      rootPageParameters.set("paramStoreCaptureTo", paramStoreCaptureTo)

      rootPageParameters.set("status", "")
      rootPageParameters.set("excId", "")
      rootPageParameters.set("od", od)
      rootPageParameters
    }
  } //end of determinePageParam 

  

  /**
   * To get the filter entity
   * PreOrderSelFilterEntity(1,"",1,new Date,new Date,new Date,new Date,"","",1)
   */
  def getSelFilterEntity(): PreOrderSelFilterEntity = {

    var entity1: PreOrderSelFilterEntity = null
    val isFromFilter = pageParameters.get("isFromFilter").toString
    if (isFromFilter != null && isFromFilter.equals("true")) {
      var projektID = if (pageParameters.get("pid") == null && pageParameters.get("pid").equals("")) 0 else pageParameters.get("pid").toInt()
      var storeGroupId =if (pageParameters.get("paramstoreGroupID") == null && pageParameters.get("paramstoreGroupID").equals("")) 0 else pageParameters.get("paramstoreGroupID").toInt()
     
      val assortment = pageParameters.get("asrt").toString()
       if(projektID==0){
         if(assortment!=null&& !assortment.equals(""))
        projektID=getselProId(assortment)
      }
      val puar = pageParameters.get("puar").toString()

      val execId = if (pageParameters.get("excId") != null ) pageParameters.get("excId").toInt else 0
      val orderDay = new Date

      val status = pageParameters.get("status").toString()
      val stGropName = pageParameters.get("stgrpname").toString()

      val prmOrderDay = pageParameters.get("paramSalesDayFrom").toString
      val prmOrderDayUntil = pageParameters.get("paramSalesDayTo").toString
      val prmDelDayFrom = pageParameters.get("paramStoreCaptureFrom").toString
      val prmDelDayUntil = pageParameters.get("paramStoreCaptureTo").toString

      var paramSalesDayFrom: Date = (prmOrderDay != null & !prmOrderDay.equals("")) match {
        case true => try {
          dateFormat.parse(prmOrderDay)
        } catch {
          case _: Throwable => { log.error("Unable to parse the date:" + prmOrderDay); null }
        } //end of try.
        case _ => null
      }
      var paramSalesDayTo: Date = (prmOrderDayUntil != null & !prmOrderDayUntil.equals("")) match {
        case true => try {
          dateFormat.parse(prmOrderDayUntil)
        } catch {
          case _: Throwable => { log.error("Unable to parse the date:" + prmOrderDay); null }
        } //end of try.
        case _ => null
      }
      var paramStoreCaptureFrom: Date = (prmDelDayFrom != null & !prmDelDayFrom.equals("")) match {
        case true => try {
          dateFormat.parse(prmDelDayFrom)
        } catch {
          case _: Throwable => { log.error("Unable to parse the date:" + prmDelDayFrom); null }
        } //end of try. 
        case _ => null
      }

      var paramStoreCaptureTo: Date = (prmDelDayUntil != null & !prmDelDayUntil.equals("")) match {
        case true => try {
          dateFormat.parse(prmDelDayUntil)
        } catch {
          case _: Throwable => { log.error("Unable to parse the date:" + prmDelDayUntil); null }
        } //end of try.
        case _ => null
      }

      entity1 = PreOrderSelFilterEntity(projektID, assortment, puar.toInt, paramSalesDayFrom, paramSalesDayTo, paramStoreCaptureFrom, paramStoreCaptureTo, "", status,status, execId)

      entity1.userID_=(rootSession.userId()); entity1.storeGroupName_=(stGropName)
      entity1.storeGroupID=Option(storeGroupId)     
      log.debug("isFromFilter:" + isFromFilter)
    }

    entity1
  } //end of getFilterEntity
  /**
   * Refreshing the assortment list based on the puar value.
   */

  def getselProId(assrtName:String) = {
    val selProOption = assrtdbList.filter(elePro => elePro.assrtName.equalsIgnoreCase(assrtName)).headOption
    selProOption match { case Some(x) => selProOption.get.projektID case _ => 0 }
  }

  val selFLEnty = getSelFilterEntity

  if (selFLEnty != null) {
    getProjectEntities()
    getAVGProjectEntities()
  }
  /** To get All Projects data Based on input data*/
  def getProjectEntities(): ListBuffer[PreOrderEntity] = {
    if (selFLEnty != null) {
      try {
        lbProjectList = getpreOrdertGlue.findProjectList()
        btnPanelShown = true
      } catch {
        case se: SQLException =>
          log.error("Loading projects are failed :", se)
          lbProjectList = ListBuffer[PreOrderEntity]()
          showMsg("getProjectEntities data loaded process failed.", "error")
        case e: Exception =>
          log.error(" Loading article is failed :", e)
          lbProjectList = ListBuffer[PreOrderEntity]()
          showMsg("getProjectEntities data loaded process failed.", "error")
      }

    }
    lbProjectList
  }

  def getAVGProjectEntities(): ListBuffer[PreOrderArticleEntity] = {
    if (selFLEnty != null) {
      try {
        val check = if (selectedRow != null) selectedRow else   null 
        if (check != null)
          artProjectList = getpreOrdertGlue.findAVGProjectLisByPro_Idt(check.preOrderId)
        btnPanelShown = true
      } catch {
        case se: SQLException =>
          log.error("Loading projects are failed :", se)
          artProjectList = ListBuffer[PreOrderArticleEntity]()
          showMsg("Assortment data loaded process failed.", "error")
        case e: Exception =>
          log.error(" Loading article is failed :", e)
          artProjectList = ListBuffer[PreOrderArticleEntity]()
          showMsg("getProjectEntities data loaded process failed.", "error")
      }

    }
    artProjectList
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

  var ordPanel: PreOrderPanel = getProjectPanel

  def getProjectPanel: PreOrderPanel = {
    if (lbProjectList != null) {
      ordPanel = new PreOrderPanel("preOrdPanel", lbProjectList.toList, this)
      showDataWmc.add(ordPanel)

      buttonPanel.setButtonStatus(RootAppConstants.PREPARE)

    }
    ordPanel
  } //end of getProjectPanel

  def doRefresh(target: AjaxRequestTarget): Unit = {
    if (lbProjectList != null ) {
      if(ordPanel!=null)
      ordPanel.proList = Nil
      getProjectEntities()
       setVisibilityStatus
      ordPanel = new PreOrderPanel("preOrdPanel", lbProjectList.toList, this)   
      buttonPanel.setButtonStatus(RootAppConstants.PREPARE)
      target.add(buttonPanel.wmc)
      target add showDataWmc.replace(ordPanel)
      
      if(lbProjectList.length==1)
      target add this.replace(img)
    }
  }

  def doArtRefresh(target: AjaxRequestTarget): Unit = {
    if (selectedRow != null && !lbProjectList.isEmpty) {

      getAVGProjectEntities
      def check = getpreOrdertGlue.findProInfoById(selectedRow.preOrderId)
      storePnl = new PreOrderArticlePanel("stDistStorePanel", ordPanel, artProjectList, check, this)
      if (check.status.equals(RootAppConstants.PREPARE)) {
        buttonPanel.setButtonStatus(RootAppConstants.ARTSELECT)   
        if((selectedRow.store_capture_to.after(new Date))&&artProjectList.length>0){
          buttonPanel.isPublishEnable=true
          if(DateUtil.isSameDay(selectedRow.store_capture_to, new Date))
          {
           if( DateUtil.isCotTimeReached4xportDSD(selectedRow.cot)){
              buttonPanel.isPublishEnable=false
           }
           else{
             buttonPanel.isPublishEnable=true
           }
          }       
        } else  if(DateUtil.isSameDay(selectedRow.store_capture_to, new Date) &&artProjectList.length>0  ){
          
          
           if( DateUtil.isCotTimeReached4xportDSD(selectedRow.cot)){
              buttonPanel.isPublishEnable=false
           }
           else{
             buttonPanel.isPublishEnable=true
           }
          
        } 
        else 
        buttonPanel.isPublishEnable=false
      } else {
        buttonPanel.setButtonStatus(RootAppConstants.PUBLISH)
      }
       target.add(buttonPanel.newProj)
        target.add(buttonPanel.newProjDisable)
      target.add(buttonPanel.wmc)
      target add stWmc.addOrReplace(storePnl)
    }
  }

  val modalform = new Form("modalform")
  val modal = new MSModalWindow("proAddPanel")

  modalform add modal
  this add modalform
  val stWmc = MSWebMarkupContainer("stWmc")(MSCompSettings(() => showArtView, () => true))
  stWmc.setOutputMarkupId(true)
  stWmc.setOutputMarkupPlaceholderTag(true)
  this.add(stWmc)

  var MDList = ListBuffer[ArticleInfoEntity]()
  def check = if (selectedRow != null) selectedRow else if (!lbProjectList.isEmpty) lbProjectList.head else null
  
  var storePnl: PreOrderArticlePanel = getArtPanel()

  def getArtPanel(lbProjectArtList: ListBuffer[PreOrderArticleEntity] = lbProjectArtList): PreOrderArticlePanel = {
    val storePnl1 = null

    def check = if (selectedRow != null) selectedRow else  null 
    if (check != null) {
      storePnl = new PreOrderArticlePanel("stDistStorePanel", ordPanel, artProjectList, check, this)
      if (check.status.equals(RootAppConstants.PREPARE)) {
        buttonPanel.enableAddProjStatus = true

      }
      stWmc addOrReplace storePnl
    }

    storePnl
  } //end of getProjectArtPanel

  /** Opens a dialog to perform operations on selected assortment and to create a new assortment*/
  def openAddProModel(target: AjaxRequestTarget, mode: String) {
    val dre = PreOrderEntity(1, DateUtil.getCurrWeekOftheYear(new Date), "OS", new Date, new Date, new Date, new Date, "", "", "", 1)
    var addPanel = new PreOrderAddPanel(modal.getContentId(), dre, this, mode, modal)
    modal.setInitialWidth(565)
    modal.setInitialHeight(600)
    modal.setContent(addPanel)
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
  
      target.focusComponent(articleSearch)
      target.appendJavaScript("Wicket.Window.unloadConfirmation = false;");
      modal.show(target)
    } catch { case e: Throwable => log.error("Add Article callModalPanel failed..."); throw e }

  }

  def callModalPanelArt(target: AjaxRequestTarget, selectedRow: PreOrderArticleEntity): Unit = {
    log.debug("Add article Modal Panel  called......")
    try {

      val supSrchPanel = new PreOrdSuppSearchPanel(modal.getContentId(), selectedRow, this)
      modal.setInitialWidth(610)
      modal.setInitialHeight(250)
      modal.setContent(supSrchPanel)
      openModal(supSrchPanel, target)
      log.debug("Do show Add Supplier view")
    } catch { case e: Throwable => log.error("Add Article callModalPanel failed..."); throw e }

  }
  /**
   * To open the search article panel.
   */
  def callSelProject(target: AjaxRequestTarget, mode: String): Unit = {
    try {
      removeMsg(target)
      openAddProModel(target, mode)
    } catch { case e: Throwable => log.error("", e) }

  }

  /**create Glue object with selected filter entity*/
  def getpreOrdertGlue = {
 val entity  = if(selFLEnty!=null)selFLEnty else getSelFilterEntity()
    if (preGlue == null) preGlue = new PreOrderGlue(entity)
    preGlue
  } //end of getprojectGlue

  /** Display info and error messages in feedback panel.*/
  def showMsg(msg: String, msgType: String): Unit = {
    msgType match {
      case "info"  => info(msg)
      case "error" => error(msg)
      case _       => "Not supported type"
    } //end of match
    add(feedbackPanel)
  } //end of showMsg  

  /**
   * Article search specific parameters (params which are loaded while screen launch )
   */
  override def getArtSearchSpecificParams: ArtSearchParentParamEntity = {
    loadPageParams
   
    val selPuar = pageParameters.get("puar").toString().toInt
    val artSearchInfo = ArtSearchParentParamEntity(PreOrderingScreenEnum, selPuar)
    val proEntiy =  UFMUtils.deepCopy(selFLEnty)
      if(proEntiy.assrtName!=null&& !proEntiy.assrtName.equals(""))
        proEntiy.projektID=getselProId(proEntiy.assrtName)
      
    proEntiy.execId=selectedRow.preOrderId.toInt
    proEntiy.SalesDateValidFrom=selectedRow.store_sales_from
     proEntiy.SalesDateValidUntill=selectedRow.store_sales_to
    artSearchInfo.parentParam_=(Option(proEntiy))
    artSearchInfo
   
  }

  /**
   * Article search specific parameters (params which are loaded dynamically based on some selection)
   */
  override def getArtSearchDymamicParams: Option[ArtSearchParentParamEntity] = {
    val selPuar = pageParameters.get("puar").toString().toInt
    val artSearchInfo = ArtSearchParentParamEntity(PreOrderingScreenEnum, selPuar)
    Option(artSearchInfo)
  }

  /**
   * Get the selected article list from art search dialog
   */
  override def setSelectedArticle(artSel: List[ArtResultEntity], target: AjaxRequestTarget) = {
    log.info("selected article size :" + artSel.size)
    // Set the btns status accordingly in button panel and reset the selection in article level for all orders
    var masterList = ListBuffer[PreOrderArticleEntity]()
    var newSelartList = ListBuffer[PreOrderArticleEntity]()

    var existArts = storePnl.masterList.map(_.avg) //UFM-577
    var filteredArtSel = artSel.filter( ele => !(existArts.contains(ele.avg)))
    if (filteredArtSel.isEmpty) {
      showInfo("addingduplicatearticles", target)
    }

    if (storePnl != null) masterList = preGlue.getNewArticles(filteredArtSel, storePnl.masterList, selectedRow) 
    storePnl.masterList
    target.add(showDataWmc)
    target.add(stWmc)
    storePnl.masterList.clear()
    storePnl.masterList.++=:(masterList)
    storePnl.showData = true
    target.add(storePnl.mainwmc)
    btnPanel.enableEditProjStatus = true
    btnPanel.isPublishEnable = true
    target.add(btnPanel.wmc)

  }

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