package net.metrosystems.ufm.projectarticle.comp

import org.apache.wicket.model.ResourceModel
import net.metrosystems.base.web.component.wmc.RowWMC
import net.metrosystems.base.web.component.MSModalWindow
import net.metrosystems.ufm.projectarticle.ProjectArtScreen
import org.apache.wicket.markup.html.WebMarkupContainer
import net.metrosystems.base.web.component.label.MSLabel
import org.apache.wicket.markup.repeater.data.DataView
import org.apache.wicket.ajax.AjaxRequestTarget
import net.metrosystems.base.web.component.util.MSCompSettings
import scala.collection.mutable.ListBuffer
import net.metrosystems.base.web.component.link.MSIndicatingAjaxLink
import net.metrosystems.base.web.component.MSPagingNavigatorWithSizeControl
import org.apache.wicket.markup.repeater.data.ListDataProvider
import net.metrosystems.ufm.projectarticle.entity.ProjectArtEntity
import net.metrosystems.base.web.RootApp
import net.metrosystems.base.web.component.link.MSAjaxSubmitLink
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.markup.html.panel.Panel
import net.metrosystems.base.web.component.link.MSAjaxLink
import org.apache.wicket.markup.repeater.Item
import scala.collection.mutable.ListMap
import org.apache.wicket.ajax.markup.html.AjaxLink
import net.metrosystems.base.web.model.VarModel
import net.metrosystems.base.util.DateUtil
import net.metrosystems.base.util.UFMLogger.log
import org.apache.wicket.markup.html.form.ListChoice
import scala.collection.JavaConversions.bufferAsJavaList
import net.metrosystems.base.web.RootAppConstants
import org.apache.wicket.ajax.form.AjaxFormComponentUpdatingBehavior
import net.metrosystems.base.util.DateUtil.{getLogTime, getLogDuration}
import net.metrosystems.base.web.behavior.ConfirmationListener
import net.metrosystems.base.web.component.util.MSAjaxSettings

class ProjectArtMovePanel(id: String, modal: MSModalWindow, mainPage: ProjectArtScreen) extends Panel(id) {
  
  
  val pageSize = 20
  var currArtIndex = -1
  var currArtOnPaginatorIndex = 1
  var doCallNextButton = false
  var selectedRow: ProjectArtEntity = null
  //def showInfo    = mainPage.showMsg(_: String, _: AjaxRequestTarget, msgType = "info") 
  def title = new ResourceModel("osMoveModalTitle").getObject().trim()
  modal.setTitle(title);
 
  add (new MSLabel("currentProjectText", VarModel(mainPage.getKeyVal("from_project"))))
 
  add (new MSLabel("curProject", VarModel(mainPage.selFLEnty.proName)))             

  var articleMoveForm = new Form("articleMoveForm") {}
  articleMoveForm.setOutputMarkupId(true)
  this.add(articleMoveForm)

  val articleWmc = new WebMarkupContainer("articleWmc")
  articleWmc.setOutputMarkupId(true)
  articleMoveForm add articleWmc

  val projectArtPanel = mainPage.artPanel.asInstanceOf[ProjectArtPanel]
  val articleList: ListBuffer[ProjectArtEntity] = new ListBuffer()
  articleList.++=:(projectArtPanel.masterList filter (_.selected.equals(true)))
  
  var _articleList: ListBuffer[ProjectArtEntity] = new ListBuffer()
  /* Sort the article list articles in ascending order */
  _articleList.++=:(articleList.sortWith((a, b) => (a.artNo < b.artNo)))
  
  var isStockOrdExists = false

  if (articleList.size > 0) {
    log.debug("get Stock order articles called for Article List ")
    isStockOrdExists = mainPage.proArtGlue.getProjArtStockDetails(articleList)
    log.debug("end get Stock order articles called for Article List")
  }
  
  val linkMap = ListMap[String, AjaxLink[String] with java.io.Serializable]();

  def createIndicatingAjaxLink(id: String, linkMap: ListMap[String, AjaxLink[String] with java.io.Serializable]) = {
    /* The ascendingSort variable stores the sorting order and switches to the other value after a 
      sorting has been done. */
    var ascendingSort = true

    /* A new Link is being created with the sorting mechanism inside the onClick method */
    val msiAjaxLink = new MSIndicatingAjaxLink[String](id) with java.io.Serializable {
      def onClick(target: AjaxRequestTarget) {

        /* Clear the master list */
        articleList.clear; articleList.++=(_articleList.toList);
        _articleList.clear;

        /* prepend the newly added articles to the existing master list */
        /* Sorting shall be done for any of the other columns 
           First clear the current list */
        /* _masterList.clear(); */

        var sortingAlg = this.getId() match {
          case ("artnoLnk") if ascendingSort => (a1: ProjectArtEntity, a2: ProjectArtEntity) => if (a1.artNo < a2.artNo) true else false
          case ("artnoLnk") => (a1: ProjectArtEntity, a2: ProjectArtEntity) => if (a1.artNo > a2.artNo) true else false
          case ("artdescLnk") if ascendingSort => (a1: ProjectArtEntity, a2: ProjectArtEntity) => if (a1.artDesc < a2.artDesc) true else false
          case ("artdescLnk") => (a1: ProjectArtEntity, a2: ProjectArtEntity) => if (a1.artDesc > a2.artDesc) true else false
        } //end of match

        /* switch sorting order so that next time sorting will be done the other way round */
        ascendingSort = !ascendingSort
        _articleList.appendAll(articleList.sortWith(sortingAlg))

        /* tell the AJAX request target to render the container anew */
        target.add(articleWmc)
      } //end of onClick
    } //end of MSIndicatingAjaxLink

    msiAjaxLink.setOutputMarkupId(true)
    linkMap += (id -> msiAjaxLink)
    msiAjaxLink
  } //end of createIndicatingAjaxLink
    
  articleWmc add createIndicatingAjaxLink("artnoLnk", linkMap)
  articleWmc add createIndicatingAjaxLink("artdescLnk", linkMap)
  
  /**
   * Display Data
   */
  var ldv = new ListDataProvider[ProjectArtEntity](articleList)

  val listview = new DataView[ProjectArtEntity]("proArticle", ldv, pageSize) {
    @Override
    def populateItem(item: Item[ProjectArtEntity]) {

      val wmc = new RowWMC("wmc", item, () => {
        val absoluteIndex = _articleList.indexOf(item.getModelObject())
        val relIndex = absoluteIndex % (getItemsPerPage())
        relIndex.toInt
      })
      wmc.setOutputMarkupId(true)
      item add wmc

      val artselect = item.getModelObject()
      wmc add (MSLabel("artno", VarModel(artselect.artNo.toString())).setVisible(true))
      wmc add (MSLabel("artdesc", VarModel(artselect.artDesc.toString())).setVisible(true))
    }
  }
  articleWmc.add(listview)

  /** Adding the article list pager */
  var artListPager = new MSPagingNavigatorWithSizeControl("pager", listview, linkMap.values.toList, false,
    (c: AjaxLink[String] with java.io.Serializable) => c.getId(),
    (c: AjaxLink[String]) => c.isVisible,
    (c: AjaxLink[String], s: Boolean) => c.setVisible(s)) {

    override protected def onAjaxEvent(target: AjaxRequestTarget): Unit = {
      super.onAjaxEvent(target)
      /* Set the proper parent once the page is changed.*/
      //      setProperParent(true, target)
//      <!-- MBO201204-->
      doInitialize
      target add articleWmc

    } //end of onAjaxEvent 
  };
  artListPager.colSelectLnk.setVisibilityAllowed(false)
  articleWmc.add(artListPager)
  //end of

  def doInitialize = {
    try {
      if (_articleList.size > 0) {
        selectedRow = _articleList.head
        currArtIndex = _articleList.indexOf(selectedRow)
      } //end of size check.

    } catch {
      case e: Exception => log.error(" Aricle list initialization failed:" ,e)
    }
  } //end of doInitialize

  var toProjectText = new MSLabel("toProjectText", VarModel(mainPage.getKeyVal("to_project")))
  articleMoveForm.add(toProjectText)

  
  /** Prepare ListChoice to set new OSGroup
   * 1. make a copy for different result sets
   * 1.1 osWithCurrGroup
   * 1.2 osPossibleNewGroups
   * 2. find different OSGroupId to the used
   * 3. create a Key - groupBy
   * 4. set keySet
   */ 
  val projectsList = mainPage.assrtdbList.filter(pro => pro.status != RootAppConstants.CLOSED && pro.projektID != mainPage.selFLEnty.proId && pro.puar ==mainPage.selFLEnty.puar ) // copy
  
  val projectWithStatusGroup = projectsList.groupBy(a => a.assrtName + " - " + a.status)
  val selectableProList = new ListBuffer[String]() ++ projectWithStatusGroup.keySet
  
  var newProjectList: String = ""
  var bEditable = false 
  
  val projectList = new ListChoice[String]("projectList", VarModel(newProjectList, newProjectList_= ), selectableProList) 
  projectList.add(new AjaxFormComponentUpdatingBehavior("onchange") { 
    override def onUpdate(target: AjaxRequestTarget) { bEditable = true; target.add(articleMoveForm); } //end of onUpdate
  })
  projectList.setOutputMarkupId(true)
  articleMoveForm.add(projectList)
  
  /** Submit Link Behaviour 
   * 1. getMSSetSubmitLnk 	-> MSSettings
   * 2. ajaxFctSubmitOk 	-> Submit Handling
   * 3. ajaxFctSubmitErr 	-> Error Handling
   * 4. lnkOkSubmit      	-> MSAjaxSubmitLink Parameter
   */
  def getMSSetSubmitLnk(): MSCompSettings = MSCompSettings( () => true, () => bEditable )
  
  val ajaxFctSubmitOk = { (target: AjaxRequestTarget, form : Form[_]) => {
    log.info("Start: Article Move Operation in Project Article"); val startTime = getLogTime
    val selProEntity = projectWithStatusGroup.get(newProjectList)
    log.info("Selected target project info to move the Articles"+ selProEntity.toString)
    selProEntity.isDefined match {
      case true  => {
        val res = mainPage.proArtGlue.moveArtListToNewProject(articleList, selProEntity.get.head)
    
    res._1 match {
          case 0 => mainPage.validate.generateMsg(res._2, res._3, target)
          case 1 => { if(RootApp.isCBExportAllow.equalsIgnoreCase("J")) mainPage.buttonPanel.operation.doCallBCUpdate();mainPage.validate.generateMsg(res._2, res._3, target); mainPage.btnPanel.operation.doRefresh(target) }
          case -1 => { mainPage.showErrorMsg("Aricle Move Operation Failed ", target) }
          case _ => { log.error("No Matching condition returns " + res) }
        }
        
         log.info("End:  Article Move Operation in Project Article " + getLogDuration(startTime))
     modal.close(target) 
      }
      case false => {
        mainPage.showInfoMsg("Aricle Move Operation Failed ", target)
      }
      
    }
     
    
    
    } 
  }
  val ajaxFctSubmitErr = { (target: AjaxRequestTarget, form : Form[_]) => log.debug("Project Article Move - Submit Error") }
  val lnkOkSubmit = MSAjaxSubmitLink( "ok", articleMoveForm, ajaxFctSubmitOk, ajaxFctSubmitErr, articleMoveForm)(MSAjaxSettings(ConfirmationListener(mainPage, "areYouSureDoYouWantToMoveArt",() =>isStockOrdExists), getMSSetSubmitLnk))
  
  /**
   * Cancel Submit Behaviour
   * 1. getMSSetCancel	-> MS Settings
   * 2. ajaxFctClick	-> Ok Handling
   * 3. ajaxFctErr		-> Err handling
   * 4. lnkCancelSubmit -> MSAjaxLink
   */
  def getMSSetCancel(): MSCompSettings = MSCompSettings(() => true )
  val ajaxFctClick = { (target: AjaxRequestTarget) => {  modal.close(target) } }
  val ajaxFctErr = { (target: AjaxRequestTarget) => log.debug("Project Article Move - Submit Error") }
  val lnkCancelSubmit = MSAjaxLink("cancel", ajaxFctClick, ajaxFctErr, articleMoveForm)(getMSSetCancel)



}