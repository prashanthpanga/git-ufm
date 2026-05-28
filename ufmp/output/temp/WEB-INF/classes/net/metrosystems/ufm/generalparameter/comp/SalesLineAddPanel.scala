package net.metrosystems.ufm.generalparameter.comp

import scala.collection.mutable.ListBuffer
import net.metrosystems.ufm.generalparameter.entity.SalesLineEntity
import net.metrosystems.base.web.component.wmc.RowWMC
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.markup.repeater.data.DataView
import org.apache.wicket.ajax.AjaxRequestTarget
import net.metrosystems.base.web.component.link.MSIndicatingAjaxLink
import net.metrosystems.base.web.component.MSPagingNavigatorWithSizeControl
import org.apache.wicket.markup.repeater.data.ListDataProvider
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.markup.html.panel.Panel
import net.metrosystems.base.web.component.radio.MSAjaxRadioGroup
import net.metrosystems.base.web.model.VarModel
import net.metrosystems.base.web.component.radio.MSAjaxRadioButton
import org.apache.wicket.markup.repeater.Item
import scala.collection.mutable.ListMap
import scala.collection.JavaConversions.{ bufferAsJavaList, seqAsJavaList }
import net.metrosystems.base.util.UFMLogger.log
import org.apache.wicket.ajax.markup.html.AjaxLink
import net.metrosystems.base.web.component.label.MSLabel
import org.apache.wicket.ajax.AjaxEventBehavior
import net.metrosystems.base.web.component.util.MSCompSettings
import net.metrosystems.base.web.component.link.MSAjaxLink
import net.metrosystems.base.web.session.RootSession

class SalesLineAddPanel(id: String, var masterList: List[SalesLineEntity], parent: SalesLineTabPanel) extends Panel(id) {

  /*initializations*/
  var selSLEnty: SalesLineEntity = null
  var pageSize = 5

  var doCallNextButton = false

  var _masterList = ListBuffer[SalesLineEntity]()
  //Sort the master list suppliers in ascending order 
  _masterList.++=:(masterList.sortWith((a, b) => (a.id < b.id)))

  def getDoCallNextButton() = doCallNextButton

  /*create form, sGWmc and add their components to them*/
  val form = new Form("form")
  this add (form)
  form.setOutputMarkupId(true)

  val wmc = new WebMarkupContainer("wmc"){
    override protected def onConfigure() = {
      setVisibilityAllowed(_masterList.size >0)
    }
  } //end of btnwmc  
  wmc.setOutputMarkupId(true)
  form.add(wmc)

  // create Header Information
  var linkMap = ListMap[String, MSIndicatingAjaxLink[String] with java.io.Serializable]();
  wmc add createIndicatingAjaxLink("slIDLnk", linkMap)
  wmc add createIndicatingAjaxLink("slNameLnk", linkMap)

  def createIndicatingAjaxLink(id: String, linkMap: ListMap[String, MSIndicatingAjaxLink[String] with java.io.Serializable]) = {

    /**
     * The ascendingSort variable stores the sorting order and switches to the other value after a
     * sorting has been done.
     */
    var ascendingSort = true
    // A new Link is being created with the sorting mechanism inside the onClick method 
    val msiAjaxLink = new MSIndicatingAjaxLink[String](id) with java.io.Serializable {
      def onClick(target: AjaxRequestTarget) {
        /*  Clear the master list */
        masterList = Nil; masterList.++=(_masterList.toList);
        _masterList.clear();
        var sortingAlg = this.getId() match {
          case ("slIDLnk") if ascendingSort => (a1: SalesLineEntity, a2: SalesLineEntity) => if (a1.id < a2.id) true else false
          case ("slIDLnk") => (a1: SalesLineEntity, a2: SalesLineEntity) => if (a1.id > a2.id) true else false
          case ("slNameLnk") if ascendingSort => (a1: SalesLineEntity, a2: SalesLineEntity) => if (a1.slName < a2.slName) true else false
          case ("slNameLnk") => (a1: SalesLineEntity, a2: SalesLineEntity) => if (a1.slName > a2.slName) true else false
          case _ => (a1: SalesLineEntity, a2: SalesLineEntity) => true
        } //end of match
        //switch sorting order so that next time sorting will be done the other way round 
        ascendingSort = !ascendingSort
        _masterList.appendAll(masterList.sortWith(sortingAlg))
        // tell the AJAX request target to render the container anew 
        target.add(wmc)
        target.appendJavaScript("$('input[tabindex=1]').select();")
      } //end of onClick
    } //end of MSIndicatingAjaxLink
    msiAjaxLink.setOutputMarkupId(true)
    linkMap += (id -> msiAjaxLink)
    msiAjaxLink
  } //end of createIndicatingAjaxLink

  var slRadioGrp = MSAjaxRadioGroup[SalesLineEntity]("slRadioGrp", VarModel(selSLEnty, (sup: SalesLineEntity) => {
    selSLEnty = (sup)
  }), (target: AjaxRequestTarget) => {}, wmc)
  slRadioGrp.setRenderBodyOnly(false)
  slRadioGrp.setOutputMarkupId(true)

  wmc add (slRadioGrp)

  //start of list data provider and sup data view
  var ldv = new ListDataProvider[SalesLineEntity](_masterList)

  val slDataView = new DataView[SalesLineEntity]("slDataView", ldv) {
    val serialVersionUID = 1L
    @Override
    def populateItem(entity: Item[SalesLineEntity]) {
      //Reassign the page size, if user changes the page size 
      var isPageChanged = false
      var itemsPerPage = getItemsPerPage
      if (pageSize != itemsPerPage) {
        isPageChanged = true
        pageSize = itemsPerPage.toInt
      } //end of page size change check.
      val rowWmc = new RowWMC("rowWmc", entity)
      rowWmc.setOutputMarkupId(true)
      val slEnty = entity.getModelObject()

      val slRadioBtn = MSAjaxRadioButton[SalesLineEntity]("slRadioBtn", VarModel(slEnty, (sup: SalesLineEntity) => {
        selSLEnty = (sup)
      }), (target: AjaxRequestTarget) => {}, slRadioGrp)

      slRadioBtn.add(new AjaxEventBehavior("onchange") {
        def onEvent(target: AjaxRequestTarget): Unit = {
          log.info("Selected supplier is ..." + slEnty.toString())
          setSelectedParentObject(slEnty)
          if (selSLEnty != null) {
            //parent.changeSup(selSLEnty, target)
            //selSLEnty.selected_=(true)
          }
        }
      })
      rowWmc add (slRadioBtn)
      rowWmc add (MSLabel("slId", VarModel(slEnty.id.toString())))
      rowWmc add (MSLabel("slName", VarModel(slEnty.slName)))
      entity add rowWmc
    }
  }
  /*UFM-524 Usability - Ease up screen handling by saving number of lines user-screen individual*/
  val userPreferedRows=getSession.asInstanceOf[RootSession].getUserPreferedRowsInDB(this.getClass.getSimpleName)
  if(userPreferedRows!=0)pageSize=userPreferedRows
  slDataView.setItemsPerPage(pageSize)
  slRadioGrp.add(slDataView)

  /** Adding the supplier list pager */
  var supListPager = new MSPagingNavigatorWithSizeControl("pager", slDataView, linkMap.values.toList, true,
    (c: AjaxLink[String] with java.io.Serializable) => c.getId(),
    (c: AjaxLink[String]) => c.isVisible,
    (c: AjaxLink[String], s: Boolean) => c.setVisible(s),this.getClass.getSimpleName) {

    override protected def onAjaxEvent(target: AjaxRequestTarget): Unit = {
      super.onAjaxEvent(target)
      /* Set the proper parent once the page is changed.*/
      doInitialize
      slRadioGrp.add(slDataView)
      target add wmc
    } //end of onAjaxEvent 
  };

  supListPager.colSelectLnk.setVisibilityAllowed(false)
  slRadioGrp.add(supListPager)

  val doErrorFunc = (target: AjaxRequestTarget) => { log.debug("********Error occurred***********") }

  val doAddSLFunc = (target: AjaxRequestTarget) => {
    try {
      if (selSLEnty != null) {
        val mainSl = parent._masterList.filter(_.isMainSalesLine)
        val mainSLPsuedoHierNr = if(mainSl.size > 0) mainSl.head.pseudoStHierNr.toInt else 0
        log.info("Adding of  sub sales line operation triggred for SL :" + selSLEnty.id)
        val result = parent.slGlue.addSubSL(selSLEnty, parent.mainScreen.getLoggedInUserID,mainSLPsuedoHierNr)
        if (result == 1) {
          parent._masterList.clear()
          parent._masterList.appendAll(parent.getEntityData().sortBy(_.sl_id))
          target.add(parent.mainwmc)
          parent.mainScreen.showInfoMsg(parent.mainScreen.getKeyVal("slAddedSuccessfully"), target); parent.modal.close(target)
        }
      } else parent.mainScreen.showInfoMsg(parent.mainScreen.getKeyVal("PlzSelSalesLine"), target)
    } catch {
      case e: Exception => {parent.mainScreen.showErrorMsg("Adding of Sub Sales line operation is failed. ", target)
        log.error("Adding of Sub Sales line operation is failed.  " , e)
      }
    }
  }

  val doCancelFunc = (target: AjaxRequestTarget) => {
    parent.mainScreen.removeMsg(target)
    target.add(getPage())
    parent.modal.close(target)
  }

  MSAjaxLink("ok", doAddSLFunc, doErrorFunc, wmc)(MSCompSettings(() => true, () => true))
  MSAjaxLink("cancel", doCancelFunc, doErrorFunc, wmc)(MSCompSettings(() => true, () => true))

  def doInitialize = {
    try {
      if (_masterList.size > 0 && selSLEnty == null) {
        //  selSLEnty_=(parent.selSLEnty); log.debug("set proper selection object" + selSLEnty)
        //  supRadioGrp.setModelObject(selSLEnty)
      } //end of size check.

    } catch {
      case e: Exception => log.error(" set supplier Selection failed:" , e)
    }
  } //end of doInitialize

  /**
   * sets the selected supplier
   */

  def setSelectedParentObject(selVO: SalesLineEntity): Unit = { selSLEnty = selVO }

}