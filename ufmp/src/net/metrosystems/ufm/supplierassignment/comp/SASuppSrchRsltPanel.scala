package net.metrosystems.ufm.supplierassignment.comp

import net.metrosystems.base.web.component.wmc.RowWMC
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.markup.repeater.data.DataView
import org.apache.wicket.ajax.AjaxRequestTarget
import scala.collection.mutable.ListBuffer
import net.metrosystems.ufm.supplierassignment.entity.SASuppSrchRsltEntity
import net.metrosystems.base.web.component.link.MSIndicatingAjaxLink
import net.metrosystems.base.web.component.MSPagingNavigatorWithSizeControl
import org.apache.wicket.markup.repeater.data.ListDataProvider
import org.apache.wicket.ajax.markup.html.AjaxLink
import scala.collection.mutable.ListMap
import org.apache.wicket.markup.repeater.Item
import org.apache.wicket.markup.html.panel.Panel
import org.apache.wicket.markup.html.form.Form
import scala.collection.JavaConversions.bufferAsJavaList
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.component.label.MSLabel
import net.metrosystems.base.web.model.VarModel
import org.apache.wicket.ajax.markup.html.form.AjaxSubmitLink
import net.metrosystems.base.web.component.checkbox.MSAjaxCheckBox
import scala.collection.mutable.HashMap
import net.metrosystems.base.util.StateChangeType
import net.metrosystems.base.web.component.link.MSAjaxSubmitLink
import net.metrosystems.base.web.component.link.MSAjaxLink
import net.metrosystems.base.web.session.RootSession

class SASuppSrchRsltPanel(id: String, var masterList: List[SASuppSrchRsltEntity], parent: SASuppSrchPanel) extends Panel(id) {
  /*initializations*/
  val selSupEntities = ListBuffer[SASuppSrchRsltEntity]()
  var pageSize = 5

  var doCallNextButton = false

  var _masterList = ListBuffer[SASuppSrchRsltEntity]()
  //Sort the master list suppliers in ascending order 
  _masterList.++=:(masterList.sortWith((a, b) => (a.supNo < b.supNo)))

  def getDoCallNextButton() = doCallNextButton

  /*create form, sGWmc and add their components to them*/
  val supRsltForm = new Form("supRsltForm")
  this add (supRsltForm)
  supRsltForm.setOutputMarkupId(true)

  val supRsltWmc = new WebMarkupContainer("supRsltWmc")
  supRsltWmc.setOutputMarkupId(true)
  supRsltForm.add(supRsltWmc)

  // create Header Information
  var linkMap = ListMap[String, MSIndicatingAjaxLink[String] with java.io.Serializable]()

  var isAllSelected = false
  MSAjaxCheckBox("headcheck", VarModel(isAllSelected,
    (bool: Boolean) => {
      isAllSelected_=(bool);
      _masterList.foreach(_.selected_=(isAllSelected))
    }),

    (target: AjaxRequestTarget) => {
      log.debug("headcheck" + isAllSelected)
      (isAllSelected) match {
        case true => _masterList.foreach(enty => if (!selSupEntities.contains(enty)) selSupEntities.+=(enty))
        case false => selSupEntities.clear
      }
      target add supRsltWmc
    },
    supRsltWmc)

  supRsltWmc add createIndicatingAjaxLink("supNoLnk", linkMap)
  supRsltWmc add createIndicatingAjaxLink("supNameLnk", linkMap)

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
          case ("supNoLnk") if ascendingSort => (a1: SASuppSrchRsltEntity, a2: SASuppSrchRsltEntity) => if (a1.supNo < a2.supNo) true else false
          case ("supNoLnk") => (a1: SASuppSrchRsltEntity, a2: SASuppSrchRsltEntity) => if (a1.supNo > a2.supNo) true else false
          case ("supNameLnk") if ascendingSort => (a1: SASuppSrchRsltEntity, a2: SASuppSrchRsltEntity) => if (a1.supName < a2.supName) true else false
          case ("supNameLnk") => (a1: SASuppSrchRsltEntity, a2: SASuppSrchRsltEntity) => if (a1.supName > a2.supName) true else false
          case _ => (a1: SASuppSrchRsltEntity, a2: SASuppSrchRsltEntity) => true
        } //end of match
        //switch sorting order so that next time sorting will be done the other way round 
        ascendingSort = !ascendingSort
        _masterList.appendAll(masterList.sortWith(sortingAlg))
        // tell the AJAX request target to render the container anew 
        target.add(supRsltWmc)
        target.appendJavaScript("$('input[tabindex=1]').select();")
      } //end of onClick
    } //end of MSIndicatingAjaxLink
    msiAjaxLink.setOutputMarkupId(true)
    linkMap += (id -> msiAjaxLink)
    msiAjaxLink
  } //end of createIndicatingAjaxLink

  //start of list data provider and sup data view
  var ldv = new ListDataProvider[SASuppSrchRsltEntity](_masterList)

  val supDataView = new DataView[SASuppSrchRsltEntity]("supDataView", ldv) {
    val serialVersionUID = 1L
    @Override
    def populateItem(entity: Item[SASuppSrchRsltEntity]) {
      //Reassign the page size, if user changes the page size 
      var isPageChanged = false
      var itemsPerPage = getItemsPerPage
      if (pageSize != itemsPerPage) {
        isPageChanged = true
        pageSize = itemsPerPage.toInt
      } //end of page size change check.
      val rowWmc = new RowWMC("rowWmc", entity)
      rowWmc.setOutputMarkupId(true)
      val supRsltEnty = entity.getModelObject()

      MSAjaxCheckBox("check", VarModel(supRsltEnty.selected, supRsltEnty.selected_=), (target: AjaxRequestTarget) =>
        {
          if (!selSupEntities.contains(supRsltEnty) && supRsltEnty.selected)
            selSupEntities.+=(supRsltEnty)
          if (selSupEntities.size > 0 && selSupEntities.contains(supRsltEnty) && !supRsltEnty.selected)
            selSupEntities.-=(supRsltEnty)
        }, rowWmc)
      rowWmc add (MSLabel("supNo", VarModel(supRsltEnty.supNo.toString())))
      rowWmc add (MSLabel("supName", VarModel(supRsltEnty.supName, supRsltEnty.supName_=)))
      entity add rowWmc
    }
  }
    /*UFM-524 Usability - Ease up screen handling by saving number of lines user-screen individual*/
  val userPreferedRows=getSession().asInstanceOf[RootSession].getUserPreferedRowsInDB(this.getClass.getSimpleName)
  if(userPreferedRows!=0)pageSize=userPreferedRows
  supDataView.setItemsPerPage(pageSize)
  supRsltWmc.add(supDataView)

  /** Adding the supplier list pager */
  var supListPager = new MSPagingNavigatorWithSizeControl("pager", supDataView, linkMap.values.toList, true,
    (c: AjaxLink[String] with java.io.Serializable) => c.getId(),
    (c: AjaxLink[String]) => c.isVisible,
    (c: AjaxLink[String], s: Boolean) => c.setVisible(s),this.getClass.getSimpleName) {

    override protected def onAjaxEvent(target: AjaxRequestTarget): Unit = {
      super.onAjaxEvent(target)
      /* Set the proper parent once the page is changed.*/
      doInitialize
      target.appendJavaScript("Wicket.Window.get().center();")
      supRsltWmc.add(supDataView)
      target add supRsltWmc
    } //end of onAjaxEvent 
  };

  supListPager.colSelectLnk.setVisibilityAllowed(false)
  supRsltWmc.add(supListPager)

  /** OK button of a modal window */
  var okSubmitLink = MSAjaxSubmitLink("ok", supRsltForm,
    // if no Values are transfered, check if form processing was done - 
    // and have in Mind that F7/F8 use AJAX  (no form processing by default!) 
    (target: AjaxRequestTarget, form: Form[_]) => {
      //the below selSupEntities property has to be accessed by SAArtPanel in order to get selected suppliers for the selected SAArtPanel article
      try {
        if(selSupEntities.size > 0){
        /**When Adding supplier, the changes of the screen should be saved.*/
        if (parent.parent.saArtList._masterList.filter(ele => ele.getChangeType == StateChangeType.UPDATE || ele.getPriceChangeType == StateChangeType.UPDATE).size > 0) {
          log.info("SA Article save called before Add supplier in Level " + parent.parent.level + " Call")
          parent.parent.mainPage.getSACUDGlue.doSync4ArtLevel(parent.parent.saArtList._masterList)
        }
        if (parent.parent.level.equalsIgnoreCase("ArtLevel")) parent.parent.mainPage.getSACUDGlue.addSuplr(selSupEntities, parent.parent.saArtList.selectedArticle)
        else parent.parent.mainPage.getSACUDGlue.addSuplr(selSupEntities, parent.parent.saArtList.selectedArticle, parent.parent.mainPage.saDCPanel.selectedDCEntity)
        parent.parent.mainPage.operations.doArtDCRefresh(target)
        parent.parent.mainPage.saArtList.setArticleSelection(target)

        parent.parent.mainPage.modal.close(target)
        var supNumbs = ""
        selSupEntities.foreach(enty => {
          supNumbs = supNumbs + enty.supNo.toString + ","
        })
        
        log.info("Add supplier operation called at "+ parent.parent.level+" to add suppliers  "+supNumbs +"  to the article:" + parent.parent.saArtList.selectedArticle.artNr +
            (if (parent.parent.level.equalsIgnoreCase("ArtLevel")) "" else " for DC "+ parent.parent.mainPage.saDCPanel.selectedDCEntity.dcNo))
       parent.parent.mainPage.showInfoMsg(parent.parent.mainPage.getKeyValue("saAddSuplr", HashMap[String, String]("supNo" -> supNumbs.substring(0, supNumbs.length() - 1), "artNo" -> selSupEntities.head.artNo.toString)), target)
       parent.parent.showInfoMsg(parent.parent.getKeyVal("saSaveMsg"), target)
        } else parent.parent.mainPage.showErrorMsg(parent.parent.mainPage.getKeyVal("ReqAtLeastOneSup"), target)
        } catch {
        case e: Exception => {
          log.error("Selected Parent Record:" + parent.parent.saArtList.selectedArticle)
          log.error("Population of suppliers records is failed for a selected parent record (Article)" ,e)
        }
      }
    },
    (target: AjaxRequestTarget, form: Form[_]) => {})
  supRsltForm.add(okSubmitLink)

  /** Cancel button of a modal window */
  val lnk = MSAjaxLink("cancel",
    (target: AjaxRequestTarget) => {
      onAbort(target)
    },
    (target: AjaxRequestTarget) => {
      onAbort(target)
    }
  )
  supRsltForm.add(lnk)

  /**
   * Will respond for dialog abort.
   */
  def onAbort = (target: AjaxRequestTarget) => {
    log.trace("...called onAbort")
    parent.parent.mainPage.removeMsg(target)
    parent.parent.mainPage.modal.close(target)
  } //end of onAbort

  def doInitialize = {
    try {
      /*if (_masterList.size > 0 && selSupEnty == null) {
        selSupEnty_=(parent.selSupEnty); log.debug("set proper selection object" + selSupEnty)
        //supRadioGrp.setModelObject(selSupEnty)
      }*/ //end of size check.

    } catch {
      case e: Exception => log.error(" set supplier Selection failed:" ,e)
    }
  } //end of doInitialize

  /**
   * sets the selected supplier
   */
  //def setSelectedParentObject(selVO: DSDOrdSupRsltEntity): Unit = { parent.setDSDOrdSupRsltEntity(selVO); selSupEnty = selVO }

}
