package net.metrosystems.ufm.stockorder.comp

import scala.collection.JavaConversions._
import scala.collection.mutable.ListBuffer
import scala.collection.mutable.ListMap
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.markup.html.panel.Panel
import org.apache.wicket.markup.repeater.data.ListDataProvider
import net.metrosystems.base.web.component.link.MSIndicatingAjaxLink
import net.metrosystems.base.web.component.radio.MSAjaxRadioButton
import net.metrosystems.base.web.component.radio.MSAjaxRadioGroup
import net.metrosystems.base.web.model.VarModel
import net.metrosystems.ufm.ordermaintenance.OMFilterPanel
import net.metrosystems.ufm.stockorder.entity.StkOrdDCDeldayHolidayEntity
import org.apache.wicket.ajax.AjaxEventBehavior
import org.apache.wicket.markup.repeater.data.DataView
import net.metrosystems.base.web.component.wmc.RowWMC
import org.apache.wicket.markup.repeater.Item
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.component.label.MSLabel
import net.metrosystems.base.web.component.MSPagingNavigatorWithSizeControl
import org.apache.wicket.ajax.markup.html.AjaxLink
import org.apache.wicket.extensions.ajax.markup.html.modal.ModalWindow
import net.metrosystems.ufm.stockorder.entity.StkOrdSelectedFilterEntity
import net.metrosystems.ufm.stockorder.StockOrderScreen
import net.metrosystems.base.web.component.link.MSAjaxSubmitLink
import org.apache.wicket.request.mapper.parameter.PageParameters
import scala.beans.BeanProperty
import com.google.gson.Gson
import java.util.ArrayList
import java.util.HashMap
import com.fasterxml.jackson.databind.ObjectMapper
import net.metrosystems.base.web.behavior.TableHighlightBehavior
import net.metrosystems.base.web.behavior.TableClickSelectionBehavior

class StockOrderDCDeldayHolidayPanel(id: String, modal: ModalWindow, var masterList: List[StkOrdDCDeldayHolidayEntity], parent: StkOrdSelectedFilterEntity, mainPage: StockOrderScreen, submitParameters: PageParameters, targetmain: AjaxRequestTarget) extends Panel(id) {

  /*initializations*/

  var pageSize = 5
 
  var doCallNextButton = false

  var _masterList = ListBuffer[StkOrdDCDeldayHolidayEntity]()
  //Sort the master list suppliers in ascending order 
  _masterList.++=:(masterList.sortWith((a, b) => (a.dcNo < b.dcNo)))
  var selSupEnty: StkOrdDCDeldayHolidayEntity = masterList.head
  def getDoCallNextButton() = doCallNextButton

  /*create form, sGWmc and add their components to them*/
  val dcDeldayHolidayForm = new Form("dcDeldayHolidayForm")
  this add (dcDeldayHolidayForm)
  dcDeldayHolidayForm.setOutputMarkupId(true)

  val dcDeldayHolidayWmc = new WebMarkupContainer("dcDeldayHolidayWmc")
  dcDeldayHolidayWmc.setOutputMarkupId(true)
  dcDeldayHolidayForm.add(dcDeldayHolidayWmc)

  // create Header Information
  var linkMap = ListMap[String, MSIndicatingAjaxLink[String] with java.io.Serializable]();
  dcDeldayHolidayWmc add createIndicatingAjaxLink("dcNrLnk", linkMap)
  dcDeldayHolidayWmc add createIndicatingAjaxLink("delDayLnk", linkMap)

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
          case ("dcNrLnk") if ascendingSort => (a1: StkOrdDCDeldayHolidayEntity, a2: StkOrdDCDeldayHolidayEntity) => if (a1.dcNo < a2.dcNo) true else false
          case ("dcNrLnk") => (a1: StkOrdDCDeldayHolidayEntity, a2: StkOrdDCDeldayHolidayEntity) => if (a1.dcNo > a2.dcNo) true else false
          case ("delDayLnk") if ascendingSort => (a1: StkOrdDCDeldayHolidayEntity, a2: StkOrdDCDeldayHolidayEntity) => if (a1.delday < a2.delday) true else false
          case ("delDayLnk") => (a1: StkOrdDCDeldayHolidayEntity, a2: StkOrdDCDeldayHolidayEntity) => if (a1.delday > a2.delday) true else false
          case _ => (a1: StkOrdDCDeldayHolidayEntity, a2: StkOrdDCDeldayHolidayEntity) => true
        } //end of match
        //switch sorting order so that next time sorting will be done the other way round 
        ascendingSort = !ascendingSort
        _masterList.appendAll(masterList.sortWith(sortingAlg))
        // tell the AJAX request target to render the container anew 
        target.add(dcDeldayHolidayWmc)
        target.appendJavaScript("$('input[tabindex=1]').select();")
      } //end of onClick
    } //end of MSIndicatingAjaxLink
    msiAjaxLink.setOutputMarkupId(true)
    linkMap += (id -> msiAjaxLink)
    msiAjaxLink
  } //end of createIndicatingAjaxLink

  var ldv = new ListDataProvider[StkOrdDCDeldayHolidayEntity](_masterList)

  val headgroup = MSAjaxRadioGroup("headsupRadioGrp", VarModel(selSupEnty.selected, selSupEnty.selected_=), (target: AjaxRequestTarget) => {}, dcDeldayHolidayWmc)

  val headsupRadioBtntrue = MSAjaxRadioButton("headsupRadioBtntrue", VarModel("true"), (target: AjaxRequestTarget) => {}, headgroup)
  val headsupRadioBtnfalse = MSAjaxRadioButton("headsupRadioBtnfalse", VarModel("false"), (target: AjaxRequestTarget) => {}, headgroup)
  headsupRadioBtntrue.add(new AjaxEventBehavior("onchange") {
    def onEvent(target: AjaxRequestTarget): Unit = {
      log.info("Selected supplier is ..." + selSupEnty.toString())
      if (selSupEnty != null) {
        selSupEnty.selected_=("true")
        _masterList.map { ele => ele.selected_=("true") }
        target.add(headgroup)
        target.add(dcDeldayHolidayWmc)
        log.info("Selected supplier is ..." + _masterList.toString())
      }
    }
  })
  headsupRadioBtnfalse.add(new AjaxEventBehavior("onchange") {
    def onEvent(target: AjaxRequestTarget): Unit = {
      log.info("Selected supplier is ..." + selSupEnty.toString())
      if (selSupEnty != null) {
        selSupEnty.selected_=("false")
        _masterList.map { ele => ele.selected_=("false") }
        target.add(headgroup)
        target.add(dcDeldayHolidayWmc)
        log.info("Selected supplier is ..." + _masterList.toString())
      }
    }
  })

  headgroup.setRenderBodyOnly(false)
  headgroup.setOutputMarkupId(true)
  dcDeldayHolidayWmc.add(headgroup);
  def setSelectedParentObject(selVO: StkOrdDCDeldayHolidayEntity): Unit = { selSupEnty = selVO }

  val stockDcDataView = new DataView[StkOrdDCDeldayHolidayEntity]("stockDcDataView", ldv) {
    val serialVersionUID = 1L
    @Override
    def populateItem(entity: Item[StkOrdDCDeldayHolidayEntity]) {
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

      val group = MSAjaxRadioGroup("supRadioGrp", VarModel(supRsltEnty.selected, supRsltEnty.selected_=), (target: AjaxRequestTarget) => {}, rowWmc)

      val supRadioBtntrue = MSAjaxRadioButton("supRadioBtntrue", VarModel("true"), (target: AjaxRequestTarget) => {}, group)
      val supRadioBtnfalse = MSAjaxRadioButton("supRadioBtnfalse", VarModel("false"), (target: AjaxRequestTarget) => {}, group)

      supRadioBtntrue.add(new AjaxEventBehavior("onchange") {
        def onEvent(target: AjaxRequestTarget): Unit = {
          log.info("Selected supplier is ..." + supRsltEnty.toString())
          if (supRsltEnty != null) {
            supRsltEnty.selected_=("true")
          }
        }
      })
      supRadioBtnfalse.add(new AjaxEventBehavior("onchange") {
        def onEvent(target: AjaxRequestTarget): Unit = {
          log.info("Selected supplier is ..." + supRsltEnty.toString())
          // setSelectedParentObject(supRsltEnty)
          if (supRsltEnty != null) {
            // parent.changeSup(selSupEnty, target)
            supRsltEnty.selected_=("false")
          }
        }
      })

      rowWmc add (MSLabel("dcNo", VarModel(supRsltEnty.dcNo.toString())))
      rowWmc add (MSLabel("delDay", VarModel(supRsltEnty.delday)))
      group.setRenderBodyOnly(false)
      group.setOutputMarkupId(true)
      rowWmc.add(group);
      entity add rowWmc
    }
  }
    /*UFM-524 Usability - Ease up screen handling by saving number of lines user-screen individual*/
  val userPreferedRows=mainPage.rootSession.getUserPreferedRowsInDB(this.getClass.getSimpleName)
  if(userPreferedRows!=0)pageSize=userPreferedRows
  stockDcDataView.setItemsPerPage(pageSize)
  dcDeldayHolidayWmc.add(stockDcDataView)
  dcDeldayHolidayWmc.add(new TableClickSelectionBehavior("#pageList"))
  dcDeldayHolidayWmc.add(new TableHighlightBehavior("#pageList"))

  /** Adding the supplier list pager */
  var supListPager = new MSPagingNavigatorWithSizeControl("pager", stockDcDataView, linkMap.values.toList, true,
    (c: AjaxLink[String] with java.io.Serializable) => c.getId(),
    (c: AjaxLink[String]) => c.isVisible,
    (c: AjaxLink[String], s: Boolean) => c.setVisible(s),this.getClass.getSimpleName) {

    override protected def onAjaxEvent(target: AjaxRequestTarget): Unit = {
      super.onAjaxEvent(target)
      doInitialize
      dcDeldayHolidayWmc.add(stockDcDataView)
      target add dcDeldayHolidayWmc
    } //end of onAjaxEvent 
  };

  supListPager.colSelectLnk.setVisibilityAllowed(false)
  dcDeldayHolidayWmc.add(supListPager)
  var isFromOK = false

  /** OK button of a dialog */
  var okSubmitLink = MSAjaxSubmitLink("ok", dcDeldayHolidayForm,
    // if no Values are transfered, check if form processing was done - 
    // and have in Mind that F7/F8 use AJAX  (no form processing by default!) 
    (target: AjaxRequestTarget, form: Form[_]) => {
      isFromOK = true
      onExecute(target)
    },
    (target: AjaxRequestTarget, form: Form[_]) => {})

  dcDeldayHolidayForm.add(okSubmitLink)
  def doInitialize = {
    try {
      if (_masterList.size > 0 && selSupEnty == null) {
    
      } //end of size check.

    } catch {
      case e: Exception => log.error(" set supplier Selection failed:", e)
    }
  } //end of doInitialize

  def onExecute = (target: AjaxRequestTarget) => {
    log.trace("called onExecute")
    if (isFromOK)
      doOnExecute(target)
  } //end of onExecute 
  def doOnExecute = (target: AjaxRequestTarget) => {
    log.trace("called onExecute")
    // if F8 shall be limited to execute only when modal is shown ...    
    if (modal.isShown()) {
      log.debug("called F8 with modal ...")

      mainPage.yellowPanel.isModalEnabled = false
      target.add(mainPage.getYellowPanel.modalpanel)
      mainPage.rootSession.setUserStockOrderDCDeldayHolidayEntity(_masterList.toList)     
      val url = urlFor(classOf[StockOrderScreen], submitParameters)
      modal.close(target)
       target.appendJavaScript("window.location='" + url + "';")
    }
  }

}
