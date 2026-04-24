package net.metrosystems.ufm.storetourmaintenance.com

import net.metrosystems.ufm.storetourmaintenance.STMScreen
import org.apache.wicket.markup.html.panel.Panel
import scala.collection.mutable.ListBuffer
import net.metrosystems.ufm.storetourmaintenance.entity.STMPanelEntity
import scala.collection.JavaConverters._
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.markup.html.WebMarkupContainer
import scala.collection.mutable.LinkedHashMap
import net.metrosystems.base.web.component.link.MSIndicatingAjaxLink
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.markup.repeater.data.ListDataProvider
import org.apache.wicket.markup.repeater.data.DataView
import org.apache.wicket.markup.repeater.Item
import org.apache.wicket.ajax.AjaxEventBehavior
import net.metrosystems.base.web.component.wmc.RowWMC
import net.metrosystems.base.web.component.label.MSLabel
import net.metrosystems.base.web.model.VarModel
import net.metrosystems.base.web.component.util.MSCompSettings
import net.metrosystems.base.web.component.checkbox.MSAjaxCheckBox
import net.metrosystems.base.util.StateChangeType
import net.metrosystems.base.web.behavior.TableHighlightBehavior
import net.metrosystems.base.web.behavior.TableClickSelectionBehavior
import net.metrosystems.base.web.component.MSPagingNavigatorWithSizeControl
import org.apache.wicket.ajax.markup.html.AjaxLink
import org.apache.wicket.markup.ComponentTag
import net.metrosystems.ufm.storetourmaintenance.entity.STMFilterEntity
import net.metrosystems.ufm.storetourmaintenance.entity.STMStQtyEntity
import net.metrosystems.base.web.component.MSModalWindow
import org.apache.wicket.extensions.ajax.markup.html.modal.ModalWindow
import net.metrosystems.base.util.UFMLogger.log

class STMPanel(id: String, var storeList: List[STMPanelEntity], selEntity: STMFilterEntity, mainPage: STMScreen) extends Panel(id) {

  var tabIndex = 1

  var isEditEnable = true
  
  var checkDiable = false

  var masterList = new ListBuffer[STMPanelEntity]()
  var x: java.util.List[STMPanelEntity] = (asJavaListConverter(masterList)).asJava

  var currArtIndex = -1
  var selectedRow: STMPanelEntity = null


  var currArtListPage = 1
  /** Size of the page in page navigator for article list data view */
  var pageSize = 20

  sortingEntities
  //doInitialize
  def sortingEntities() = {
    masterList.clear()
    masterList.++=:(storeList)
    /**sorting the articles based on quantity*/
  } //end of sortingEntities

  val form = new Form("storeLsForm")
  add(form)
  form.setOutputMarkupId(true)

  val mainwmc = new WebMarkupContainer("mainwmc")
  mainwmc.setOutputMarkupId(true)
  form.add(mainwmc)

  var modals = new MSModalWindow("modals")
  modals.setOutputMarkupId(true)
  modals.setOutputMarkupPlaceholderTag(true)
  mainwmc.add(modals)
  
  var linkMap = LinkedHashMap[String, MSIndicatingAjaxLink[String] with java.io.Serializable]()

  mainwmc add createIndicatingAjaxLink("grpBkzLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("grpStoreDescLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("storetourlink1", linkMap)
  mainwmc add createIndicatingAjaxLink("storetourlink2", linkMap)
  mainwmc add createIndicatingAjaxLink("storetourlink3", linkMap)
  mainwmc add createIndicatingAjaxLink("storetourlink4", linkMap)

  var tempLiBuf = ListBuffer[STMPanelEntity]()

  def createIndicatingAjaxLink(id: String, linkMap: LinkedHashMap[String, MSIndicatingAjaxLink[String] with java.io.Serializable]) = {
    /**
     * The ascendingSort variable stores the sorting order and switches to the other value after a
     * sorting has been done.
     */
    var ascendingSort = false

    // A new Link is being created with the sorting mechanism inside the onClick method 
    val msiAjaxLink = new MSIndicatingAjaxLink[String](id) with java.io.Serializable {
      def onClick(target: AjaxRequestTarget) {

        tempLiBuf.clear(); tempLiBuf.appendAll(masterList); masterList.clear()

        var sortingAlg = this.getId() match {

          case ("grpBkzLnk") if ascendingSort => (a1: STMPanelEntity, a2: STMPanelEntity) => if (a1.storeid < a2.storeid) true else false
          case ("grpBkzLnk") => (a1: STMPanelEntity, a2: STMPanelEntity) => if (a1.storeid > a2.storeid) true else false

          case ("grpStoreDescLnk") if ascendingSort => (a1: STMPanelEntity, a2: STMPanelEntity) => if (a1.store_desc < a2.store_desc) true else false
          case ("grpStoreDescLnk") => (a1: STMPanelEntity, a2: STMPanelEntity) => if (a1.store_desc > a2.store_desc) true else false

          case ("storetourlink1") if ascendingSort => (a1: STMPanelEntity, a2: STMPanelEntity) => if (a1.storeTour1 < a2.storeTour1) true else false
          case ("storetourlink1") => (a1: STMPanelEntity, a2: STMPanelEntity) => if (a1.storeTour1 > a2.storeTour1) true else false

          case ("storetourlink2") if ascendingSort => (a1: STMPanelEntity, a2: STMPanelEntity) => if (a1.storeTour2 < a2.storeTour2) true else false
          case ("storetourlink2") => (a1: STMPanelEntity, a2: STMPanelEntity) => if (a1.storeTour2 > a2.storeTour2) true else false

          case ("storetourlink3") if ascendingSort => (a1: STMPanelEntity, a2: STMPanelEntity) => if (a1.storeTour3 < a2.storeTour3) true else false
          case ("storetourlink3") => (a1: STMPanelEntity, a2: STMPanelEntity) => if (a1.storeTour3 > a2.storeTour4) true else false

          case ("storetourlink4") if ascendingSort => (a1: STMPanelEntity, a2: STMPanelEntity) => if (a1.storeTour4 < a2.storeTour4) true else false
          case ("storetourlink4") => (a1: STMPanelEntity, a2: STMPanelEntity) => if (a1.storeTour4 > a2.storeTour4) true else false

        } //end of match

        /**switch sorting order so that next time sorting will be done the other way round */
        ascendingSort = !ascendingSort
        masterList.appendAll(tempLiBuf.sortWith(sortingAlg))

        /** tell the AJAX request target to render the container anew */
        target.add(mainwmc)
        target.appendJavaScript("$('input[tabindex=1]').select();")
      } //end of onClick

    } //end of MSIndicatingAjaxLink
    msiAjaxLink.setOutputMarkupId(true)
    linkMap += (id -> msiAjaxLink)
    msiAjaxLink
  } //end of createIndicatingAjaxLink

  var ldv = new ListDataProvider[STMPanelEntity](x)

  var stListDataView = new DataView[STMPanelEntity]("storeList", ldv) {
    val serialVersionUID = 1L

    @Override
    def populateItem(item: Item[STMPanelEntity]) {

      /**Reassign the page size, if user changes the page size */
      var isPageChanged = false
      var itemsPerPage = getItemsPerPage
      if (pageSize != itemsPerPage) {
        isPageChanged = true
        pageSize = itemsPerPage.toInt
      } //end of page size change check.

      /** To capture the selected row/object in the data view */
      item.add(new AjaxEventBehavior("onclick") {
        def onEvent(target: AjaxRequestTarget) {
          selectedRow = item.getModelObject()
          target.add(mainPage.btnPanel.artWmc)

        }
      })

      /**
       * This WebMarkupContainer will hold a master record and all of the detail records
       * this is necessary if one needs to do something which shall effect a master record
       * and all its detail records e.g. even/odd colorscheme
       */

      val wmc = new RowWMC("wmc", item, () => {
        val absoluteIndex = masterList.indexOf(selectedRow)
        val relIndex = absoluteIndex % (getItemsPerPage())
        relIndex.toInt
      })
      wmc.setOutputMarkupId(true)
      item add wmc

      val stEnty = item.getModelObject()

      wmc add (MSLabel("grpBkz", VarModel(stEnty.storeid.toString())) { MSCompSettings(linkMap.get("grpBkzLnk").get.isVisible) })

      wmc add (new MSLabel("grpStoreDesc", VarModel(stEnty.store_desc)).setVisible(linkMap.get("grpStoreDescLnk").get.isVisible))

     // if (mainPage.selFLEnty.validFrom.equals(mainPage.today) || mainPage.selFLEnty.validFrom.before(mainPage.today)) isEditEnable = false
      

        MSAjaxCheckBox("Stcheck1", VarModel(stEnty.storeTour1, stEnty.storeTour1_=), (target: AjaxRequestTarget) => { 
          def unTick() = stEnty.storeTour1_=(!stEnty.storeTour1)
          if(stEnty.isQty1Avaialble == true && stEnty.storeTour1 == false ){     
            showMsgPanel(target,modals,stEnty, unTick)       
          }else {
            if(stEnty.id != 0 )stEnty.changeType = StateChangeType.UPDATE
            else stEnty.changeType = StateChangeType.ADD
            mainPage.buttonPanel.setSaveButtonStatus(true, target)
          }
      }, wmc)(((MSCompSettings(() => true, () => isEditEnable)))).setVisible(linkMap.get("storetourlink1").get.isVisible)

      MSAjaxCheckBox("Stcheck2", VarModel(stEnty.storeTour2, stEnty.storeTour2_=), (target: AjaxRequestTarget) => {
        def unTick() = stEnty.storeTour2_=(!stEnty.storeTour2)
        if(stEnty.isQty2Available == true && stEnty.storeTour2 == false ){     
            showMsgPanel(target,modals,stEnty, unTick)       
          }else {
            if(stEnty.id != 0 )stEnty.changeType = StateChangeType.UPDATE
            else stEnty.changeType = StateChangeType.ADD
            mainPage.buttonPanel.setSaveButtonStatus(true, target)
          }
      }, wmc)(((MSCompSettings(() => true, () => isEditEnable)))).setVisible(linkMap.get("storetourlink2").get.isVisible)

      MSAjaxCheckBox("Stcheck3", VarModel(stEnty.storeTour3, stEnty.storeTour3_=), (target: AjaxRequestTarget) => {
        def unTick() = stEnty.storeTour3_=(!stEnty.storeTour3)
        if(stEnty.isQty3Available == true && stEnty.storeTour3 == false ){     
            showMsgPanel(target,modals,stEnty, unTick)       
          }else {
            if(stEnty.id != 0 )stEnty.changeType = StateChangeType.UPDATE
            else stEnty.changeType = StateChangeType.ADD
            mainPage.buttonPanel.setSaveButtonStatus(true, target)
          }  }, wmc)(((MSCompSettings(() => true, () => isEditEnable)))).setVisible(linkMap.get("storetourlink3").get.isVisible)

      MSAjaxCheckBox("Stcheck4", VarModel(stEnty.storeTour4, stEnty.storeTour4_=), (target: AjaxRequestTarget) => {
        def unTick() = stEnty.storeTour4_=(!stEnty.storeTour4)
        if(stEnty.isQty4Available == true && stEnty.storeTour4 == false ){     
            showMsgPanel(target,modals,stEnty, unTick)       
          }else {
            if(stEnty.id != 0 )stEnty.changeType = StateChangeType.UPDATE
            else stEnty.changeType = StateChangeType.ADD
            mainPage.buttonPanel.setSaveButtonStatus(true, target)
          }
      }, wmc)(((MSCompSettings(() => true, () => isEditEnable)))).setVisible(linkMap.get("storetourlink4").get.isVisible)

      item add wmc
      item.setOutputMarkupId(true)

    } //end of populateItem
  } //end of art list DataView object

  //end of createDataView  
  mainwmc.add(stListDataView)
  
/**
   * Open the model window for fixed Delivery
   */
  def showMsgPanel(target: AjaxRequestTarget, modal: MSModalWindow,stEnty:STMPanelEntity, f: () => Unit) {
    try {
      checkDiable = false
      val modalpanel = new STMMsgPanel(modal.getContentId, modal,stEnty,this,mainPage, f)
      modal.setInitialWidth(400)
      modal.setInitialHeight(200)
      modal.setMinimalHeight(250)
      modal.setMinimalWidth(400)
      modal.setContent(modalpanel)
      modal.setTitle("confirmation Info:")
      modal.setWindowClosedCallback(new ModalWindow.WindowClosedCallback() {
        def onClose(target: AjaxRequestTarget) = {
         if(checkDiable != true ){
          closeOnSave(f,target) }
        }
      })
      modal.setAutoSize(true)
      modal.show(target)
    } catch {
      case e: Exception => log.error("failed to storeDelDayModal", e)
    }
  }
  
def closeOnSave(f:()=>Unit,target: AjaxRequestTarget ){
  f()
  target.add(mainwmc)

}

  /*UFM-524 Usability - Ease up screen handling by saving number of lines user-screen individual*/
  val userPreferedRows = mainPage.rootSession.getUserPreferedRowsInDB(this.getClass.getSimpleName)
  if (userPreferedRows != 0) pageSize = userPreferedRows
  stListDataView.setItemsPerPage(pageSize)

  mainwmc.add(new TableClickSelectionBehavior("#pageList"))
  mainwmc.add(new TableHighlightBehavior("#pageList"))

  var pager = new MSPagingNavigatorWithSizeControl("pager", stListDataView, linkMap.values.toList, false,
    (c: AjaxLink[String] with java.io.Serializable) => c.asInstanceOf[MSIndicatingAjaxLink[String]].getMarkup().get(2).asInstanceOf[ComponentTag].getAttribute("key"),
    (c: AjaxLink[String]) => c.isVisible,
    (c: AjaxLink[String], s: Boolean) => {
      /* When the user changes his preferences in the column selector then capture his preferences and store in map.  
       To re render the screen with same columns when user launches the screen next time. */
      //     ms.rootSession.captureAndSetUserPreferenceinMap(c,s,this)
      c.setVisible(s)
    }, this.getClass.getSimpleName) {

    override protected def onAjaxEvent(target: AjaxRequestTarget): Unit = {
      super.onAjaxEvent(target)
      //            mainwmc.add(stListDataView)
      doInitialize
      target add mainwmc
      // First record in the current page is treated as selected parent this is necessary to jump to first Row after changing to a new page
      target.appendJavaScript("$('input[tabindex=1]').select();")
    } //end of onAjaxEvent 
  } //end of artListPager
  pager.colSelectLnk.setVisible(false)
  mainwmc.add(pager)

  def doInitialize = {
    (masterList.size > 0) match {
      case true => selectedRow = masterList.head
      case _    => /* Nothing to do */
    }

  }

}