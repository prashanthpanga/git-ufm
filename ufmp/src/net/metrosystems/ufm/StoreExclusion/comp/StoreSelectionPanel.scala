package net.metrosystems.ufm.StoreExclusion.comp

import scala.collection.mutable.LinkedHashMap
import scala.collection.mutable.ListBuffer
import scala.collection.JavaConverters._
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.ajax.markup.html.AjaxLink
import org.apache.wicket.markup.ComponentTag
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.markup.html.panel.Panel
import org.apache.wicket.markup.repeater.Item
import org.apache.wicket.markup.repeater.data.DataView
import org.apache.wicket.markup.repeater.data.ListDataProvider
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.behavior.TableClickSelectionBehavior
import net.metrosystems.base.web.behavior.TableHighlightBehavior
import net.metrosystems.base.web.component.MSPagingNavigatorWithSizeControl
import net.metrosystems.base.web.component.checkbox.MSCheckBox
import net.metrosystems.base.web.component.label.MSLabel
import net.metrosystems.base.web.component.link.MSIndicatingAjaxLink
import net.metrosystems.base.web.component.util.MSCompSettings
import net.metrosystems.base.web.component.wmc.RowWMC
import net.metrosystems.base.web.model.VarModel
import net.metrosystems.ufm.StoreExclusion.StoreExclusionScreen
import net.metrosystems.ufm.StoreExclusion.entity.StoreMaintEntity
import org.apache.wicket.ajax.AjaxEventBehavior
import net.metrosystems.base.web.component.checkbox.MSAjaxCheckBox
import org.apache.wicket.behavior.AttributeAppender
import net.metrosystems.base.util.StateChangeType

class StoreSelectionPanel(id: String, var artList: List[StoreMaintEntity], mainPage: StoreExclusionScreen) extends Panel(id) {

  val storeLsForm = new Form("storeLsForm")
  add(storeLsForm)
  storeLsForm.setOutputMarkupId(true)

  val mainwmc = new WebMarkupContainer("mainwmc")

  mainwmc.setOutputMarkupId(true)
  storeLsForm.add(mainwmc)

  var linkMap = LinkedHashMap[String, MSIndicatingAjaxLink[String] with java.io.Serializable]()

  var masterList = new ListBuffer[StoreMaintEntity]()
  var x: java.util.List[StoreMaintEntity] = (asJavaListConverter(masterList)).asJava

  var currArtListPage = 1
  /** Size of the page in page navigator for article list data view */
  var pageSize = 20

  var currArtIndex = -1
  var selectedRow: StoreMaintEntity = null
  
  sortingEntities
  doInitialize
  def sortingEntities() = {
    masterList.clear()
    masterList.++=:(artList.sortBy { e => e.bkz })
    /**sorting the articles based on quantity*/
  } //end of sortingEntities

  mainwmc add createIndicatingAjaxLink("grpBkzLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("grpStoreDescLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("isClosed", linkMap)
   mainwmc add createIndicatingAjaxLink("isClosedForStoreExport", linkMap)

  var tempLiBuf = ListBuffer[StoreMaintEntity]()

  def createIndicatingAjaxLink(id: String, linkMap: LinkedHashMap[String, MSIndicatingAjaxLink[String] with java.io.Serializable], addToMap: Boolean = true) = {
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

          case ("grpBkzLnk") if ascendingSort => (a1: StoreMaintEntity, a2: StoreMaintEntity) => {
            (a1.bkz.asInstanceOf[Option[Int]].getOrElse(0) < a2.bkz.asInstanceOf[Option[Int]].getOrElse(0))
          }
          case ("grpBkzLnk") => (a1: StoreMaintEntity, a2: StoreMaintEntity) => {
            (a1.bkz.asInstanceOf[Option[Int]].getOrElse(0) > a2.bkz.asInstanceOf[Option[Int]].getOrElse(0))
          }

          case ("grpStoreDescLnk") if ascendingSort => (a1: StoreMaintEntity, a2: StoreMaintEntity) => if (a1.bkz_desc < a2.bkz_desc) true else false
          case ("grpStoreDescLnk") => (a1: StoreMaintEntity, a2: StoreMaintEntity) => if (a1.bkz_desc > a2.bkz_desc) true else false

          case ("isClosed") if ascendingSort => (a1: StoreMaintEntity, a2: StoreMaintEntity) => if (a1.isClosed < a2.isClosed) true else false
          case ("isClosed") => (a1: StoreMaintEntity, a2: StoreMaintEntity) => if (a1.isClosed > a2.isClosed) true else false

          case ("isClosedForStoreExport") if ascendingSort => (a1: StoreMaintEntity, a2: StoreMaintEntity) => if (a1.isClosedForStoreExport < a2.isClosedForStoreExport) true else false
          case ("isClosedForStoreExport") => (a1: StoreMaintEntity, a2: StoreMaintEntity) => if (a1.isClosedForStoreExport > a2.isClosedForStoreExport) true else false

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
    if (addToMap) linkMap += (id -> msiAjaxLink) //you shouldn't be able to deselect these columns from being displayed
    msiAjaxLink
  } //end of createIndicatingAjaxLink

  var ldv = new ListDataProvider[StoreMaintEntity](x)

  var stListDataView = new DataView[StoreMaintEntity]("storeList", ldv) {
    val serialVersionUID = 1L

    @Override
    def populateItem(item: Item[StoreMaintEntity]) {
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
          target.add(mainPage.btnPanel.wmc)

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

      wmc add (MSLabel("grpBkz", VarModel(stEnty.bkz.get)) {
        MSCompSettings(linkMap.get("grpBkzLnk").get.isVisible)
      })
      wmc add (MSLabel("grpStoreDesc", VarModel(stEnty.bkz_desc)) {
        MSCompSettings(linkMap.get("grpStoreDescLnk").get.isVisible)
      })
      MSAjaxCheckBox("check", VarModel(stEnty.isClosed, stEnty.isClosed_=), (target: AjaxRequestTarget) => {
        //        MSCompSettings(linkMap.get("isClosed").get.isVisible)
         stEnty.changeType = StateChangeType.UPDATE 
        mainPage.buttonPanel.setBtnEnabled(true, target)
      }, wmc).setVisible(linkMap.get("isClosed").get.isVisible)
      
      MSAjaxCheckBox("storeExportClosed", VarModel(stEnty.isClosedForStoreExport, stEnty.isClosedForStoreExport_=), (target: AjaxRequestTarget) => {
        //        MSCompSettings(linkMap.get("isClosed").get.isVisible)
         stEnty.changeType = StateChangeType.UPDATE 
        mainPage.buttonPanel.setBtnEnabled(true, target)
      }, wmc).setVisible(linkMap.get("isClosedForStoreExport").get.isVisible)

      wmc.add(new AttributeAppender("onmouseenter", """$(this).addClass("highlight");"""))
      wmc.add(new AttributeAppender("onmouseleave", """$(this).removeClass("highlight");"""))
      wmc.add(new AttributeAppender("onclick", "selectRow(this);"))

      item add wmc
      item.setOutputMarkupId(true)

    } //end of populateItem
  } //end of art list DataView object
  /*UFM-524 Usability - Ease up screen handling by saving number of lines user-screen individual*/
  val userPreferedRows=mainPage.rootSession.getUserPreferedRowsInDB(this.getClass.getSimpleName)
  if(userPreferedRows!=0)pageSize=userPreferedRows
  stListDataView.setItemsPerPage(pageSize)

  //end of createDataView  
  mainwmc.add(stListDataView)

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
    },this.getClass.getSimpleName) {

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

  def onRefreshClick(target: AjaxRequestTarget) {
    mainPage.removeMsg(target)
    resetGroup(target)
  } //end of cancel click.

  def onSaveClick(target: AjaxRequestTarget) {
    log.debug("Button click is triggered in store maint class")

    var artListToSave = ListBuffer[StoreMaintEntity]()
    try {

      masterList.foreach(ele => {
        if (  ele.getChangeType.equals(StateChangeType.UPDATE)   )
          artListToSave.+=(ele)
      })

      var result = mainPage.storeGlue.insertOrUpdateStoreList(artListToSave)
      resetGroup(target)
      if (result == 1)
        mainPage.showInfoMsg("Save/Update store info is Successful", target)

    } catch {
      case e: Exception => {
        log.error("Save/Update store info is failed, reason:", e)
        mainPage.showErrorMsg("Save/Update store info is failed", target)
      }
    }
  } //end of save click  

  def resetGroup(target: AjaxRequestTarget): Unit = {
    try {

      val stLst = mainPage.storeGlue.loadAllStores
      /* Reload the values from the data base, and refresh the target
	   * by giving the main container */
      masterList.clear()
      masterList.++=(stLst.sortBy { e => e.bkz })

      if (masterList.size > 0) {
        doInitialize
        mainPage.btnPanel.setBtnEnabled(false, target)
        target.add(mainwmc)

        target.add(mainPage.btnPanel.wmc)

      }

    } catch {
      case e: Exception => {
        log.error("Reload stores failed, reason:", e)
        mainPage.showErrorMsg("reloadStores Failed" + ":" + e.getMessage(), target)
      }
    } //end of try
  } //end

  def doInitialize = {
    (masterList.size > 0) match {
      case true => selectedRow = masterList.head
      case _    => /* Nothing to do */
    }

  }

}