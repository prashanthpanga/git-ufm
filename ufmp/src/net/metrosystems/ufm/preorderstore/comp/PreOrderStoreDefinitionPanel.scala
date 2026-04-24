package net.metrosystems.ufm.preorderstore.comp

import scala.collection.JavaConversions.bufferAsJavaList
import scala.collection.mutable.ListBuffer
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.markup.html.panel.Panel
import org.apache.wicket.markup.repeater.Item
import org.apache.wicket.markup.repeater.data.DataView
import org.apache.wicket.markup.repeater.data.ListDataProvider
import net.metrosystems.base.web.component.label.MSLabel
import net.metrosystems.base.web.component.textfield.MSRichGenTextField
import net.metrosystems.base.web.component.wmc.RowWMC
import net.metrosystems.base.web.model.VarModel
import net.metrosystems.ufm.preorderstore.PreOrderStoreScreen
import net.metrosystems.ufm.preorderstore.entity.PreOrderStoreDefinitionEntity
import java.util.Date
import net.metrosystems.base.web.session.RootSession
import net.metrosystems.base.web.behavior.TableHighlightBehavior
import net.metrosystems.base.web.component.link.MSAjaxLink
import org.apache.wicket.ajax.AjaxRequestTarget
import net.metrosystems.base.web.component.link.MSIndicatingAjaxLink
import scala.collection.mutable.LinkedHashMap
import net.metrosystems.base.web.behavior.TableClickSelectionBehavior
import net.metrosystems.base.web.component.MSPreOrderPageNavigatorWithSizeControl
import org.apache.wicket.ajax.markup.html.AjaxLink
import org.apache.wicket.markup.ComponentTag
import net.metrosystems.base.web.component.MSPagingNavigatorWithSizeControl
import org.apache.wicket.AttributeModifier
import net.metrosystems.base.util.DateUtil
import net.metrosystems.base.web.RootAppConstants

class PreOrderStoreDefinitionPanel(id: String, definitionList: ListBuffer[PreOrderStoreDefinitionEntity], mainScreen: PreOrderStoreScreen) extends Panel(id) {

  val session = getSession().asInstanceOf[RootSession]

  var pageSize = 10
  var tabindex = 0
  val form = new Form("form")
  form.setOutputMarkupId(true)
  form.setOutputMarkupPlaceholderTag(true)
  add(form)
  
  val masterList = ListBuffer[PreOrderStoreDefinitionEntity]()
  var tempList = ListBuffer[PreOrderStoreDefinitionEntity]()
  
  masterList.++=(definitionList)

  val mainwmc = new WebMarkupContainer("wmc")
  mainwmc.setOutputMarkupId(true)
  form.add(mainwmc)

  var linkMap = LinkedHashMap[String, MSIndicatingAjaxLink[String] with java.io.Serializable]()

  mainwmc add createIndicatingAjaxLink("salesPeriodFromLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("salesPeriodToLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("cwLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("capturePeriodFromLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("capturePeriodToLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("cotLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("descriptionLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("periodIdLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("statusLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("commentLnk", linkMap)

  def createIndicatingAjaxLink(id: String, linkMap: LinkedHashMap[String, MSIndicatingAjaxLink[String] with java.io.Serializable]) = {
    var ascendingSort = true
    val msiAjaxLink = new MSIndicatingAjaxLink[String](id) with java.io.Serializable {
      def onClick(target: AjaxRequestTarget) {
        /** Clear and append the existing mainPage list to temp list*/
        tempList.clear(); tempList.appendAll(masterList); masterList.clear()

        /** Sorting shall be done for any of the other columns First clear the current list*/
        var sortingAlg = this.getId() match {

          case ("salesPeriodFromLnk") if ascendingSort => (a1: PreOrderStoreDefinitionEntity, a2: PreOrderStoreDefinitionEntity) => if (a1.salesPeriodFrom.before(a2.salesPeriodFrom)) true else false
          case ("salesPeriodFromLnk") => (a1: PreOrderStoreDefinitionEntity, a2: PreOrderStoreDefinitionEntity) => if (a1.salesPeriodFrom.after(a2.salesPeriodFrom)) true else false

          case ("salesPeriodToLnk") if ascendingSort => (a1: PreOrderStoreDefinitionEntity, a2: PreOrderStoreDefinitionEntity) => if (a1.salesPeriodTo.before(a2.salesPeriodTo)) true else false
          case ("salesPeriodToLnk") => (a1: PreOrderStoreDefinitionEntity, a2: PreOrderStoreDefinitionEntity) => if (a1.salesPeriodTo.after(a2.salesPeriodTo)) true else false

          case ("cwLnk") if ascendingSort => (a1: PreOrderStoreDefinitionEntity, a2: PreOrderStoreDefinitionEntity) => if (a1.currentWeek < a2.currentWeek) true else false
          case ("cwLnk") => (a1: PreOrderStoreDefinitionEntity, a2: PreOrderStoreDefinitionEntity) => if (a1.currentWeek > a2.currentWeek) true else false

          case ("capturePeriodFromLnk") if ascendingSort => (a1: PreOrderStoreDefinitionEntity, a2: PreOrderStoreDefinitionEntity) => if (a1.capturePeriodFrom.before(a2.capturePeriodFrom)) true else false
          case ("capturePeriodFromLnk") => (a1: PreOrderStoreDefinitionEntity, a2: PreOrderStoreDefinitionEntity) => if (a1.capturePeriodFrom.after(a2.capturePeriodFrom)) true else false

          case ("capturePeriodToLnk") if ascendingSort => (a1: PreOrderStoreDefinitionEntity, a2: PreOrderStoreDefinitionEntity) => if (a1.capturePeriodTo.before(a2.capturePeriodTo)) true else false
          case ("capturePeriodToLnk") => (a1: PreOrderStoreDefinitionEntity, a2: PreOrderStoreDefinitionEntity) => if (a1.capturePeriodTo.after(a2.capturePeriodTo)) true else false

          case ("cotLnk") if ascendingSort => (a1: PreOrderStoreDefinitionEntity, a2: PreOrderStoreDefinitionEntity) => if (a1.cot < a2.cot) true else false
          case ("cotLnk") => (a1: PreOrderStoreDefinitionEntity, a2: PreOrderStoreDefinitionEntity) => if (a1.cot > a2.cot) true else false

          case ("descriptionLnk") if ascendingSort => (a1: PreOrderStoreDefinitionEntity, a2: PreOrderStoreDefinitionEntity) => if (a1.description < a2.description) true else false
          case ("descriptionLnk") => (a1: PreOrderStoreDefinitionEntity, a2: PreOrderStoreDefinitionEntity) => if (a1.description > a2.description) true else false

          case ("periodIdLnk") if ascendingSort => (a1: PreOrderStoreDefinitionEntity, a2: PreOrderStoreDefinitionEntity) => if (a1.periodId < a2.periodId) true else false
          case ("periodIdLnk") => (a1: PreOrderStoreDefinitionEntity, a2: PreOrderStoreDefinitionEntity) => if (a1.periodId > a2.periodId) true else false

          case ("statusLnk") if ascendingSort => (a1: PreOrderStoreDefinitionEntity, a2: PreOrderStoreDefinitionEntity) => if (a1.getStatus < a2.getStatus) true else false
          case ("statusLnk") => (a1: PreOrderStoreDefinitionEntity, a2: PreOrderStoreDefinitionEntity) => if (a1.getStatus > a2.getStatus) true else false

          case _ => (a1: PreOrderStoreDefinitionEntity, a2: PreOrderStoreDefinitionEntity) => true
        } // end of match case
        //switch sorting order so that next time sorting will be done the other way round 
        ascendingSort = !ascendingSort
        masterList.appendAll(tempList.sortWith(sortingAlg))

        // tell the AJAX request target to render the container anew 
        target.add(mainwmc)
      }
    }
    msiAjaxLink.setOutputMarkupId(true)
    linkMap += (id -> msiAjaxLink)
    msiAjaxLink
  }

  val ldv = new ListDataProvider[PreOrderStoreDefinitionEntity](masterList)

  val defDataView = new DataView[PreOrderStoreDefinitionEntity]("storeList", ldv) {
    val serialVersionUID = 1L
    @Override
    def populateItem(item: Item[PreOrderStoreDefinitionEntity]) {

      var isPageChanged = false
      var itemsPerPage = getItemsPerPage
      if (pageSize != itemsPerPage) {
        isPageChanged = true
        pageSize = itemsPerPage.toInt
      } //end of page size change check.

      val rowWmc = new RowWMC("wmc2", item)
      rowWmc.setOutputMarkupId(true)
      val definitionEnty = item.getModelObject()
      rowWmc.setMarkupId(definitionEnty.periodId.toString())

      rowWmc add (new MSLabel("salesPeriodFrom", VarModel(getDateFormat(definitionEnty.salesPeriodFrom))).setVisible(linkMap.get("salesPeriodFromLnk").get.isVisible))

      rowWmc add (new MSLabel("salesPeriodTo", VarModel(getDateFormat(definitionEnty.salesPeriodTo))).setVisible(linkMap.get("salesPeriodToLnk").get.isVisible))

      rowWmc add (new MSLabel("number", VarModel(definitionEnty.currentWeek)).setVisible(linkMap.get("cwLnk").get.isVisible))

      rowWmc add (new MSLabel("capturePeriodFrom", VarModel(getDateFormat(definitionEnty.capturePeriodFrom))) setVisible (linkMap.get("capturePeriodFromLnk").get.isVisible))

      rowWmc add (new MSLabel("capturePeriodTo", VarModel(getDateFormat(definitionEnty.capturePeriodTo))).setVisible(linkMap.get("capturePeriodToLnk").get.isVisible))

      rowWmc add (new MSLabel("cot", VarModel(definitionEnty.cot)).setVisible(linkMap.get("cotLnk").get.isVisible))

      rowWmc add (new MSLabel("description", VarModel(definitionEnty.description)).setVisible(linkMap.get("descriptionLnk").get.isVisible))

      rowWmc.add(MSAjaxLink("callArtPanelLink",
        (target: AjaxRequestTarget) => {
          mainScreen.isDefBlockVisible = false
          mainScreen.isArtBlcokVisible = true
          mainScreen.isSelectedDef = item.getModelObject
          mainScreen.selectedDefTabIndex = definitionEnty.periodId
          mainScreen.img.setVisible(false)
          if(mainScreen.storeArtPanel == null) mainScreen.getStoreArtPanel
          val storeArtPnl = mainScreen.artWmc.get("artpanel").asInstanceOf[PreOrderStoreArtPanel]
          storeArtPnl.isArtOrderable = mainScreen.isSelectedDef.getDefArticlesOrerable
          storeArtPnl.defList.clear()
          storeArtPnl.defList.++=(ListBuffer(mainScreen.isSelectedDef))
          storeArtPnl.sortingEntites(mainScreen.isSelectedDef.artList)
          target.add(mainScreen.artWmc)
          target.add(mainScreen.showDataWmc)
          target.add(mainScreen.buttonPanel.mainWmc)
          target.add(mainScreen.buttonPanel.artWmc)
        }).add(new MSLabel("id", VarModel(definitionEnty.periodId)).setVisible(linkMap.get("periodIdLnk").get.isVisible)))

      rowWmc add (new MSLabel("store", VarModel(definitionEnty.getStatus)).setVisible(linkMap.get("statusLnk").get.isVisible))
      rowWmc add (new MSLabel("comment", VarModel(mainScreen.getStatusComment(definitionEnty))).setVisible(linkMap.get("commentLnk").get.isVisible))


      item add rowWmc
    }
  }
  /*UFM-524 Usability - Ease up screen handling by saving number of lines user-screen individual*/
  val userPreferedRows=mainScreen.rootSession.getUserPreferedRowsInDB(this.getClass.getSimpleName)
  if(userPreferedRows!=0)pageSize=userPreferedRows
  defDataView.setItemsPerPage(pageSize)
  mainwmc.add(defDataView)
  mainwmc.add(new TableClickSelectionBehavior("#storeDef"))
  mainwmc.add(new TableHighlightBehavior("#storeDef"))

  var artListPager = new MSPagingNavigatorWithSizeControl("pager", defDataView, linkMap.values.toList, false,
    (c: AjaxLink[String] with java.io.Serializable) => c.asInstanceOf[MSIndicatingAjaxLink[String]].getMarkup().get(2).asInstanceOf[ComponentTag].getAttribute("key"),
    (c: AjaxLink[String]) => c.isVisible,
    (c: AjaxLink[String], s: Boolean) =>
      {
        /* When the user changes his preferences in the column selector then capture his preferences and store in map.  
     To re render the screen with same columns when user launches the screen next time.  */
        mainScreen.rootSession.captureAndSetUserPreferenceinMap(c, s, this)
        c.setVisible(s)
      },this.getClass.getSimpleName) {
    override protected def onAjaxEvent(target: AjaxRequestTarget): Unit = {
      mainScreen.removeMsg(target)
      super.onAjaxEvent(target)
      mainwmc.add(defDataView)
      target add form
    } //end of onAjaxEvent 
  } //end of artListPager

  mainwmc.add(artListPager)

  def getDateFormat(date: Date): String = date match {
    case null => ""
    case _    => session.dateFormat.format(date)
  }

  mainwmc.add(defDataView)
  mainwmc.add(new TableHighlightBehavior("#pageList"))

}
