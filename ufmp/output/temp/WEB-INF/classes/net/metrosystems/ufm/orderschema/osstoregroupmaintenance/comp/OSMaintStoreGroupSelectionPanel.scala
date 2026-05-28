
package net.metrosystems.ufm.orderschema.osstoregroupmaintenance.comp

import java.lang.Override
import scala.annotation.serializable
import scala.collection.JavaConversions.bufferAsJavaList
import scala.collection.mutable.{ ListBuffer, ListMap }
import org.apache.wicket.AttributeModifier
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.markup.html.panel.Panel
import org.apache.wicket.markup.repeater.Item
import org.apache.wicket.markup.repeater.data.{ DataView, ListDataProvider }
import org.apache.wicket.model.Model
import net.metrosystems.base.util.StateChangeType
import net.metrosystems.base.web.behavior.{ TableClickSelectionBehavior, TableHighlightBehavior, setTabFocusOnLoad }
import net.metrosystems.base.web.component.checkbox.MSAjaxCheckBox
import net.metrosystems.base.web.component.label.MSLabel
import net.metrosystems.base.web.component.link.MSIndicatingAjaxLink
import net.metrosystems.base.web.component.util.MSCompSettings
import net.metrosystems.base.web.component.wmc.RowWMC
import net.metrosystems.base.web.model.VarModel
import net.metrosystems.ufm.orderschema.entity.OSStoreEntity
import net.metrosystems.ufm.orderschema.osstoregroupmaintenance.OSStoreScreenMaintenance
import org.apache.wicket.ajax.markup.html.AjaxLink
import org.apache.wicket.ajax.AbstractDefaultAjaxBehavior
import org.apache.wicket.Component
import org.apache.wicket.markup.head.IHeaderResponse
import org.apache.wicket.behavior.AttributeAppender
import org.apache.wicket.markup.head.OnLoadHeaderItem
import net.metrosystems.base.web.component.util.MSAjaxSettings
import net.metrosystems.base.web.behavior.BlockingAjaxCallListener

class OSMaintStoreGroupSelectionPanel(id: String, var masterList: List[OSStoreEntity], mainPage: OSStoreScreenMaintenance) extends Panel(id) {

  // holding the selected row for calling Detail
  var selectedRow: OSStoreEntity = null
  var _masterList: ListBuffer[OSStoreEntity] = new ListBuffer()
  val sts4Disable:ListBuffer[Int] = new ListBuffer()

  //  _masterList.++=:()
  var vm_outer = new ListBuffer[ListBuffer[OSStoreEntity]]

  // creation Form
  val osMaintGroupStoreSelPanelForm = new Form("osMaintGroupStoreSelPanelForm")
  this add (osMaintGroupStoreSelPanelForm)
  osMaintGroupStoreSelPanelForm.setOutputMarkupId(true)

  // create Main-WebMarkupContainer
  val mainwmc = new WebMarkupContainer("maingroupwmc")
  mainwmc.setOutputMarkupId(true)
  osMaintGroupStoreSelPanelForm.add(mainwmc)

  /* The ascendingSort variable stores the sorting order and switches to the other value after a 
      sorting has been done. */
  var ascendingSort = true

  // Sorting Header Information
  def createIndicatingAjaxLink(id: String, linkMap: ListMap[String, AjaxLink[String] with java.io.Serializable]) = {
    /* A new Link is being created with the sorting mechanism inside the onClick method */
    val msiAjaxLink = new MSIndicatingAjaxLink[String](id) with java.io.Serializable {
      def onClick(target: AjaxRequestTarget) {

        var sortingAlg = this.getId() match {
          case ("SelectLink") if ascendingSort => (a1: OSStoreEntity, a2: OSStoreEntity) => a1.isSelected.compareTo(a2.isSelected) < 0
          case ("SelectLink") => (a1: OSStoreEntity, a2: OSStoreEntity) => a1.isSelected.compareTo(a2.isSelected) > 0

          case ("grpBkzLnk") if ascendingSort => (a1: OSStoreEntity, a2: OSStoreEntity) => {
            (a1.bkz.asInstanceOf[Option[Int]].getOrElse(0) < a2.bkz.asInstanceOf[Option[Int]].getOrElse(0))
          }
          case ("grpBkzLnk") => (a1: OSStoreEntity, a2: OSStoreEntity) => {
            (a1.bkz.asInstanceOf[Option[Int]].getOrElse(0) > a2.bkz.asInstanceOf[Option[Int]].getOrElse(0))
          }

          case ("grpStoreDescLnk") if ascendingSort => (a1: OSStoreEntity, a2: OSStoreEntity) => if (a1.bkz_desc < a2.bkz_desc) true else false
          case ("grpStoreDescLnk") => (a1: OSStoreEntity, a2: OSStoreEntity) => if (a1.bkz_desc > a2.bkz_desc) true else false
        } //end of match

        /* switch sorting order so that next time sorting will be done the other way round */
        ascendingSort = !ascendingSort
        updateLDVList(ListBuffer() ++ masterList.sortWith(sortingAlg), sts4Disable)

        /* tell the AJAX request target to render the container anew */
        target.add(mainwmc)
        target.appendJavaScript("$('input[tabindex=1]').select();")

      } //end of onClick
    } //end of MSIndicatingAjaxLink

    msiAjaxLink.setOutputMarkupId(true)
    linkMap += (id -> msiAjaxLink)
    msiAjaxLink
  } //end of createIndicatingAjaxLink

  /**
   * List of Lists created with grouped Function
   */

  // Variable has to be declared here because itemOuter doesn? know isAllSelected
  var isAllSelected = false

  val createDataView: DataView[ListBuffer[OSStoreEntity]] = {

    // contains grouped List Information 
    updateLDVList(ListBuffer() ++ masterList.sortWith((a, b) => (a.bkz.asInstanceOf[Option[Int]].get < b.bkz.asInstanceOf[Option[Int]].get)), sts4Disable)

    // ListDataProvider for InnerDataViewe (Details attached)
    var outerldv = new ListDataProvider[ListBuffer[OSStoreEntity]](vm_outer)
    var listOfListsDataView = new DataView[ListBuffer[OSStoreEntity]]("osGroupList", outerldv) {

      val serialVersionUID = 1L
      add(new setTabFocusOnLoad())

      @Override
      def populateItem(itemOuter: Item[ListBuffer[OSStoreEntity]]) {
        var itemColumnPanel = itemOuter.getModelObject()

        // create Header Information
        var linkMap = ListMap[String, AjaxLink[String] with java.io.Serializable]()

        // make Header column sortable
        MSAjaxCheckBox("SelectLink", VarModel(isAllSelected, (bool: Boolean) => {
          isAllSelected_=(bool)
          //_masterList.filter(_._isSelected != isAllSelected). 
          _masterList.filter(stEnty => { !sts4Disable.contains(stEnty.hier_lfd.getOrElse(-2)) &&  stEnty._isSelected != isAllSelected }).
            foreach(row => {
              if (isAllSelected) {
                row.isSelected_=(isAllSelected)
                row.setChangeType(StateChangeType.ADD)
              } else {
                row.isSelected_=(isAllSelected)
                row.setChangeType(StateChangeType.DELETE)
              }
              mainPage.buttonPanel.enableStatus = true
            })
        }),
          (target: AjaxRequestTarget) => {
            target add mainPage.buttonPanel
            target.add(mainwmc)
          },
          itemOuter)

        itemOuter add createIndicatingAjaxLink("grpBkzLnk", linkMap)
        itemOuter add createIndicatingAjaxLink("grpStoreDescLnk", linkMap)
        itemOuter.setOutputMarkupId(true)

        var innerldv = new ListDataProvider[OSStoreEntity](itemColumnPanel)
        var DetailDataView = new DataView[OSStoreEntity]("osGroupListDetail", innerldv) {

          @Override
          def populateItem(item: Item[OSStoreEntity]) {
            val wmc = new RowWMC("wmc", item, () => {
              val absoluteIndex = _masterList.indexOf(selectedRow)
              val relIndex = absoluteIndex % (getItemsPerPage())
              relIndex.toInt
            })
            wmc.setOutputMarkupId(true)

            val osGroupStoreSelEntity = item.getModelObject()

            // UGLY WORKAROUND - DO NOT USE !!
            //        Correct is following, but jquery click() does not update model -so 
            //        I implement a fake model and do the model update manually IN wicket 6 just call in jquery click the glocal function ...
            //        correct:MSAjaxCheckBox = MSAjaxCheckBox("Select", VarModel(osGroupStoreSelEntity.isSelected, osGroupStoreSelEntity.isSelected_=),
            
            var fakebol = osGroupStoreSelEntity.isSelected
            var up = (g: java.lang.Boolean) => {}
            val vm = VarModel(fakebol, up)
            val selectCheckBox = MSAjaxCheckBox("Select", vm,
              (target: AjaxRequestTarget) => {
                // DO NOT DO . UGLY Workaround
                osGroupStoreSelEntity.isSelected_=(!osGroupStoreSelEntity.isSelected)
                // DO NOT DO . UGLY Workaround
                fakebol = (osGroupStoreSelEntity.isSelected)

                if (osGroupStoreSelEntity._isSelected) {
                  osGroupStoreSelEntity.setChangeType(StateChangeType.ADD)
                } else {
                  osGroupStoreSelEntity.setChangeType(StateChangeType.DELETE)
                }
                
                //after adding the component back, the selection is gone.
                //this is do reselect the rows.
                wmc.evenOddModel.setObject(wmc.evenOddModel.getObject().replaceAll("selected", "") + " selected ")
                
                // clean up FeedbackPanel
                target.add(mainPage.feedbackPanel)
                target.add(wmc)
                mainPage.buttonPanel.setBtnEnabled(true, target)
              }) (MSAjaxSettings(BlockingAjaxCallListener(), MSCompSettings(() => true, () => !sts4Disable.contains(osGroupStoreSelEntity.hier_lfd.getOrElse(-2)))))
            selectCheckBox.add(new AttributeAppender("onclick", "this.parentNode.parentNode.click();"))
            wmc.add(selectCheckBox);
                          
            wmc add (MSLabel("grpBkz", VarModel(osGroupStoreSelEntity.bkz.get)) {
              MSCompSettings(linkMap.get("grpBkzLnk").get.isVisible)
            })
            wmc add (MSLabel("grpStoreDesc", VarModel(osGroupStoreSelEntity.bkz_desc)) {
              MSCompSettings(linkMap.get("grpStoreDescLnk").get.isVisible)
            })
            
            wmc.add(new AttributeAppender("onmouseenter", """$(this).addClass("highlight");"""))
            wmc.add(new AttributeAppender("onmouseleave", """$(this).removeClass("highlight");"""))
            wmc.add(new AttributeAppender("onclick", "selectRow(this);"))

            item add wmc
            item.setOutputMarkupId(true)

          }
          
          
        }
        DetailDataView
        DetailDataView.setOutputMarkupId(true)
        itemOuter add DetailDataView

        /* automatic expand of Screen if Panels need more Space than the default width of Screen */
        var width = 0.0
        var offSet = 32
        val vmEle = VarModel(vm_outer)
          width = (offSet + (vmEle.getObject().size() * offSet))
        mainwmc.add(new AttributeModifier("style", new Model("width:" + width.toString() + "em;")))
      }
    } //listOfListsDataView
    listOfListsDataView.setOutputMarkupId(true)
    listOfListsDataView
  }
  mainwmc add (createDataView)

  def updateLDVList(newList: ListBuffer[OSStoreEntity], sts4Disable:ListBuffer[Int]) {
    _masterList.clear()
    _masterList ++= newList
    vm_outer.clear()
    vm_outer ++= newList.grouped(mainPage.groupStoresforColumn)
    isAllSelected = false

    this.sts4Disable.clear()
    this.sts4Disable ++= sts4Disable
}
}