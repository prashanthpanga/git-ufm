package net.metrosystems.ufm.storegroup.comp

import scala.collection.JavaConversions.bufferAsJavaList
import scala.collection.mutable.{LinkedHashMap, ListBuffer}
import org.apache.wicket.ajax.{AjaxEventBehavior, AjaxRequestTarget}
import org.apache.wicket.ajax.markup.html.AjaxLink
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.markup.html.list.{ListItem, ListView}
import org.apache.wicket.markup.html.panel.Panel
import org.apache.wicket.markup.repeater.Item
import org.apache.wicket.markup.repeater.data.{DataView, ListDataProvider}
import net.metrosystems.base.web.behavior.setTabFocusOnLoad
import net.metrosystems.base.web.component.MSPagingNavigatorWithSizeControl
import net.metrosystems.base.web.component.label.MSLabel
import net.metrosystems.base.web.component.link.MSIndicatingAjaxLink
import net.metrosystems.base.web.component.radio.{MSAjaxRadioButton, MSAjaxRadioGroup}
import net.metrosystems.base.web.component.wmc.{RowWMC, MSWebMarkupContainer}
import net.metrosystems.base.web.model.VarModel
import net.metrosystems.ufm.storegroup.STGScreen
import net.metrosystems.ufm.storegroup.entity.{STGStoreEntity, StoreGroupEntity}
import net.metrosystems.base.util.UFMLogger.log
import org.apache.wicket.behavior.AttributeAppender
import net.metrosystems.base.web.component.checkbox.MSCheckBox
import net.metrosystems.base.web.component.util.MSCompSettings
import net.metrosystems.base.web.RootApp

class STGPanel(id: String, var artList: List[STGStoreEntity], ms: STGScreen) extends Panel(id) {

  var masterList = ListBuffer[STGStoreEntity]()
  masterList ++= artList
  /* Size of the page in page navigator for article list data view */
  var pageSize = 20
  var index = 1
  var tabIndex = 1

  /* This WebMarkupContainer is necessary to be able to hide and show the whole table inclusive the 
     caption of the table */
  val wmc = new WebMarkupContainer("wmc")
  wmc.setOutputMarkupId(true)
  wmc.setOutputMarkupPlaceholderTag(true)
  this.add(wmc)

  var linkMap = LinkedHashMap[String, AjaxLink[String] with java.io.Serializable]();

  val ajaxFunctSetButtonPanel = (target: AjaxRequestTarget) => {}
  var headEntity = ListBuffer[StoreGroupEntity]()
  setHeadEntity(masterList)
  def setHeadEntity(stList:ListBuffer[STGStoreEntity]) ={ headEntity.clear;headEntity.++=(stList.head.stGroupList.sortBy(_.groupName))}
  val storehrv = new ListView("storehrv", headEntity) {
    def populateItem(item: ListItem[StoreGroupEntity]) {
      val enty = item.getModelObject()
      item.add(new MSLabel("storeGroupName", VarModel(enty.groupName)))
      item.add( MSCheckBox("stgcheckbox", VarModel(enty.isChecked))(MSCompSettings(() => true, () => (enty.groupName != RootApp.vl.toString))).add(new AjaxEventBehavior("onChange") {
              def onEvent(target: AjaxRequestTarget): Unit = {
                enty.isChecked = !enty.isChecked
                if(headEntity.filter(_.isChecked).size > 0 ){ms.buttonPanel.setDelButtonStatus(true,target)}
                else{ ms.buttonPanel.setDelButtonStatus(false,target)}
              }}))
      
    }

  }
  storehrv.setOutputMarkupId(true)
  wmc add storehrv

  /* now the data rows */
  var storeList = createDataView(new ListDataProvider[STGStoreEntity](masterList), linkMap)
  /*UFM-524 Usability - Ease up screen handling by saving number of lines user-screen individual*/
  val userPreferedRows=ms.rootSession.getUserPreferedRowsInDB(this.getClass.getSimpleName)
  if(userPreferedRows!=0)pageSize=userPreferedRows
  storeList.setItemsPerPage(pageSize)
  wmc.add(storeList)

  def createDataView(ldp: ListDataProvider[STGStoreEntity], linkMap: LinkedHashMap[String, AjaxLink[String] with java.io.Serializable]): DataView[STGStoreEntity] = {
    var storeDataView = new DataView[STGStoreEntity]("storeList", ldp) {
      val serialVersionUID = 1L
      @Override
      def populateItem(item: Item[STGStoreEntity]) {

        /* This WebMarkupContainer will hold a master record and all of the detail records
         this is necessary if one needs to do something which shall effect a master record 
         and all its detail records e.g. even/odd color scheme */
        val wmc2 = new RowWMC("wmc2", item)
        wmc2.setOutputMarkupId(true)
        item add wmc2

        val stEnty = item.getModelObject()
        val noOfTxtBoxes = stEnty.stGroupList.size

        if (index == pageSize * noOfTxtBoxes + 1 || getItemsPerPage() != pageSize) index = 1
        pageSize = getItemsPerPage().toInt

        val storeRadioButtonGroup = MSAjaxRadioGroup("group", VarModel(stEnty.selectedSGId), { (target: AjaxRequestTarget) => {} }, wmc2);

        storeRadioButtonGroup.setRenderBodyOnly(false)
        storeRadioButtonGroup.setOutputMarkupId(true)

        val storerv = new ListView("storerv", stEnty.stGroupList.sortBy(_.groupName)) {
          def populateItem(item: ListItem[StoreGroupEntity]) {
            val enty = item.getModelObject()
            def sid = stEnty.selectedSGId == enty.groupId match { case true => stEnty.sid; case _ => "" }
            val sidLable = new MSLabel("sid", VarModel(sid))
            sidLable.setOutputMarkupId(true)
            item.add(sidLable)
            val storeRadioButton = MSAjaxRadioButton("radioBtn", VarModel(enty.groupId), ajaxFunctSetButtonPanel, storeRadioButtonGroup)

            storeRadioButton.add(new AjaxEventBehavior("onChange") {
              def onEvent(target: AjaxRequestTarget): Unit = {
                log.debug("selected sid is:" + stEnty.sid)
                log.debug("selected groupID is:" + enty.groupId)
                stEnty.selectedSGId_=(enty.groupId)
                target.add(sidLable)
                target.add(wmc2)
                if(!ms.buttonPanel.enableSaveStatus)ms.buttonPanel.setSaveButtonStatus(true,target)
              }
            })

            storeRadioButton.setOutputMarkupId(true)
            item.add(storeRadioButton)

          }
        }
        wmc2.add(storeRadioButtonGroup)

        wmc2.add(new AttributeAppender("onmouseenter", """$(this).addClass("highlight");"""))
        wmc2.add(new AttributeAppender("onmouseleave", """$(this).removeClass("highlight");"""))
        storeRadioButtonGroup.add(storerv)

        item add wmc2
      } // end of populateItem
    } // end of storeDataView
    storeDataView
  } // end of createDataView

  val footer = MSWebMarkupContainer("pagerColumns")
  wmc.add(footer)

  footer.add(new MSPagingNavigatorWithSizeControl("pager", storeList, linkMap.values.toList, false,
    (c: AjaxLink[String] with java.io.Serializable) => c.getId(),
    (c: AjaxLink[String]) => c.isVisible(),
    (c: AjaxLink[String], s: Boolean) =>
      {
        /* When the user changes his preferences in the column selector then capture his preferences and store in map.  
      To re render the screen with same columns when user launches the screen next time. */
        ms.rootSession.captureAndSetUserPreferenceinMap(c, s, this)
        c.setVisible(s)
      },this.getClass.getSimpleName) {

    override protected def onAjaxEvent(target: AjaxRequestTarget): Unit = {
      super.onAjaxEvent(target)
      index = 1
      //target.appendJavaScript("$('input.inputdefault:first ').select();")
      target.appendJavaScript("$('input[tabindex=1]').select();")
    } //end of onAjaxEvent 
  })

}