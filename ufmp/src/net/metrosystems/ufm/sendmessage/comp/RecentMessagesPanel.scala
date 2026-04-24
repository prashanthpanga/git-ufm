package net.metrosystems.ufm.sendmessage.comp

import java.util.Date
import scala.collection.JavaConversions.bufferAsJavaList
import scala.collection.JavaConversions.mutableMapAsJavaMap
import scala.collection.JavaConversions.seqAsJavaList
import scala.collection.mutable.ListBuffer
import scala.collection.mutable.ListMap
import scala.collection.mutable.ListMap
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.ajax.markup.html.AjaxLink
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.markup.html.panel.Panel
import org.apache.wicket.markup.repeater.Item
import org.apache.wicket.markup.repeater.Item
import org.apache.wicket.markup.repeater.data.DataView
import org.apache.wicket.markup.repeater.data.DataView
import org.apache.wicket.markup.repeater.data.ListDataProvider
import org.apache.wicket.markup.repeater.data.ListDataProvider
import net.metrosystems.base.web.behavior.TableClickSelectionBehavior
import net.metrosystems.base.web.behavior.TableHighlightBehavior
import net.metrosystems.base.web.component.MSPagingNavigatorWithSizeControl
import net.metrosystems.base.web.component.image.TrafficLight
import net.metrosystems.base.web.component.image.TrafficLight
import net.metrosystems.base.web.component.label.MSLabel
import net.metrosystems.base.web.component.link.MSIndicatingAjaxLink
import net.metrosystems.base.web.component.wmc.RowWMC
import net.metrosystems.base.web.component.wmc.RowWMC
import net.metrosystems.base.web.model.VarModel
import net.metrosystems.base.web.welcome.entity.RecieveMessageEntity
import net.metrosystems.ufm.sendmessage.SendMessageScreen
import net.metrosystems.base.util.DateUtil
import java.sql.Timestamp

object RecentMessagesPanel {
  def apply(id: String, sendMessagePanel: SendMessageScreen,masterList:List[RecieveMessageEntity]) = {
    new RecentMessagesPanel(id, sendMessagePanel,masterList)
  }
}


class RecentMessagesPanel(id: String, ms: SendMessageScreen, var masterList:List[RecieveMessageEntity]) extends Panel(id){

  
   val _masterList: ListBuffer[RecieveMessageEntity] = new ListBuffer[RecieveMessageEntity]()
  var tempDsdLiBuf = ListBuffer[RecieveMessageEntity]()
 
  
  
  _masterList.++=:(masterList.sortWith((a, b) => (if (a.id>b.id)true else false)))
  var showRecentPanel=false
  
  if(!_masterList.isEmpty)showRecentPanel=true
   var pageSize = 5

  var doCallNextButton = false
   def getDoCallNextButton() = doCallNextButton
  
    val form = new Form("recentForm")
  form.setOutputMarkupId(true)
  add(form)
  
  
   def createIndicatingAjaxLink(id: String, linkMap: ListMap[String, MSIndicatingAjaxLink[String] with java.io.Serializable]) = {
      
     /**
     * The ascendingSort variable stores the sorting order and switches to the other value after a
     * sorting has been done.
     */
    var ascendingSort = true

   //  A new Link is being created with the sorting mechanism inside the onClick method 
    val msiAjaxLink = new MSIndicatingAjaxLink[String](id) with java.io.Serializable {
      def onClick(target: AjaxRequestTarget) {

          masterList = Nil; masterList.++=(_masterList.toList);
        _masterList.clear();

        var sortingAlg = this.getId() match {
          
           case ("messageDateLnk") if ascendingSort => (a1: RecieveMessageEntity, a2: RecieveMessageEntity) => {
            if (a1.id<a2.id)true else false          
          }
          case ("messageDateLnk") => (a1: RecieveMessageEntity, a2: RecieveMessageEntity) => { 
             if (a1.id>a2.id)true else false
          }     
          
          case ("messagePriorityLnk") if ascendingSort => (a1: RecieveMessageEntity, a2: RecieveMessageEntity) => if (a1.getSignalCodeForQuantityGap < a2.getSignalCodeForQuantityGap) true else false
          case ("messagePriorityLnk") => (a1: RecieveMessageEntity, a2: RecieveMessageEntity) => if (a1.getSignalCodeForQuantityGap > a2.getSignalCodeForQuantityGap) true else false
           
           case ("messageHeadLineLnk") if ascendingSort => (a1: RecieveMessageEntity, a2: RecieveMessageEntity) => {
            if (a1.headLine == null||a1.headLine == "") false else if (a2.headLine == null||a2.headLine == "") true else if ((a1.headLine.size<a2.headLine.size) ) true else false            
          }
          case ("messageHeadLineLnk") => (a1: RecieveMessageEntity, a2: RecieveMessageEntity) =>  {
            if (a1.headLine == null||a1.headLine == "") false else if (a2.headLine == null||a2.headLine == "") true else if ((a1.headLine.size>a2.headLine.size) ) true else false            
          }
           
          case _ => (a1: RecieveMessageEntity, a2: RecieveMessageEntity) => true
        } 
        //switch sorting order so that next time sorting will be done the other way round 
        ascendingSort = !ascendingSort
        _masterList.appendAll(masterList.sortWith(sortingAlg))
          target.add(webmarkup)
        //target.appendJavaScript("$('input[tabindex=1]').select();")
      //   Defect ID : 43430 : Fixed. The above line of code is commented and re-written as below 
        target.appendJavaScript("$('input:text:visible:enabled:first').select();")
      } // end of onClick
    } // end of MSIndicatingAjaxLink
     msiAjaxLink.setOutputMarkupId(true)
    linkMap += (id -> msiAjaxLink)
    msiAjaxLink
  }
  
  
    
   val webmarkup = new WebMarkupContainer("wmc") {
    override protected def onConfigure() = {
      setVisibilityAllowed(showRecentPanel)

    }
  } //end of btnwmc  
  webmarkup.setOutputMarkupId(true)
  webmarkup.setOutputMarkupPlaceholderTag(true)



var linkMap = ListMap[String, MSIndicatingAjaxLink[String] with java.io.Serializable]();
  webmarkup add createIndicatingAjaxLink("messageDateLnk", linkMap)
   webmarkup add createIndicatingAjaxLink("messagePriorityLnk", linkMap)
   webmarkup add createIndicatingAjaxLink("messageHeadLineLnk", linkMap)
  
  
 
  
   def ldv: ListDataProvider[RecieveMessageEntity] = new ListDataProvider[RecieveMessageEntity](_masterList)
   
   var puarDataView= new DataView[RecieveMessageEntity]("msg",ldv ) {
       @Override
      def populateItem(item: Item[RecieveMessageEntity]) {
       
        val webmarkup2 = new RowWMC("mwmc", item)
      webmarkup2.setOutputMarkupId(true)
      item add webmarkup2
 val recentMessageEntity = item.getModelObject()

 var date =new Timestamp(recentMessageEntity.createdDate.getTime)
      var formatedDate=  DateUtil.dateTimewithSecsFormat.format(date)
  webmarkup2.add(new MSLabel("mdate", VarModel(formatedDate)).setVisible(linkMap.get("messageDateLnk").get.isVisible))
  
   val trafficLightGap = new TrafficLight("mpriority", recentMessageEntity.getSignalCodeForQuantityGap)
     trafficLightGap.setOutputMarkupId(true) 
      webmarkup2.add(trafficLightGap.setVisible(linkMap.get("messagePriorityLnk").get.isVisible))
 
    webmarkup2.add(new MSLabel("mheadLine", VarModel(recentMessageEntity.headLine)).setVisible(linkMap.get("messageHeadLineLnk").get.isVisible))
      item add webmarkup2
  
       }
  }
   
   puarDataView.setOutputMarkupId(true)
       /*UFM-524 Usability - Ease up screen handling by saving number of lines user-screen individual*/
  val userPreferedRows=ms.rootSession.getUserPreferedRowsInDB(this.getClass.getSimpleName)
  if(userPreferedRows!=0)pageSize=userPreferedRows
   puarDataView.setItemsPerPage(pageSize)
  webmarkup.add(puarDataView) 
  
  webmarkup.add(new TableClickSelectionBehavior("#pageList"))
  webmarkup.add(new TableHighlightBehavior("#pageList"))
   
    /** Adding the supplier list pager */
  var supListPager = new MSPagingNavigatorWithSizeControl("pager", puarDataView, linkMap.values.toList, true,
    (c: AjaxLink[String] with java.io.Serializable) => c.getId(),
    (c: AjaxLink[String]) => c.isVisible,
    (c: AjaxLink[String], s: Boolean) => c.setVisible(s),this.getClass.getSimpleName) {

    override protected def onAjaxEvent(target: AjaxRequestTarget): Unit = {
      super.onAjaxEvent(target)
      //doInitialize
      webmarkup.add(puarDataView)
      target add webmarkup
    } //end of onAjaxEvent 
  };

  supListPager.colSelectLnk.setVisibilityAllowed(false)
  webmarkup.add(supListPager)
form.add(webmarkup)



  
  
}