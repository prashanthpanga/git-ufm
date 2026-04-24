package net.metrosystems.base.web

import scala.collection.JavaConversions.bufferAsJavaList
import scala.collection.JavaConverters.bufferAsJavaListConverter
import scala.collection.mutable.LinkedHashMap
import scala.collection.mutable.ListBuffer
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.markup.html.panel.Panel
import org.apache.wicket.markup.repeater.Item
import org.apache.wicket.markup.repeater.data.DataView
import org.apache.wicket.markup.repeater.data.ListDataProvider
import net.metrosystems.base.web.component.image.TrafficLight
import net.metrosystems.base.web.component.label.MSLabel
import net.metrosystems.base.web.component.link.MSAjaxLink
import net.metrosystems.base.web.component.link.MSIndicatingAjaxLink
import net.metrosystems.base.web.component.wmc.MessageWmc
import net.metrosystems.base.web.component.wmc.RowWMC
import net.metrosystems.base.web.model.VarModel
import net.metrosystems.base.web.welcome.entity.RecieveMessageEntity
import net.metrosystems.base.web.welcome.entity.UserPreferedData
import net.metrosystems.ufm.sendmessage.entity.SendMessageGlue
import org.apache.wicket.ajax.markup.html.AjaxLink
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.component.button.MSAjaxButton
import net.metrosystems.base.web.behavior.TableHighlightBehavior
import net.metrosystems.base.web.behavior.TableClickSelectionBehavior

object RootModalWindowForhighPrio {
  def apply(id: String, ms: RootWebpage) = {
    new RootModalWindowForhighPrio(id: String, ms)
  }
}

class RootModalWindowForhighPrio(id: String, ms: RootWebpage) extends Panel(id) {

  val masterListtoBuffer: ListBuffer[RecieveMessageEntity] = new ListBuffer()
  val sendMessageGlue = new SendMessageGlue(UserPreferedData(ms.puarList, ms.userSidList, ms.userRole4Notification, ms.rootSession.userId))
  val masterList = sendMessageGlue.getMessageEntities(true)
  var tempDsdLiBuf = ListBuffer[RecieveMessageEntity]()

  masterListtoBuffer ++= masterList
      
      var highPrioList: ListBuffer[RecieveMessageEntity] = new ListBuffer()
      highPrioList.appendAll(masterListtoBuffer.filter { ele => ele.colorCheck == 3 })
      log.info("Red: "+highPrioList)
      
  
  val childList: ListBuffer[String] = new ListBuffer()
  childList.appendAll(highPrioList.headOption match {case Some(x) =>  List(x.message); case _ => List()}) 
  var tempmsgList = ListBuffer[String]()
  val Form = new Form("Form")
  add(Form)
  Form.setOutputMarkupId(true)

  var selectedArticle: RecieveMessageEntity = null
  val mainwmctable = new WebMarkupContainer("mainwmctable") {
    override protected def onConfigure() = {
      setVisibilityAllowed(true)

    }
  } //end of btnwmc  
  mainwmctable.setOutputMarkupId(true)
  mainwmctable.setOutputMarkupPlaceholderTag(true)
  Form.add(mainwmctable)
  mainwmctable.setVisibilityAllowed(true)

  val wmcmsg = new WebMarkupContainer("msg") {
    override protected def onConfigure() = {
      setVisibilityAllowed(true)

    }
  } //end of btnwmc  
  wmcmsg.setOutputMarkupId(true)
  wmcmsg.setOutputMarkupPlaceholderTag(true)
  mainwmctable.add(wmcmsg)

  /* var panel=new MessagePanel("MessagePanel",List(if(masterList.head.Message!=null)masterList.head.Message else "no data found"))
  panel.setOutputMarkupId(true)
        wmc123.add(panel)*/

  val delbtnwmc = new WebMarkupContainer("delbtnwmc") {
    override protected def onConfigure() = {
      setVisibilityAllowed(true)

    }
  } //end of btnwmc  
  delbtnwmc.setOutputMarkupId(true)
  delbtnwmc.setOutputMarkupPlaceholderTag(true)
  mainwmctable.add(delbtnwmc)
  val ReadBtnwmc = new WebMarkupContainer("ReadBtnwmc") {
    override protected def onConfigure() = {
      setVisibilityAllowed(true)

    }
  } //end of btnwmc  
  ReadBtnwmc.setOutputMarkupId(true)
  ReadBtnwmc.setOutputMarkupPlaceholderTag(true)
  mainwmctable.add(ReadBtnwmc)

  var linkMap = LinkedHashMap[String, AjaxLink[String] with java.io.Serializable]();
  wmcmsg add createIndicatingAjaxLink("imgLnk", linkMap)
  wmcmsg add createIndicatingAjaxLink("FromLnk", linkMap)
  wmcmsg add createIndicatingAjaxLink("HeadLineLnk", linkMap)
  /*   mainwmctable add createIndicatingAjaxLink("MessageLnk", linkMap)*/

  def createIndicatingAjaxLink(id: String, linkMap: LinkedHashMap[String, AjaxLink[String] with java.io.Serializable]) = {
    /* The ascendingSort variable stores the sorting order and switches to the other value after a 
      sorting has been done. */
    var ascendingSort = true

    /* A new Link is being created with the sorting mechanism inside the onClick method */
    val msiAjaxLink = new MSIndicatingAjaxLink[String](id) with java.io.Serializable {
      def onClick(target: AjaxRequestTarget) {

        /** Clear and append the existing mainPage list to temp list*/
        tempDsdLiBuf.clear(); tempDsdLiBuf.appendAll(highPrioList); highPrioList.clear()

        var sortingAlg = this.getId() match {

          case ("imgLnk") if ascendingSort => (a1: RecieveMessageEntity, a2: RecieveMessageEntity) => if ((a1.getSignalCodeForQuantityGap < a2.getSignalCodeForQuantityGap)) true else false
          case ("imgLnk") => (a1: RecieveMessageEntity, a2: RecieveMessageEntity) => if (a1.getSignalCodeForQuantityGap > a2.getSignalCodeForQuantityGap) true else false
          case ("FromLnk") if ascendingSort => (a1: RecieveMessageEntity, a2: RecieveMessageEntity) => if (a1.from < a2.from) true else false
          case ("FromLnk") => (a1: RecieveMessageEntity, a2: RecieveMessageEntity) => if (a1.from > a2.from) true else false
          case ("HeadLineLnk") if ascendingSort => (a1: RecieveMessageEntity, a2: RecieveMessageEntity) => if (a1.headLine < a2.headLine) true else false
          case ("HeadLineLnk") => (a1: RecieveMessageEntity, a2: RecieveMessageEntity) => if (a1.headLine > a2.headLine) true else false
          case _ => (a1: RecieveMessageEntity, a2: RecieveMessageEntity) => true
        }
        ascendingSort = !ascendingSort
        highPrioList.appendAll(tempDsdLiBuf.sortWith(sortingAlg))
        target.add(wmcmsg)
        //target.appendJavaScript("$('input[tabindex=1]').select();")
        /* Defect ID : 43430 : Fixed. The above line of code is commented and re-written as below */
        target.appendJavaScript("$('input:text:visible:enabled:first').select();")
      } // end of onClick
    } // end of MSIndicatingAjaxLink
    msiAjaxLink.setOutputMarkupId(true)
    linkMap += (id -> msiAjaxLink)
    msiAjaxLink
  }
  /**
   * To get the traffic light signal related code to the quantity gap.
   */
  val lnk = MSAjaxLink("cancel",
    (target: AjaxRequestTarget) => {
      onAbort(target)
    },
    (target: AjaxRequestTarget) => {
      onAbort(target)
    })
  if (id == "RecieveMessageHomePanel") {
    /** Cancel button of a dialog */
    delbtnwmc.add(lnk).setVisible(false)

  } else {
    delbtnwmc.setVisible(true)
    delbtnwmc.add(lnk)
  }
var showReadLnk = MSAjaxButton("showRead",
    (target: AjaxRequestTarget, form: Form[_]) => {
     val readMessageList = sendMessageGlue.getMessageEntities(isUnReadOnly= false)
	 
	 var readMessagetampList: ListBuffer[RecieveMessageEntity] = new ListBuffer()
      readMessagetampList.appendAll(readMessageList.filter { ele => ele.colorCheck == 3 })
	 
      highPrioList.clear
      highPrioList.appendAll(readMessagetampList)
      childList.clear();
      childList.appendAll(highPrioList.headOption match {case Some(x) =>  ListBuffer(x.message); case _ => ListBuffer()}) 
      target add wmcmsg
      target add msgwmc
    },
    (target: AjaxRequestTarget, form: Form[_]) => {});
  ReadBtnwmc.add(showReadLnk).setVisible(true)
  

  //To create the article list data view 
  var ldv: ListDataProvider[RecieveMessageEntity] = new ListDataProvider[RecieveMessageEntity](highPrioList)

  var parentDataView = prepareMessageDataview(ldv)

  def prepareMessageDataview(ldv: ListDataProvider[RecieveMessageEntity]): DataView[RecieveMessageEntity] = {
    var artListDataView = new DataView[RecieveMessageEntity]("msgList", ldv) {
      @Override
      def populateItem(item: Item[RecieveMessageEntity]) {

        val wmc = new RowWMC("wmc", item, () => {
          val absoluteIndex = highPrioList.indexOf(selectedArticle)
          val relIndex = absoluteIndex % (getItemsPerPage())
          relIndex.toInt
        })
        wmc.setOutputMarkupId(true)
        item add wmc
        val sqaEntity = item.getModelObject()

        val trafficLightGap = new TrafficLight("taffLight", sqaEntity.getSignalCodeForQuantityGap)
        trafficLightGap.setOutputMarkupId(true)
        wmc.add(trafficLightGap.setVisible(linkMap.get("imgLnk").get.isVisible))
        wmc.add(new MSLabel("from", VarModel(sqaEntity.from)).setVisible(linkMap.get("FromLnk").get.isVisible))
        wmc.add(MSAjaxLink("messageViewLnk",
          (target: AjaxRequestTarget) => {
            childList.clear();
            childList.+=(sqaEntity.message)
            if(ms.userRole4Notification == RootAppConstants.ONLY_CB_USER || ms.userRole4Notification == RootAppConstants.ONLY_STORE_USER )doUpdateReadStatus(sqaEntity.id)
            target add msgwmc

            /*panel.masterList2.clear()
             panel.masterList2.+=(sqaEntity.Message)
             target add panel.msgwmc*/

          }).add(new MSLabel("headLine", VarModel(if (sqaEntity.headLine == null) { sqaEntity.headLine = " " } else sqaEntity.headLine)).setVisible(linkMap.get("HeadLineLnk").get.isVisible)))

        item add wmc

      }
    }
    artListDataView
  }
  wmcmsg.add(parentDataView)
 // wmcmsg.add(new TableClickSelectionBehavior("#pageList"))
  wmcmsg.add(new TableHighlightBehavior("#pageList"))
  
  
  def doUpdateReadStatus(id: Int) = {
    try {
      var updatedRecords = sendMessageGlue.updateReadStatus(id)
      log.info("update records in the table:" + updatedRecords)
    } catch {
      case e: Exception => log.error("failed to update the record", e)
    }
  }

  def onAbort(target: AjaxRequestTarget) = {

    target.add(getPage())

  }
  val msgwmc = new WebMarkupContainer("msgwmc") {
    override protected def onConfigure() = {
      setVisibilityAllowed(true)

    }
  } //end of btnwmc  
  msgwmc.setOutputMarkupId(true)
  msgwmc.setOutputMarkupPlaceholderTag(true)
  mainwmctable.add(msgwmc)
  var linkMap1 = LinkedHashMap[String, AjaxLink[String] with java.io.Serializable]();

  msgwmc add createIndicatingAjaxLink1("MessageLnk", linkMap)

  def createIndicatingAjaxLink1(id: String, linkMap: LinkedHashMap[String, AjaxLink[String] with java.io.Serializable]) = {
    /*he ascendingSort variable stores the sorting order and switches to the other value after a 
      sorting has been done. */
    var ascendingSort = true

    //A new Link is being created with the sorting mechanism inside the onClick method 
    val msiAjaxLink = new MSIndicatingAjaxLink[String](id) with java.io.Serializable {
      def onClick(target: AjaxRequestTarget) {

        /** Clear and append the existing mainPage list to temp list*/
        tempmsgList.clear(); tempmsgList.appendAll(childList); childList.clear()

        var sortingAlg = this.getId() match {

          case ("MessageLnk") if ascendingSort => (a1: String, a2: String) => if (a1 < a2) true else false
          case ("MessageLnk") => (a1: String, a2: String) => if (a1 > a2) true else false

          case _ => (a1: String, a2: String) => true
        }
        ascendingSort = !ascendingSort
        childList.appendAll(tempmsgList.sortWith(sortingAlg))
        target.add(msgwmc)

        target.appendJavaScript("$('input:text:visible:enabled:first').select();")
      } // end of onClick
    } // end of MSIndicatingAjaxLink
    msiAjaxLink.setOutputMarkupId(true)
    linkMap += (id -> msiAjaxLink)
    msiAjaxLink
  }

  //To create the article list data view 
  var childldv: ListDataProvider[String] = new ListDataProvider[String](childList.asJava)
  var childDataView = prepareMessageDataviewforChild(childldv)

  def prepareMessageDataviewforChild(ldv: ListDataProvider[String]): DataView[String] = {
    var artListDataView = new DataView[String]("msgList", childldv) {
      @Override
      def populateItem(item: Item[String]) {

        val webmarkup2 = new MessageWmc("childwmc", item)
        webmarkup2.setOutputMarkupId(true)
        item add webmarkup2
        val sqaEntity = item.getModelObject()

        webmarkup2.add(new MSLabel("mesg", VarModel(sqaEntity)).setVisible(linkMap.get("MessageLnk").get.isVisible))

        item add webmarkup2

      }
    }
    artListDataView
  }
  msgwmc.add(childDataView)

}



