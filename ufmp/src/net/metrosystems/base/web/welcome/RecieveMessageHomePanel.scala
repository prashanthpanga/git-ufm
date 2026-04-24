package net.metrosystems.base.web.welcome

import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.request.mapper.parameter.PageParameters
import org.apache.wicket.ajax.form.AjaxFormValidatingBehavior
import scala.collection.mutable.ListBuffer
import org.apache.wicket.markup.html.form.DropDownChoice
import org.apache.wicket.markup.html.panel.Panel
import org.apache.wicket.extensions.ajax.markup.html.modal.ModalWindow
import org.apache.wicket.markup.html.WebMarkupContainer
import scala.collection.JavaConversions.asScalaSet
import org.apache.wicket.ajax.form.AjaxFormComponentUpdatingBehavior
import scala.collection.JavaConversions.bufferAsJavaList
import scala.collection.JavaConversions.mapAsScalaMap
import net.metrosystems.base.web.component.MSModalWindow
import org.apache.wicket.markup.html.list.ListView
import org.apache.wicket.markup.repeater.data.ListDataProvider
import org.apache.wicket.markup.repeater.data.DataView
import org.apache.wicket.markup.repeater.Item
import net.metrosystems.base.web.welcome.entity.RecieveMessageEntity
import net.metrosystems.base.web.component.label.MSLabel
import net.metrosystems.base.web.model.VarModel
import org.apache.wicket.ajax.markup.html.AjaxLink
import scala.collection.mutable.LinkedHashMap
import net.metrosystems.base.web.component.link.MSIndicatingAjaxLink
import net.metrosystems.base.web.component.wmc.RowWMC
import net.metrosystems.base.web.component.image.TrafficLight
import org.apache.wicket.markup.html.WebPage
import net.metrosystems.base.web.component.wmc.MessageWmc
import net.metrosystems.base.web.component.link.MSAjaxLink
import net.metrosystems.base.web.RootWebpage
import net.metrosystems.base.util.UFMLogger.log
import java.sql.Connection
import java.sql.PreparedStatement
import java.sql.ResultSet
import net.metrosystems.base.web.RootApp
import scala.collection.mutable.HashMap
import collection.JavaConverters._
import net.metrosystems.ufm.sendmessage.entity.SendMessageGlue
import net.metrosystems.base.web.RootAppConstants
import net.metrosystems.base.web.component.button.MSAjaxButton
import net.metrosystems.base.web.behavior.TableHighlightBehavior
import net.metrosystems.base.web.behavior.TableClickSelectionBehavior
import org.apache.wicket.request.IRequestHandler
import net.metrosystems.base.web.welcome.entity.NightRunDataGlue
import javax.servlet.http.HttpServletResponse
import org.apache.wicket.request.IRequestCycle
import java.util.Locale
import java.text.NumberFormat
import org.apache.wicket.markup.html.link.Link
object RecieveMessageHomePanel {
  def apply(id: String, masterList: List[RecieveMessageEntity], ms: Welcome) = {
    new RecieveMessageHomePanel(id: String, masterList, ms)
  }
}

class RecieveMessageHomePanel(id: String, var masterList: List[RecieveMessageEntity], ms: Welcome) extends Panel(id) {

  val masterListtoBuffer: ListBuffer[RecieveMessageEntity] = new ListBuffer()
  var tempDsdLiBuf = ListBuffer[RecieveMessageEntity]()
  val NL:String = System.getProperty("line.separator");
  val nightRunData = new NightRunDataGlue()
  var mapChild:scala.collection.mutable.HashMap[String,Int]=new HashMap[String,Int]()
  var stores= ms.userSidList.mkString(",")
  
  masterListtoBuffer ++= masterList.distinct
  
  mapChild.clear()
  masterListtoBuffer.foreach( ele =>
   {
     if(ele.from=="Nightrun"){
      val artCount= nightRunData.getCount(ele.id, stores)
      val updatedMsg= ms.getKeyVal(ele.message.split(":").head.trim)+" "+ele.message.split(":").tail.mkString(" ")
            ele.message_=(updatedMsg+NL+NL+ms.getKeyVal("totalRecords")+artCount._1.toString()+NL+ms.getKeyVal("totalArtcles")+artCount._2.toString())
            mapChild.+=(ele.message->ele.id)
     }else{
       mapChild.+=(ele.message -> ele.id)
     }
   })
  
  val childList:ListBuffer[String] = masterListtoBuffer.headOption match {case Some(x) =>  ListBuffer(x.message); case _ => ListBuffer()}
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
        tempDsdLiBuf.clear(); tempDsdLiBuf.appendAll(masterListtoBuffer); masterListtoBuffer.clear()

        var sortingAlg = this.getId() match {

          case ("imgLnk") if ascendingSort => (a1: RecieveMessageEntity, a2: RecieveMessageEntity) => if ((a1.getSignalCodeForQuantityGap < a2.getSignalCodeForQuantityGap)) true else false
          case ("imgLnk") => (a1: RecieveMessageEntity, a2: RecieveMessageEntity) => if (a1.getSignalCodeForQuantityGap > a2.getSignalCodeForQuantityGap) true else false

          case ("FromLnk") if ascendingSort => (a1: RecieveMessageEntity, a2: RecieveMessageEntity) => if (a1.from < a2.from) true else false
          case ("FromLnk") => (a1: RecieveMessageEntity, a2: RecieveMessageEntity) => if (a1.from > a2.from) true else false
          case ("HeadLineLnk") if ascendingSort => (a1: RecieveMessageEntity, a2: RecieveMessageEntity) => {

            if (a1.headLine < a2.headLine) true else false
          }
          case ("HeadLineLnk") => (a1: RecieveMessageEntity, a2: RecieveMessageEntity) => {

            if (a1.headLine > a2.headLine) true else false
          }
          case _ => (a1: RecieveMessageEntity, a2: RecieveMessageEntity) => true
        }
        ascendingSort = !ascendingSort
        masterListtoBuffer.appendAll(tempDsdLiBuf.sortWith(sortingAlg))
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
 
  
  
var showReadLnk = MSAjaxButton("showRead",
    (target: AjaxRequestTarget, form: Form[_]) => {
     val readMessageList = ms.sendMessageGlue.getMessageEntities(isUnReadOnly= false)
      masterListtoBuffer.clear
      masterListtoBuffer.appendAll(readMessageList)
      masterListtoBuffer.foreach( ele =>
        {
          if (ele.from == "Nightrun") {
            val artCount = nightRunData.getCount(ele.id, stores)
            val updatedMsg = ms.getKeyVal(ele.message.split(":").head.trim) + " " + ele.message.split(":").tail.mkString(" ")
            ele.message_=(updatedMsg + NL + NL + ms.getKeyVal("totalRecords") + artCount._1.toString() + NL + ms.getKeyVal("totalArtcles") + artCount._2.toString())
            mapChild.+=(ele.message -> ele.id)
          } else {
            mapChild.+=(ele.message -> ele.id)
          }
        })
      val mapChild1 = masterListtoBuffer.map(ele => (ele.message -> ele.id)).toMap
      childList.clear();
      mapChild1.foreach { ele =>
        {
          mapChild.+=(ele._1 -> ele._2)
        }
      }
      println()
      childList.appendAll(masterListtoBuffer.headOption match { case Some(x) => ListBuffer(x.message); case _ => ListBuffer() })
      target add wmcmsg
      target add msgwmc
    },
    (target: AjaxRequestTarget, form: Form[_]) => {});
  ReadBtnwmc.add(showReadLnk).setVisible(true)


  //To create the article list data view 
  var ldv: ListDataProvider[RecieveMessageEntity] = new ListDataProvider[RecieveMessageEntity](masterListtoBuffer)

  var puarDataView = prepareMessageDataview(ldv)

  def prepareMessageDataview(ldv: ListDataProvider[RecieveMessageEntity]): DataView[RecieveMessageEntity] = {
    var artListDataView = new DataView[RecieveMessageEntity]("msgList", ldv) {
      @Override
      def populateItem(item: Item[RecieveMessageEntity]) {

        val wmc = new RowWMC("wmc", item, () => {
          val absoluteIndex = masterListtoBuffer.indexOf(selectedArticle)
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

          }).add(new MSLabel("headLine", VarModel(if (sqaEntity.headLine == null) { sqaEntity.headLine = " " } else { sqaEntity.headLine })).setVisible(linkMap.get("HeadLineLnk").get.isVisible)))

        item add wmc

      }
    }
    artListDataView
  }
  wmcmsg.add(puarDataView)
  //wmcmsg.add(new TableClickSelectionBehavior("#pageList"))
  wmcmsg.add(new TableHighlightBehavior("#pageList"))
  def doUpdateReadStatus(id: Int) = {
    try {
      var updatedRecords = ms.sendMessageGlue.updateReadStatus(id)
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
  var childlinkMap = LinkedHashMap[String, AjaxLink[String] with java.io.Serializable]();

  msgwmc add createIndicatingAjaxLink1("MessageLnk", childlinkMap)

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
       // childList.appendAll(tempmsgList.sortWith(sortingAlg))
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
  var msgDataView = prepareMessageDataviewforChild(childldv)

  def prepareMessageDataviewforChild(ldv: ListDataProvider[String]): DataView[String] = {
    var artListDataView = new DataView[String]("msgList", childldv) {
      @Override
      def populateItem(item: Item[String]) {

        val childwmc = new MessageWmc("childwmc", item)
        childwmc.setOutputMarkupId(true)
        item add childwmc
        val message = item.getModelObject()

        childwmc.add(new MSLabel("mesg", VarModel(message)).setVisible(childlinkMap.get("MessageLnk").get.isVisible))

        childwmc.add(new Link("NightRunReport") {
          def onClick() {
            log.debug("Report button Clicked........")
            doReport(message)
          }

          override def onConfigure() = {
            var visibilityAllowed = true
            val notifyId = mapChild.getOrElse(message, 1)
            masterListtoBuffer.foreach { ele =>
              if (ele.id == notifyId) {
                if (ele.from.equalsIgnoreCase("Nightrun")) visibilityAllowed = true
                else visibilityAllowed = false
              }
            }
            setVisibilityAllowed(visibilityAllowed)
            setEnabled(true)
          }
        })

        item add childwmc

      }
    }
    artListDataView
  }
  msgwmc.add(msgDataView)

  def doReport(msg: String) {
    log.debug("NightRunData doReport called....")
    log.info(s"${RootAppConstants.TRANS_BEGIN} ele report generation process started")
    getRequestCycle().scheduleRequestHandlerAfterCurrent(new IRequestHandler() {

      override def detach(requestCycle: IRequestCycle) {}

      override def respond(requestCycle: IRequestCycle) {
        try {
          val httpResponse = requestCycle.getResponse().getContainerResponse().asInstanceOf[HttpServletResponse]
          httpResponse.setContentType("text/csv; charset=UTF-8")
          httpResponse.setCharacterEncoding("UTF-8")
          httpResponse.setHeader("Content-disposition", "attachment; filename=" + "NightRunData.csv")
          val bom = Array(239.toByte, 187.toByte, 191.toByte)
          val res = httpResponse.getOutputStream()
          res.write(bom)
          println((createExportData(msg)).toString().getBytes("UTF-8"))
          res.write((createExportData(msg)).toString().getBytes("UTF-8"))
          println((createExportData(msg)).toString().getBytes("UTF-8"))
        } catch {
          case e: IllegalStateException => log.error("Error in Report", e)
          case ex: Exception            => log.error("Error in Report", ex)
          case _: Throwable             => log.error("")
        }
      }
    });
    log.info(s"${RootAppConstants.TRANS_END} NightRun report generation process ended")
  } // end of doReport

  /**
   * Prepares the data for exporting the night run report to csv file
   */
  def createExportData(msg: String): StringBuffer = {

    val nightRunData = new NightRunDataGlue().getOrdersList(mapChild.getOrElse(msg, 1),stores)
    val numFormater = NumberFormat.getInstance(Locale.GERMAN)
    val liExport = new ListBuffer[Any]()
    val quotes = """""""

    liExport.clear()
    var sb = new StringBuffer()
    val lblNotiftype = ms.getKeyVal("notiftypeLnk")
    val lblwish_qty = ms.getKeyVal("wish_qtyLnk")
    val lblCacapture_dat = ms.getKeyVal("cacapture_datLnk")
    val lblBestell_dat = ms.getKeyVal("bestell_datLnk")
    val lblEksg = ms.getKeyVal("eksgLnk")
    val lblBkz = ms.getKeyVal("bkzLnk")
    val lblArt_ds=ms.getKeyVal("art_dsLnk")
    val lblArt_nr = ms.getKeyVal("art_nrLnk")
    val lblVar = ms.getKeyVal("varLnk")
    val lblGebi_nr = ms.getKeyVal("gebi_nrLnk")
    val lblInfo = ms.getKeyVal("infoNrLnk")

    sb.append(lblNotiftype + ";" + lblCacapture_dat + ";")
    sb.append(lblBestell_dat + ";" + lblEksg + ";" + lblBkz + ";")
    sb.append(lblArt_ds+";"+lblArt_nr + ";" + lblVar + ";" + lblGebi_nr + ";"+ lblwish_qty + ";" + lblInfo )
    sb.append("\n")

    nightRunData.foreach(ele => {
      liExport.clear()
      liExport.append(quotes+ele.notiftype+quotes)
      liExport.append(ele.cacapture_datp)
      liExport.append(ele.bestell_dat)
      liExport.append(ele.eksg)
      liExport.append(ele.bkz)
      liExport.append(quotes+ele.art_bez+quotes)
      liExport.append(ele.art_nr)
      liExport.append(ele.var_nr)
      liExport.append(ele.gebi_nr)
      liExport.append(ele.soll_menge)
      
      val arrLst=  ms.getKeyVal(ele.info.split(":").head.trim)+" "+ele.info.split(":").tail.mkString(" ")  
      liExport.append(quotes+arrLst+quotes)
      sb.append(liExport.mkString(";") + "\n")
      liExport.clear()
    })
    sb
  }

}



