package net.metrosystems.ufm.sendmessage

import net.metrosystems.base.web.RootWebpage
import net.metrosystems.base.web.component.EmptyPanel
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.markup.html.form.ListMultipleChoice
import net.metrosystems.base.web.model.VarModel
import scala.collection.mutable.ListBuffer
import java.util.ArrayList
import scala.collection.mutable.ArrayBuffer
import scala.collection.JavaConversions.{ bufferAsJavaList, mutableMapAsJavaMap, seqAsJavaList }
import scala.collection.JavaConverters._
import org.apache.wicket.ajax.AjaxRequestTarget
import net.metrosystems.base.web.component.checkbox.MSAjaxCheckBox
import net.metrosystems.ufm.sendmessage.entity.MessageEntity
import net.metrosystems.ufm.common.masterdata.StoreInfoEntity
import net.metrosystems.ufm.ordermaintenance.entity.OMStoreSearchEntity
import net.metrosystems.base.web.RootApp
import net.metrosystems.ufm.common.masterdata.StoreInfoGlue
import net.metrosystems.base.web.component.wmc.MSWebMarkupContainer
import net.metrosystems.base.web.component.util.MSCompSettings
import net.metrosystems.ufm.sendmessage.comp.SendMessageStoreSearch
import net.metrosystems.base.web.component.link.MSAjaxLink
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.component.label.MSLabel
import net.metrosystems.base.web.component.link.MSIndicatingAjaxLink
import net.metrosystems.base.web.component.radio.MSAjaxRadioButton
import net.metrosystems.base.web.component.radio.MSAjaxRadioGroup
import org.apache.wicket.ajax.AjaxEventBehavior
import net.metrosystems.base.web.component.textfield.MSRichDateTextField
import net.metrosystems.base.web.component.textfield.MSRichGenTextField
import org.apache.wicket.markup.html.WebMarkupContainer
import scala.collection.mutable.LinkedHashMap
import scala.collection.mutable.ListMap
import org.apache.wicket.markup.repeater.data.ListDataProvider
import net.metrosystems.base.web.component.wmc.RowWMC
import org.apache.wicket.markup.repeater.Item
import org.apache.wicket.model.IModel
import org.apache.wicket.markup.html.form.TextArea
import org.apache.wicket.ajax.form.AjaxFormComponentUpdatingBehavior
import org.apache.wicket.markup.repeater.data.DataView
import net.metrosystems.base.web.component.link.MSAjaxSubmitLink
import org.apache.wicket.request.mapper.parameter.PageParameters
import java.util.Locale
import java.util.Date
import net.metrosystems.base.util.DateUtil
import net.metrosystems.base.web.session.RootSession
import net.metrosystems.ufm.sendmessage.entity.JsonMessageEntity
import net.metrosystems.ufm.sendmessage.entity.Puar
import net.metrosystems.ufm.sendmessage.entity.Store
import com.google.gson.Gson
import net.metrosystems.ufm.sendmessage.entity.SendMessageGlue
import scala.util.Random
import net.metrosystems.base.web.component.image.TrafficLight
import net.metrosystems.ufm.sendmessage.comp.RecentMessagesPanel
import net.metrosystems.base.web.welcome.entity.UserPreferedData
import net.metrosystems.ufm.sendmessage.entity.TargetPuar

class SendMessageScreen(val pageParameters: PageParameters = new PageParameters()) extends RootWebpage(pageParameters) {
  def yellowPanel = new EmptyPanel("yellowPanel")
  def pageCaption: String = { getKeyVal("mainmenu_SendMessage") };
  def content(): String = { "SendMessage" };

  def buttonPanel = new EmptyPanel("buttonPanel")
  var vStIdLbl = "several"

  val session = getSession().asInstanceOf[RootSession]

  var storeInfoGlue: StoreInfoGlue = new StoreInfoGlue()
  // Load all existing stores 
  val omArtFunc = (stInfoEnty: StoreInfoEntity) => OMStoreSearchEntity(stInfoEnty.stNr, stInfoEnty.stName)
  var allStores: ListBuffer[OMStoreSearchEntity] = null;
  if (true) { allStores = (ListBuffer().++=:(storeInfoGlue.getAllStoresInfoMap().values.toList.map(ele => omArtFunc(ele)))).sortBy(_.id) }
  else { allStores = (ListBuffer().++=:(RootApp.proxyMD.getStoreInfoMap().values.toList.map(ele => omArtFunc(ele)))).sortBy(_.id) }
  var showStoreView = false

  var stores = allStores.map(ele => ele.id) mkString (",")
  val userPreferedData=UserPreferedData(puarList, userSidList, userRole4Notification, rootSession.userId())
  val sendMessageGlue = new SendMessageGlue(userPreferedData)

  def recentmsglist = sendMessageGlue.getRecentMessages()

  var puarDBList = rootSession.getAllEksg.map(ele => ele.eksg.toString)
  val selPuarOpt = rootSession.capture.get(rootSession.sel_puar)
  val selPuar = (selPuarOpt != None) match { case true => checkEksg(selPuarOpt.get.asInstanceOf[Int]); case false => rootSession.getEksg() }
  
   var buyersCheckFlag =rootSession.isAdminUser&&(!puarDBList.isEmpty) match{
     case true =>true
     case _=> false
   }
   var storesCheckFlag=(!allStores.isEmpty) match {
       case true =>true
     case _=> false
   }

  def getSelFilterEntity(): MessageEntity = {  
    MessageEntity(ArrayBuffer(selPuar.toString),puarDBList.map(ele=>ele.toInt).toSet,"Buyers,Stores",storesCheckFlag,buyersCheckFlag,stores,new ListBuffer[Int](),getKeyVal("low"),DateUtil.df.parse(DateUtil.df.format(new Date())),"","")
  }

  var sendMessageSelectedEntity: MessageEntity = getSelFilterEntity()

  val form = new Form("form")
  form.setOutputMarkupId(true)
  add(form)

  val puarList4M = new ListMultipleChoice[String]("puarList", VarModel.forList(sendMessageSelectedEntity.puarList), puarDBList)
  puarList4M.setOutputMarkupId(true)
  puarList4M.setMaxRows(4)
  form.add(puarList4M)
  val buyersCheckMSCSettings = (MSCompSettings(() => true, () => buyersCheckFlag))
  var buyersCheck = MSAjaxCheckBox("buyerscheck", VarModel(sendMessageSelectedEntity.isBuyers, (bool: Boolean) =>
    {
      sendMessageSelectedEntity.isBuyers = (bool);
      
    }), (target: AjaxRequestTarget) => { removeMsg(target)}, form)(buyersCheckMSCSettings)

    val storesCheckMSCSettings = (MSCompSettings(() => true, () => storesCheckFlag))
  var storeCheck = MSAjaxCheckBox("storescheck", VarModel(sendMessageSelectedEntity.isStore, (bool: Boolean) =>
    {
      sendMessageSelectedEntity.isStore = (bool);

    }), (target: AjaxRequestTarget) => {
      removeMsg(target)
    target.add(stIdCompWmc)
  }, form)(storesCheckMSCSettings)

  val priorityRadioGroup = MSAjaxRadioGroup("priorityRadioGrp", VarModel(sendMessageSelectedEntity.priority, sendMessageSelectedEntity.priority_=), (target: AjaxRequestTarget) => {}, form)

  val priorityRadioBtnLow = MSAjaxRadioButton("priorityRadioBtnLow", VarModel("low"), (target: AjaxRequestTarget) => {}, priorityRadioGroup)
  val priorityRadioBtnMedium = MSAjaxRadioButton("priorityRadioBtnMedium", VarModel("medium"), (target: AjaxRequestTarget) => {}, priorityRadioGroup)
  val priorityRadioBtnHigh = MSAjaxRadioButton("priorityRadioBtnHigh", VarModel("high"), (target: AjaxRequestTarget) => {}, priorityRadioGroup)

  priorityRadioBtnLow.add(new AjaxEventBehavior("onchange") {
    def onEvent(target: AjaxRequestTarget): Unit = {
      log.info("Selected supplier is ..." + sendMessageSelectedEntity.priority)
      if (sendMessageSelectedEntity != null) {
        sendMessageSelectedEntity.priority_=("low")
  removeMsg(target)
        target.add(priorityRadioGroup)

      }
    }
  })
  priorityRadioBtnMedium.add(new AjaxEventBehavior("onchange") {
    def onEvent(target: AjaxRequestTarget): Unit = {
      log.info("Selected supplier is ..." + sendMessageSelectedEntity.priority)
      if (sendMessageSelectedEntity != null) {
        sendMessageSelectedEntity.priority_=("medium")
removeMsg(target)
        target.add(priorityRadioGroup)

      }
    }
  })
  priorityRadioBtnHigh.add(new AjaxEventBehavior("onchange") {
    def onEvent(target: AjaxRequestTarget): Unit = {
      log.info("Selected supplier is ..." + sendMessageSelectedEntity.priority)
      if (sendMessageSelectedEntity != null) {
        sendMessageSelectedEntity.priority_=("high")
removeMsg(target)
        target.add(priorityRadioGroup)

      }
    }
  })

  priorityRadioGroup.setRenderBodyOnly(false)
  priorityRadioGroup.setOutputMarkupId(true)
  form.add(priorityRadioGroup);

  val relaventUntil = new MSRichDateTextField("relevantUntil", VarModel(sendMessageSelectedEntity.relaventUntil, sendMessageSelectedEntity.relaventUntil_=))
  relaventUntil.setOutputMarkupId(true)
  form.add(relaventUntil)

  val headLine = new MSRichGenTextField("headLine", VarModel(sendMessageSelectedEntity.headLine, sendMessageSelectedEntity.headLine_=))
  headLine.setOutputMarkupId(true)
  form.add(headLine)
  val message: TextArea[String] = getTextArea(form, "message", VarModel(sendMessageSelectedEntity.message, sendMessageSelectedEntity.message_=))

  /**
   * To create the text area component.
   */
  def getTextArea[String](container: WebMarkupContainer, wid: java.lang.String, model: IModel[String]): TextArea[String] = {
    var ta = new TextArea(wid, model)
    ta setOutputMarkupId true
    container add ta

    ta.add(new AjaxFormComponentUpdatingBehavior("onkeydown") {
      def onUpdate(target: AjaxRequestTarget) {      
        removeMsg(target)
      }
    })
    ta
  } //end of getTextArea

  val recentPanel = RecentMessagesPanel("recentPanel", this, recentmsglist.toList)
  recentPanel.setOutputMarkupId(true)
  form.add(recentPanel)

  /** OK button of a dialog */
  var okSubmitLink = MSAjaxSubmitLink("ok", form,
    // if no Values are transfered, check if form processing was done - 
    // and have in Mind that F7/F8 use AJAX  (no form processing by default!) 
    (target: AjaxRequestTarget, form: Form[_]) => {    
        doOnExecute(target)     
    },
    (target: AjaxRequestTarget, form: Form[_]) => {})
  form.add(okSubmitLink)

  def doOnExecute = (target: AjaxRequestTarget) => {
    try{
    log.trace("called onExecute")
     var result=0
    var sb=isValidCriteria(sendMessageSelectedEntity)   
    if(sb.isEmpty){    
    sendMessageSelectedEntity.messageId=sendMessageGlue.getSeqValue()
   val jsonObject= sendMessageSelectedEntity.toJsonObject(userPreferedData.fromUser)  
 result = sendMessageGlue.saveMessage(jsonObject, convertToJsonObject(jsonObject))
    }
    sb.foreach { ele =>
      showErrorMsg(ele, target)}  
    dosetTodefaults(sendMessageSelectedEntity)
    if(sb.isEmpty&& result != -1)
    showInfoMsg(getKeyVal("messagesave"), target)
      recentPanel._masterList.clear()
      recentPanel._masterList.++=(recentmsglist)
     if( !recentPanel._masterList.isEmpty)recentPanel.showRecentPanel=true
       target add recentPanel.webmarkup
      target add recentPanel
target.add(stViewCompWmc)
target.add(storeSearch.mainWmc)
 target.add(form)   
    }catch{
      case e:Exception=>log.error("error while executing the execute",e)
    }
}
  /** Cancel button of a dialog */
  val lnk = MSAjaxLink("cancel",
    (target: AjaxRequestTarget) => {  
      target.add(form)   
      removeMsg(target)
      dosetTodefaults(sendMessageSelectedEntity)
       target.add(stViewCompWmc)
      target.add(form)
    },
    (target: AjaxRequestTarget) => {
      showErrorMsg("Messages failed to send ", target)
      target.add(form)
    })
  form.add(lnk)

  def dosetTodefaults(sendMessageSelectedEntity: MessageEntity) = {

    sendMessageSelectedEntity.headLine = ""
    sendMessageSelectedEntity.message = ""
    sendMessageSelectedEntity.relaventUntil = DateUtil.today
    sendMessageSelectedEntity.priority = "low"
    sendMessageSelectedEntity.isBuyers = buyersCheckFlag
    sendMessageSelectedEntity.isStore = storesCheckFlag
    sendMessageSelectedEntity.selStId = stores
     storeSearch.setSelectAllStatus()
    storeSearch.isAllSelected=true
    storeSearch._masterList.foreach(_.isSelected_=(true))
    
  } 
  def convertToJsonObject(json: JsonMessageEntity): String = {
    var gson = new Gson
    var objfrom = new MessageJson()
    objfrom.list_=(json)
    val strst = gson.toJson(json)
    val vt = gson.fromJson(strst, classOf[JsonMessageEntity])
    strst
  }

  /** Responds to Cancel button of a dialog */

  def isValidCriteria(sendMessageSelectedEntity: MessageEntity): ListBuffer[String] = {
    var sb = new ListBuffer[String]()
    if (sendMessageSelectedEntity != null) {
      if (sendMessageSelectedEntity.headLine == null || sendMessageSelectedEntity.headLine.equals("")) {
        getKeyVal("headLinenotempty")
        sb.append(getKeyVal("headLinenotempty"))
      }
      if (sendMessageSelectedEntity.message == null || sendMessageSelectedEntity.message.equals("")) {
        sb.append(getKeyVal("messagenotempty"))
      }
      if (sendMessageSelectedEntity.relaventUntil == null || sendMessageSelectedEntity.relaventUntil.before(DateUtil.today)) {
        sb.append(getKeyVal("releventDaygreater"))
      }
      if(sendMessageSelectedEntity.puarList==null||sendMessageSelectedEntity.puarList.isEmpty){
        sb.append(getKeyVal("noPuarSelected"))
      }
     if(buyersCheckFlag){
       if(!(sendMessageSelectedEntity.isBuyers||sendMessageSelectedEntity.isStore)){
          sb.append(getKeyVal("isStoreOrBuyer"))       
       }
       if(sendMessageSelectedEntity.isStore){   
            if(sendMessageSelectedEntity.selStId==""){
              sb.append(getKeyVal("atleastOneStore"))
            }
          }     
     }else{     
       if(!(sendMessageSelectedEntity.isStore)){
          sb.append(getKeyVal("isStoreOrBuyer"))       
       }
       else{           
            if(sendMessageSelectedEntity.selStId==""){
              sb.append(getKeyVal("atleastOneStore"))
            }         
          }
     }
    }
    sb
  }

  def doSetSelSts(selSts: List[Int]) = {
    sendMessageSelectedEntity.selStIdLi.clear(); sendMessageSelectedEntity.selStIdLi.appendAll(selSts)
    selSts.size match {
      case x if (x == 0) => { sendMessageSelectedEntity.selStId_=(selSts.mkString(",")); vStIdLbl_=(" "); sendMessageSelectedEntity.selStId = sendMessageSelectedEntity.selStId }
      case x if (x == 1) => { sendMessageSelectedEntity.selStId_=(selSts.mkString(",")); vStIdLbl_=(allStores.filter(_.id == selSts.head).head.name); sendMessageSelectedEntity.selStId = sendMessageSelectedEntity.selStId }
      case _             => { sendMessageSelectedEntity.selStId_=(selSts.mkString(",")); vStIdLbl_=("several"); sendMessageSelectedEntity.selStId = sendMessageSelectedEntity.selStId }
    }
  }

  /**
   * To set the selected stores and related info.
   */

  val stIdCompWmc = MSWebMarkupContainer("stIdCompWmc")(MSCompSettings(() => sendMessageSelectedEntity.isStore, () => true))
  stIdCompWmc.setOutputMarkupId(true)
  stIdCompWmc.setOutputMarkupPlaceholderTag(true)
  form.add(stIdCompWmc)

  val storeID = MSRichGenTextField("storeID", VarModel(sendMessageSelectedEntity.selStId, sendMessageSelectedEntity.selStId_=))(MSCompSettings(() => sendMessageSelectedEntity.isStore, () => false))
  storeID.setOutputMarkupId(true)
  stIdCompWmc.add(storeID)


  val showStSearchLnk = MSAjaxLink("showStSearchLnk",
    (target: AjaxRequestTarget) => {
      log.debug("Do show article search")
    },
    (target: AjaxRequestTarget) => {
      log.error("error on call puarLink")
    })
  showStSearchLnk.setOutputMarkupId(true)
  showStSearchLnk.add(new MSLabel("stIDLabel", VarModel(vStIdLbl)))
  stIdCompWmc.add(showStSearchLnk)

  val showStSearchBtn = MSAjaxLink("showStSearchBtn",
    (target: AjaxRequestTarget) => {
      log.debug("Show st search component")
      showStoreView_=(!showStoreView)
      storeSearch.setSelectAllStatus()
      target.add(stViewCompWmc)
    },
    (target: AjaxRequestTarget) => {
      log.debug("Error occurred while doing store search")
    })

  showStSearchBtn.setOutputMarkupId(true)
  stIdCompWmc.add(showStSearchBtn)

  val stViewCompWmc = MSWebMarkupContainer("stViewCompWmc")(MSCompSettings(() => (sendMessageSelectedEntity.isStore && showStoreView), () => true))
  stViewCompWmc.setOutputMarkupId(true)
  stViewCompWmc.setOutputMarkupPlaceholderTag(true)
  form.add(stViewCompWmc)

  val storeSearch = SendMessageStoreSearch("StSearchComp", this)
  storeSearch.setOutputMarkupId(true)
  stViewCompWmc.add(storeSearch)

}

class MessageJson {
  //   @BeanProperty 
  var list: JsonMessageEntity = null
  
}