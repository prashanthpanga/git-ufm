package net.metrosystems.ufm.ordermaintenance.xdock.comp

import scala.annotation.serializable
import scala.collection.JavaConversions.bufferAsJavaList
import scala.collection.mutable.ListBuffer
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.extensions.ajax.markup.html.modal.ModalWindow
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.markup.html.panel.Panel
import org.apache.wicket.markup.repeater.data.ListDataProvider
import net.metrosystems.ufm.ordermaintenance.OMScreen
import net.metrosystems.ufm.ordermaintenance.xdock.entity.OMXDArticleEntity
import net.metrosystems.ufm.ordermaintenance.xdock.entity.OMXDDCDeldayHolidayEntity
import net.metrosystems.base.web.component.image.TrafficLight
import org.apache.wicket.markup.repeater.data.DataView
import net.metrosystems.base.util.DateUtil
import java.sql.Timestamp
import org.apache.wicket.markup.repeater.Item
import net.metrosystems.base.web.component.wmc.MessageWmc
import net.metrosystems.base.web.component.label.MSLabel
import net.metrosystems.base.web.model.VarModel
import net.metrosystems.base.web.component.textfield.MSRichDateTextField
import net.metrosystems.base.web.component.link.MSAjaxSubmitLink
import net.metrosystems.base.web.component.link.MSAjaxLink
import net.metrosystems.ufm.ordermaintenance.entity.OMFilterEntity
import org.apache.wicket.request.mapper.parameter.PageParameters
import org.apache.wicket.ajax.form.AjaxFormComponentUpdatingBehavior
import net.metrosystems.base.web.component.util.MSCompSettings
import net.metrosystems.base.util.UFMLogger.log

class OMXDDCDeldayHolidayPanel(id: String, modal: ModalWindow, var masterList: List[OMXDDCDeldayHolidayEntity],
                               selArtEnty: OMFilterEntity, ms: OMScreen, submitParameters: PageParameters, targetmain: AjaxRequestTarget) extends Panel(id) {
  val dateFormat = ms.rootSession.dateFormat

  var okFlag=true
  val pageSize=5
 var deldayDcNoList:ListBuffer[(Int,String)]=new ListBuffer[(Int,String)]()
        if(masterList!=null){
          masterList.foreach { ele=> (
              deldayDcNoList.+=((ele.dcNo,dateFormat.format(ele.recalculatedDelday) toString)
                  ))}
        }

  var unchangedDate:java.util.Date= new java.util.Date
   var delday=""
  if(masterList!=null){
   unchangedDate= masterList.head.recalculatedDelday
   delday=masterList.head.delday
  }
  val _masterList: ListBuffer[OMXDDCDeldayHolidayEntity] = new ListBuffer[OMXDDCDeldayHolidayEntity]()
  val _masterListForHeader: ListBuffer[OMXDDCDeldayHolidayEntity] = new ListBuffer[OMXDDCDeldayHolidayEntity]()
var errorList:ListBuffer[String]=new ListBuffer[String]()
if(masterList!=null && masterList.length>1){
  _masterList.++=:(masterList.filter { ele => (ele.changed) }.sortWith((a, b) => (if (a.dcNo > b.dcNo) true else false)))
  _masterListForHeader.+=(OMXDDCDeldayHolidayEntity(0,masterList.head.delday,masterList.head.recalculatedDelday,false)) 
}else{
  _masterList.++=:(masterList.sortWith((a, b) => (if (a.dcNo > b.dcNo) true else false)))
  _masterListForHeader.++=:(masterList.sortWith((a, b) => (if (a.dcNo > b.dcNo) true else false)))
}
  
  val form = new Form("form")
  form.setOutputMarkupId(true)
  add(form)

  val webmarkup = new WebMarkupContainer("wmc") {
    override protected def onConfigure() = {
      setVisibilityAllowed(true)
    }
  } //end of btnwmc  
  webmarkup.setOutputMarkupId(true)
  webmarkup.setOutputMarkupPlaceholderTag(true)
  def ldv: ListDataProvider[OMXDDCDeldayHolidayEntity] = new ListDataProvider[OMXDDCDeldayHolidayEntity](_masterList)
  def forHeader: ListDataProvider[OMXDDCDeldayHolidayEntity] = new ListDataProvider[OMXDDCDeldayHolidayEntity](_masterListForHeader)
  var puarDataViewforDate = new DataView[OMXDDCDeldayHolidayEntity]("bwmc", forHeader) {
    @Override
    def populateItem(item: Item[OMXDDCDeldayHolidayEntity]) {
      val webmarkup4Chdeday = new MessageWmc("rwmc", item)
      webmarkup4Chdeday.setOutputMarkupId(true)
      item add webmarkup4Chdeday
      val recentMessageEntity = item.getModelObject()
      var dcnumber="DC"
      if(recentMessageEntity.dcNo!=0){
        dcnumber=recentMessageEntity.dcNo.toString()       
      }
      webmarkup4Chdeday.add(new MSLabel("dcNo", VarModel(dcnumber)))
      webmarkup4Chdeday.add(new MSLabel("delDay", VarModel(recentMessageEntity.delday)))
      item add webmarkup4Chdeday
    }
  }
  puarDataViewforDate.setOutputMarkupId(true)
  puarDataViewforDate.setItemsPerPage(pageSize)
  var puarDataView = new DataView[OMXDDCDeldayHolidayEntity]("bcwmc", ldv) {
    @Override
    def populateItem(item: Item[OMXDDCDeldayHolidayEntity]) {
      val webmarkup4Chdeday = new MessageWmc("bcrwmc", item)
      webmarkup4Chdeday.setOutputMarkupId(true)
      item add webmarkup4Chdeday
      val recentMessageEntity = item.getModelObject()
      webmarkup4Chdeday.add(new MSLabel("cdcNo", VarModel(recentMessageEntity.dcNo)))
      var delDayEdit = MSRichDateTextField("cdelday", VarModel(recentMessageEntity.recalculatedDelday, recentMessageEntity.recalculatedDelday_=))
      webmarkup4Chdeday.add(delDayEdit)
      item add webmarkup4Chdeday

      delDayEdit.add(new AjaxFormComponentUpdatingBehavior("onchange") {
        override def onUpdate(target: AjaxRequestTarget) {
          ms.removeMsg(target)
          okFlag = true
          recentMessageEntity.submitbutton = true
          errorList.clear()
          log.debug(" the changed dc delday is:" + recentMessageEntity.recalculatedDelday)
          if (recentMessageEntity.recalculatedDelday.after(selArtEnty.delDayFrom)) {
            ms.showErrorMsg(ms.getKeyVal("DelDatShouldLessthanSidDelDate"), target)
            okFlag = false
            recentMessageEntity.submitbutton = false
            errorList.+=(ms.getKeyVal("DelDatShouldLessthanSidDelDate"))
          }

          if (selArtEnty.ordDay.after(recentMessageEntity.recalculatedDelday)) {
            ms.showErrorMsg(ms.getKeyVal("DelDatShouldLessthanOrdDate"), target)
            okFlag = false
            recentMessageEntity.submitbutton = false
            errorList.+=(ms.getKeyVal("DelDatShouldLessthanOrdDate"))
          }
              /*UFM-497*/
          if (selArtEnty.isNewDist) {
            if (okFlag && submitbuttonState.length > 0) {
              errorList.clear()
              if (submitbuttonState.filter(_.recalculatedDelday.after(selArtEnty.delDayFrom)).length > 0) {
                ms.showErrorMsg(ms.getKeyVal("DelDatShouldLessthanSidDelDate"), target)
                errorList.+=(ms.getKeyVal("DelDatShouldLessthanSidDelDate"))
              }

              if (submitbuttonState.filter(x => (selArtEnty.delDayFrom.after(x.recalculatedDelday))).length > 0) {
                ms.showErrorMsg(ms.getKeyVal("DelDatShouldLessthanOrdDate"), target)
                errorList.+=(ms.getKeyVal("DelDatShouldLessthanOrdDate"))
              }
            }
          }
          target.add(okSubmitLink)
        }
      })
      
    }
  }
  puarDataView.setOutputMarkupId(true)
  puarDataView.setItemsPerPage(pageSize)
  webmarkup.add(puarDataViewforDate)
  webmarkup.add(puarDataView)
    /*UFM-497*/
  var okSubmitLinkMSCSettings: MSCompSettings=null
  def submitbuttonState=_masterList.filter(!_.submitbutton)
  if(!selArtEnty.isNewDist){ 
    okSubmitLinkMSCSettings = (MSCompSettings(() => true, () => okFlag))
   }else{
      okSubmitLinkMSCSettings = (MSCompSettings(() => true, () => submitbuttonState.length==0))
   }

  /** OK button of a dialog */
    var okSubmitLink = MSAjaxLink("ok",
    (target: AjaxRequestTarget) => {
      log.debug("the dc delday changed dc delivery date are :"+_masterList.head.dcNo + ";" + _masterList.head.delday + ";" + DateUtil.formatDate(_masterList.head.recalculatedDelday))
         doOnExecute(target)
    },
    (target: AjaxRequestTarget) => {
      
    })(okSubmitLinkMSCSettings)
    
    def doOnExecute(target:AjaxRequestTarget)={
    if(errorList.isEmpty){
    submitParameters.set("deldayDcNo", dateFormat.format(_masterList.head.recalculatedDelday) toString)
    var deldayDcNosList:ListBuffer[(Int,String)]=new ListBuffer[(Int,String)]()
    _masterList.foreach { ele=> (if (ele.changed)deldayDcNosList.+=((ele.dcNo,dateFormat.format(ele.recalculatedDelday) toString)))}
    masterList.foreach { ele=> (if (!ele.changed)deldayDcNosList.+=((ele.dcNo,dateFormat.format(ele.recalculatedDelday) toString)))}
    if(deldayDcNosList.distinct.length>1)
    submitParameters.set("deldayDcNos", deldayDcNosList.distinct.mkString(";"))
    ms.yellowPanel.isModalEnabled = false
      target.add(ms.getYellowPanel.modalpanel)
      val url = urlFor(classOf[OMScreen], submitParameters)
      modal.close(target)
      target.appendJavaScript("window.location='" + url + "';") 
    }
  }
  /** Cancel button of a dialog */
  val lnk = MSAjaxLink("cancel",
    (target: AjaxRequestTarget) => {
      // onAbort(target)
      log.debug("cancel button clicked  the dc Deldate on unchanged date:"+unchangedDate)
      submitParameters.set("deldayDcNo", dateFormat.format(unchangedDate) toString)
        if(deldayDcNoList.distinct.length>1)
    submitParameters.set("deldayDcNos", deldayDcNoList.distinct.mkString(";"))

      ms.yellowPanel.isModalEnabled = false
      target.add(ms.getYellowPanel.modalpanel)
      val url = urlFor(classOf[OMScreen], submitParameters)
      modal.close(target)
      target.appendJavaScript("window.location='" + url + "';")
      target.add(form)
    },
    (target: AjaxRequestTarget) => {
      
    })
  webmarkup.add(lnk)

  webmarkup.add(okSubmitLink)

  form.add(webmarkup)

}