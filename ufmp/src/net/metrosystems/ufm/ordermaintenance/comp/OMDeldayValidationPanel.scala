package net.metrosystems.ufm.ordermaintenance.comp

import scala.annotation.serializable
import scala.collection.JavaConverters.seqAsJavaListConverter
import scala.collection.immutable.List
import scala.collection.mutable.ListBuffer
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.ajax.form.AjaxFormComponentUpdatingBehavior
import org.apache.wicket.extensions.ajax.markup.html.modal.ModalWindow
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.markup.html.panel.Panel
import org.apache.wicket.markup.repeater.Item
import org.apache.wicket.markup.repeater.data.DataView
import org.apache.wicket.markup.repeater.data.ListDataProvider
import org.apache.wicket.request.mapper.parameter.PageParameters
import net.metrosystems.base.util.DateUtil
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.component.link.MSAjaxLink
import net.metrosystems.base.web.component.link.MSAjaxSubmitLink
import net.metrosystems.base.web.component.textfield.MSRichDateTextField
import net.metrosystems.base.web.component.util.MSAjaxSettings.convert
import net.metrosystems.base.web.component.util.MSCompSettings
import net.metrosystems.base.web.component.wmc.MessageWmc
import net.metrosystems.base.web.model.VarModel
import net.metrosystems.ufm.ordermaintenance.OMScreen
import net.metrosystems.ufm.ordermaintenance.entity.OMDeldayValidationEntity
import net.metrosystems.ufm.ordermaintenance.entity.OMFilterEntity
import net.metrosystems.ufm.ordermaintenance.OMFilterPanel
import java.util.Date
import net.metrosystems.ufm.suppliercommunication.entity.common.SCCommonUtil
import net.metrosystems.base.web.RootApp
import net.metrosystems.base.web.RootWebpage
import net.metrosystems.ufm.dsd.entity.DSDOrdSelFilterEntity
import net.metrosystems.ufm.dsd.comp.DSDOrdFilterPanel
import net.metrosystems.base.web.component.radio.MSAjaxRadioGroup
import net.metrosystems.base.web.component.radio.MSAjaxRadioButton
import org.apache.wicket.ajax.AjaxEventBehavior


class OMDeldayValidationPanel(id: String, modal:ModalWindow, var masterList: List[OMDeldayValidationEntity],
                              ordDay:Date,delDay:Date, ms: RootWebpage, targetmain: AjaxRequestTarget,mso:OMFilterPanel,
                              sqsEntity: OMFilterEntity,dsd:DSDOrdSelFilterEntity,isFromOM:Boolean,dsdP:DSDOrdFilterPanel) extends Panel(id) {

  val dateFormat = ms.rootSession.dateFormat
  var okFlag = true
  val pageSize = 5
  val realholidays=RootApp.holidayList
  lazy val actualParamConfig = SCCommonUtil.getSteeringAndOrdRptsParams()
  

  var unchangedDate: java.util.Date = new java.util.Date
  if (masterList != null) {
    unchangedDate = masterList.head.recalculatedDelday
  }
  var osDeldaychng: Boolean = false
  
  var errorList: ListBuffer[String] = new ListBuffer[String]()
  val form = new Form("deldayvalForm")
  form.setOutputMarkupId(true)
  add(form)

  val webmarkup = new WebMarkupContainer("wmc") {
    override protected def onConfigure() = {
      setVisibilityAllowed(true)
    }
  }
  def ldv: ListDataProvider[OMDeldayValidationEntity] = new ListDataProvider[OMDeldayValidationEntity](masterList.asJava)
  var puarDataView = new DataView[OMDeldayValidationEntity]("bcwmc", ldv) {
    @Override
    def populateItem(item: Item[OMDeldayValidationEntity]) {
      val webmarkup4Chdeday = new MessageWmc("bcrwmc", item)
      webmarkup4Chdeday.setOutputMarkupId(true)
      item add webmarkup4Chdeday
      val recentMessageEntity = item.getModelObject()

      val omGroup = MSAjaxRadioGroup("bodyRadioGrp", VarModel(recentMessageEntity.isSelect, recentMessageEntity.isSelect_=), (target: AjaxRequestTarget) => {}, webmarkup4Chdeday)

      val RadioBtntrue = MSAjaxRadioButton("givenDelDatebody", VarModel("1"), (target: AjaxRequestTarget) => {}, omGroup)
      var delDayEdit1 = MSRichDateTextField("givenDelDatetxt", VarModel(recentMessageEntity.delday, recentMessageEntity.delday_=))(MSCompSettings(() => true, () => false))
      omGroup.add(delDayEdit1)

      val RadioBtnfalse = MSAjaxRadioButton("calDelDatebody", VarModel("2"), (target: AjaxRequestTarget) => {}, omGroup)
      var delDayEdit = MSRichDateTextField("omdelday", VarModel(recentMessageEntity.recalculatedDelday, recentMessageEntity.recalculatedDelday_=))
      omGroup.add(delDayEdit)

      webmarkup4Chdeday.add(omGroup);
      item add webmarkup4Chdeday

      RadioBtntrue.add(new AjaxEventBehavior("onchange") {
        def onEvent(target: AjaxRequestTarget): Unit = {
          log.info("Selected delday is ..." + recentMessageEntity.toString())
          if (recentMessageEntity != null) {
            recentMessageEntity.isSelect_=("1")
          }
        }
      })
      RadioBtnfalse.add(new AjaxEventBehavior("onchange") {
        def onEvent(target: AjaxRequestTarget): Unit = {
          log.info("Selected delday is ..." + recentMessageEntity.toString())
          if (recentMessageEntity != null) {
            recentMessageEntity.isSelect_=("2")
          }
        }
      })

      delDayEdit.add(new AjaxFormComponentUpdatingBehavior("onchange") {
        override def onUpdate(target: AjaxRequestTarget) {
          ms.removeMsg(target)
          okFlag = true
          errorList.clear()
          log.debug(" the changed delday is:" + recentMessageEntity.recalculatedDelday)
          var result: Date = null
          result = recentMessageEntity.recalculatedDelday
          if (!DateUtil.isSameDay(unchangedDate, DateUtil.toSqlDate(recentMessageEntity.recalculatedDelday))) { osDeldaychng = true }
          if (isFromOM && osDeldaychng && (sqsEntity.isOSChk)) {
            mso.mainpage.isOrderSchemaBtnDis = false
            mso.mainpage.isOrderSchemaBtnEnable = false
            mso.mainpage.isOrderSchemaBtnValDis = false
            mso.mainpage.isOrderSchemaBtnValEnable = true
            sqsEntity.isOSChk = false
            osDeldaychng = false
          }
          if (isFromOM && ordDay.after(recentMessageEntity.recalculatedDelday) && ((sqsEntity.isRushType && sqsEntity.isNewDist) || (sqsEntity.isStocDistType && sqsEntity.isNewDist))) {
            var newdate = delDay
            recentMessageEntity.recalculatedDelday = (delDay)
            target.add(delDayEdit)
            target.add(updateLink)
          }
          if (isFromOM) { target.add(mso.osBtnwmc) }
          target.add(updateLink)
          ms.removeMsg(target)
        }
      })
    }
  }
  puarDataView.setOutputMarkupId(true)
  puarDataView.setItemsPerPage(pageSize)
  webmarkup.add(puarDataView)
  val updateLinkMSCSettings = (MSCompSettings(() => true, () => okFlag))

  /** OK button of a dialog */
  val updateLink = MSAjaxLink("update",
    (target: AjaxRequestTarget) => {
      log.debug("the store delday changed delivery date are :" + masterList.head.delday + ";" + DateUtil.formatDate(masterList.head.recalculatedDelday))
      doOnExecute(target)
      if( isFromOM){
         target add mso.mainpage.yellowPanel.modalpanel.delDayFrom
         target add mso.mainpage.yellowPanel.modalpanel.osBtnwmc
      }else
      target.add(dsdP.delDay)
      modal.close(target)
    },
    (target: AjaxRequestTarget) => {})(updateLinkMSCSettings)

  def doOnExecute(target: AjaxRequestTarget) = {
    if (errorList.isEmpty) {
      if (isFromOM) {
        if (masterList.head.isSelect == "2") {
          sqsEntity.delDayFrom = DateUtil.formatCurrDate(masterList.head.recalculatedDelday)
          if (sqsEntity.isOSChk) {
            mso.mainpage.isOrderSchemaBtnDis = false
            mso.mainpage.isOrderSchemaBtnEnable = false
            mso.mainpage.isOrderSchemaBtnValDis = true
            mso.mainpage.isOrderSchemaBtnValEnable = false
            sqsEntity.isOSChk = false
          } else if (mso.mainpage.isOrderSchemaBtnEnable || mso.mainpage.isOrderSchemaBtnValDis || mso.mainpage.isOrderSchemaBtnValEnable) {
            mso.mainpage.isOrderSchemaBtnDis = false
          }
        } else if (masterList.head.isSelect == "1") {
          sqsEntity.delDayFrom = masterList.head.delday
          if (sqsEntity.isOSChk) {
            mso.mainpage.isOrderSchemaBtnDis = false
            mso.mainpage.isOrderSchemaBtnEnable = false
            mso.mainpage.isOrderSchemaBtnValDis = false
            mso.mainpage.isOrderSchemaBtnValEnable = true
            sqsEntity.isOSChk = false
          } else if (mso.mainpage.isOrderSchemaBtnEnable || mso.mainpage.isOrderSchemaBtnValDis || mso.mainpage.isOrderSchemaBtnValEnable) {
            mso.mainpage.isOrderSchemaBtnDis = false
          }
        }
      } else {
        if (masterList.head.isSelect == "2") {
          dsd.delDay = masterList.head.recalculatedDelday
        } else if (masterList.head.isSelect == "1") {
          dsd.delDay = masterList.head.delday
        }
      }
    }
  }

  val keepLink = MSAjaxLink("keep",
    (target: AjaxRequestTarget) => {
      log.debug("keep button clicked the Deldate on unchanged date:" + unchangedDate)
      
       modal.close(target)
    },
    (target: AjaxRequestTarget) => {})

  webmarkup.add(keepLink)
  webmarkup.add(updateLink)
  form.add(webmarkup)

} // end of OMDeldayValidationPanel