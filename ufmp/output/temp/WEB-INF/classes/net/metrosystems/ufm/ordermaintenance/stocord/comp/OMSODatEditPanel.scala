package net.metrosystems.ufm.ordermaintenance.stocord.comp

import scala.collection.mutable.HashMap

import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.ajax.form.AjaxFormComponentUpdatingBehavior
import org.apache.wicket.ajax.form.AjaxFormValidatingBehavior
import org.apache.wicket.extensions.ajax.markup.html.modal.ModalWindow
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.request.mapper.parameter.PageParameters

import net.metrosystems.base.util.DateUtil
import net.metrosystems.base.util.StateChangeType
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.RootApp
import net.metrosystems.base.web.RootAppConstants
import net.metrosystems.base.web.component.MSModalWindow
import net.metrosystems.base.web.component.link.MSAjaxLink
import net.metrosystems.base.web.component.link.MSAjaxSubmitLink
import net.metrosystems.base.web.component.panel.MSFilterPanel
import net.metrosystems.base.web.component.textfield.MSRichDateTextField
import net.metrosystems.base.web.component.util.MSAjaxSettings.convert
import net.metrosystems.base.web.component.util.MSCompSettings
import net.metrosystems.base.web.model.VarModel
import net.metrosystems.ufm.ordermaintenance.OMScreen
import net.metrosystems.ufm.ordermaintenance.stocord.entity.OMSOOrderEntity

/**
 * This panel is to create a new cutoff time
 * User will give his input and on clicking a new cuttoff time will be added
 */
class OMSODatEditPanel(id: String, window: MSModalWindow, modalEnty: OMSOOrderEntity, parent: OMSOBasePanel, ms: OMScreen) extends MSFilterPanel(id, window) {

  val isOMDelDayAtMDLSAllow = (RootApp.isOMDelDayAtMDLSAllow == "J")
  var isChange = false
  var isSameDay = true
  var isEnableOk = true
  val form = new Form("EditModalForm")
  add(form)
  def change = isChange
  def same = isSameDay
  def isDistChngReq = (modalEnty.liDistStatus.filter(ord => (ord.equals(RootAppConstants.STATUS_EXP) || ord.equals(RootAppConstants.STATUS_EPR))).size > 0  
      && modalEnty.liDistDelDay.filter(distDate => (modalEnty.delDay.getTime > distDate.getTime() /*|| modalEnty.delDay.getTime < distDate.getTime()*/ || modalEnty.delDay.getTime == distDate.getTime() )).size > 0 && !modalEnty.isGIExists)
  var delDay = new MSRichDateTextField("delDay", VarModel(modalEnty.delDay, modalEnty.delDay_=))
  delDay.setEnabled(true)
  delDay.setOutputMarkupId(true)
  form.add(delDay)

  /**check the delDay valid or not */
  delDay.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    override def onUpdate(target: AjaxRequestTarget) {
      ms.removeMsg(target)
      if (!DateUtil.isPastDate(modalEnty.orgDelDay)) { //need to work on validation     
        if (modalEnty.isDelDateUpdated) {
          checkDelDay(modalEnty, target)
          isSameDay = false
          val result = parent.readGlue.checkvalidDelDateForDC(parent.selFLEnty.get.dcNo.toInt, modalEnty.ordDay, modalEnty.delDay)
          val param = HashMap("nextvaliddate" -> result._2.toString())
          if (result._1.equals("false")) ms.showInfoMsg(ms.getKeyValue("NotValidDate", param), target)
          modalEnty.setChangeType(StateChangeType.UPDATE)
          if (modalEnty.delDay != null && modalEnty.liDistDelDay.filter(distDate => (modalEnty.delDay.getTime <= distDate.getTime())).size>0)
            isChange = true
          else
            isChange = false
        } else {
          if(isDistChngReq){
            isChange = true
            ms.soBtnPnl.enableSaveStatus_=(false)
          }
          isSameDay = true
        }
        if (!isEnableOk) target.add(omEditBtnWmc)
      }

      onExecute(target)
    }
  })

  def checkDelDay(modalEnty: OMSOOrderEntity, target: AjaxRequestTarget) = {

    /* if (DateUtil.isSunday(modalEnty.delDay) && RootApp.isSundayDeliveryDay.toInt != 1) {
      modalEnty.delDay = modalEnty.orgDelDay
      ms.showErrorMsg(ms.getKeyVal("sunisNotDelDay"), target)
    } else if (DateUtil.isSaturday(modalEnty.delDay) && RootApp.isSaturdayDeliveryDay.toInt != 1) {
      modalEnty.delDay = modalEnty.orgDelDay
      ms.showErrorMsg(ms.getKeyVal("satisNotDelDay"), target)
    } else*/ if ((DateUtil.isSameDay(modalEnty.orgDelDay, modalEnty.delDay)) && modalEnty.oldDelDay != null) {
      modalEnty.oldDelDay_=(modalEnty.orgDelDay)
      ms.soBtnPnl.enableSaveStatus_=(true)
    } else if (modalEnty.delDay.getTime < DateUtil.today.getTime()) {
      modalEnty.delDay = DateUtil.today
      modalEnty.oldDelDay_=(modalEnty.orgDelDay)
      ms.soBtnPnl.enableSaveStatus_=(true)
    } else if (modalEnty.delDay.getTime >= DateUtil.today.getTime()) {
      modalEnty.oldDelDay_=(modalEnty.orgDelDay)
      ms.soBtnPnl.enableSaveStatus_=(true)
    }
    target.add(delDay)
  }

  val rel1Setting = MSCompSettings(() => { true }, () => { true })

  /**
   * To respond OK button
   */

  var cancelButton = MSAjaxSubmitLink("cancel", form,
    (target: AjaxRequestTarget, form: Form[_]) => {
      onAbort(target)
    },
    (target: AjaxRequestTarget, form: Form[_]) => {})(rel1Setting)

  cancelButton.setOutputMarkupId(true)
  cancelButton.setOutputMarkupPlaceholderTag(true)

  def saveEnable = {
    var bol =  if(isDistChngReq &&same){true}else if (change && !same) true
    else if (!change && isDistChngReq) false
    else if (!same) true
    else false
    bol
  }

  var okButtonEnable = MSAjaxSubmitLink("ok", form,
    (target: AjaxRequestTarget, form: Form[_]) => {
      onSave(target)
    },
    (target: AjaxRequestTarget, form: Form[_]) => {})(MSCompSettings(() => { (saveEnable) }, () => { (saveEnable) }))

  var okButtonDisable = MSAjaxSubmitLink("ok_disable", form,
    (target: AjaxRequestTarget, form: Form[_]) => {
      doDisableFunc(target) 
    },
    (target: AjaxRequestTarget, form: Form[_]) => {})(MSCompSettings(() => { !saveEnable }, () => { false }))

  okButtonDisable.setOutputMarkupId(true)
  okButtonDisable.setOutputMarkupPlaceholderTag(true)
  okButtonEnable.setOutputMarkupId(true)
  okButtonEnable.setOutputMarkupPlaceholderTag(true)

  form.add(okButtonEnable)
  form.add(okButtonDisable)
  form.add(cancelButton)

  f7FocusComp = delDay

  def onSave = (target: AjaxRequestTarget) => {
    try {
      log.trace("...called onExecute")
      if (true) {
        (modalEnty.linkedOrdnrs.size > 0) match {
          case true => modalEnty.linkedOrdnrs.foreach(ordNr => {
            val ordOpt = ms.soPnl.ordList.groupBy(_.ordNo).get(ordNr.toInt)
            ordOpt match { case Some(x) => { val refOrd = ordOpt.get.head; refOrd.delDay_=(modalEnty.delDay); refOrd.oldDelDay_=(modalEnty.oldDelDay); refOrd.isDeleteDist_=(modalEnty.isDeleteDist); refOrd.setChangeType(StateChangeType.UPDATE) } case None => }
          })
          case false => /*Nothing **/
        }
        window.close(target)
        target.add(ms.soPnl.ordWmc)
        target.add(ms.soBtnPnl.wmc)
      }
    } catch {
      case e: Throwable => log.error("onSave failed, due to ", e)
    }

  }

  def onExecute = (target: AjaxRequestTarget) => {
    try {
      log.trace("...called onExecute")
      if (isDistChngReq && (isChange == false)) {
        isEnableOk = false
        target.add(omEditBtnWmc)
        if (isOMDelDayAtMDLSAllow) ms.showInfoMsg(ms.getKeyVal("delDayUpdateEffectsDist"), target)
        else ms.showInfoMsg(ms.getKeyVal("delDayUpdateNtPossible"), target)
        target.add(okButtonEnable)
        target.add(okButtonDisable)
        target.add(cancelButton)
        target.add(omEditBtnWmc)
        //  target.add(form)
      } else if (!modalEnty.isDelDateUpdated && !isDistChngReq) {
        ms.showErrorMsg(ms.getKeyVal("delDayNtchanged"), target)
        target.add(okButtonEnable)
        target.add(okButtonDisable)
        target.add(cancelButton)
        target.add(omEditBtnWmc)
      } else if (isDistChngReq && (isChange == true)) {
        isEnableOk = false
        target.add(okButtonEnable)
        target.add(okButtonDisable)
        target.add(cancelButton)
        target.add(omEditBtnWmc)
        target.add(form)
        if (isOMDelDayAtMDLSAllow) ms.showInfoMsg(ms.getKeyVal("delDayUpdateEffectsDist"), target)
        else ms.showInfoMsg(ms.getKeyVal("delDayUpdateNtPossible"), target)
      } else if (!isDistChngReq) {
        isEnableOk = true
        target.add(okButtonEnable)
        target.add(okButtonDisable)
        target.add(cancelButton)
        target.add(omEditBtnWmc)
        target.add(form)
      }
    } catch {
      case e: Throwable => log.error("onChange failed, due to ", e)
    }
  } //end of onExecute

  val doErrorFunc = (target: AjaxRequestTarget) => { log.debug("********Error occurred in OM Screen***********") }
  val doDisableFunc = (target: AjaxRequestTarget) => { log.debug("This link is disabled") }

  val omEditBtnWmc = new WebMarkupContainer("btnWmc")
  omEditBtnWmc.setOutputMarkupId(true)
  omEditBtnWmc.setOutputMarkupPlaceholderTag(true)
  form.add(omEditBtnWmc)

  /**
   * delete and changeDelDay buttons are disable due to this delivery day update functionality is not yet  ready in MDLS side
   *  This buttons will be enabled in future releases
   *  Now delivery day update is possible for only Stock orders which have no distributions
   *  to control this field enable or disable , a new C02 parameter is introduced i.e EXPORT_OM_DEL_DAY_EXT_MDLS
   */

  val deleteDisable = MSAjaxLink("delete_Disable", doDisableFunc, doErrorFunc, omEditBtnWmc, toolTip = ms.getKeyVal("deleteDist"))(MSCompSettings(() => !(isOMDelDayAtMDLSAllow && isDistChngReq), () => false))
  val delete = MSAjaxLink("delete", doDelProcess, doErrorFunc, omEditBtnWmc, toolTip = ms.getKeyVal("deleteDist"))(MSCompSettings(() => (isOMDelDayAtMDLSAllow && isDistChngReq), () => (isOMDelDayAtMDLSAllow && isDistChngReq)))

  val changeDelDayDisable = MSAjaxLink("toSD_Disable", doDisableFunc, doErrorFunc, omEditBtnWmc, toolTip = ms.getKeyVal("updtDist"))(MSCompSettings(() => !(isOMDelDayAtMDLSAllow && isDistChngReq), () => false))
  val changeDelDay = MSAjaxLink("toSD", doSDProcess, doErrorFunc, omEditBtnWmc, toolTip = ms.getKeyVal("updtDist"))(MSCompSettings(() => (isOMDelDayAtMDLSAllow && isDistChngReq), () => (isOMDelDayAtMDLSAllow && isDistChngReq)))

  /**
   * To respond delete button
   */

  def doDelProcess = (target: AjaxRequestTarget) => {
    try {
      log.trace("...called doDelProcess")
      ms.removeMsg(target)
      modalEnty.isDeleteDist_=(true)
      window.close(target)
      target.add(ms.soPnl.ordWmc)
      target.add(ms.soBtnPnl.wmc)
    } catch { case e: Throwable => log.error("", e) }
  }

  /**
   * To respond SDProcess button
   */

  def doSDProcess = (target: AjaxRequestTarget) => {
    try {
      log.trace("...called doSDProcess")
      ms.removeMsg(target)
      parent.isOtherChangesExist(target, modalEnty) match {
        case true => ms.showInfoMsg("Please save the previours changes .. ", target)
        case false => {
          val submitParameters = new PageParameters(ms.pageParameters)
          val stasFilter = ms.pageParameters.get("isSTASFilter").toBoolean()
          if (stasFilter) {
            ms.pageParameters.set("paramSelStNos", ms.allStores.map(_.id.toString()).toList.mkString(","))
            ms.pageParameters.set("isFromfilter", "false")
          }
          ms.rootSession.capture.put(ms.rootSession.sel_om_filter, submitParameters)
        //  ms.pageParameters.set("paramOmFilter", submitParameters)
          ms.pageParameters.set("paramOrderType", RootAppConstants.STOC_DIST_TYP_UI)
          ms.pageParameters.set("paramOrderDay", null)
          ms.pageParameters.set("paramArtSelect", RootAppConstants.ONLY_ORD)
          ms.pageParameters.set("paramOrderView", RootAppConstants.STOC_DIST_TYP_UI)
          ms.pageParameters.set("isFromfilter", "false")
          var ordNrs = modalEnty.ordNo + ""
          if (modalEnty.linkedOrdnrs.size > 0) ordNrs = ordNrs + "," + modalEnty.linkedOrdnrs.mkString(",")
          ms.pageParameters.set("paramOrdNos", ordNrs)
          ms.pageParameters.set("isFromStockOrdView", "true")
          ms.pageParameters.set("newStockOrdDelDay", if (modalEnty.delDay == null) "" else RootApp.dateFormat format modalEnty.delDay toString)
          if (modalEnty.delDay != null) ms.pageParameters.set("paramDelDayUntil", RootApp.dateFormat format modalEnty.delDay toString)
          setResponsePage(classOf[OMScreen], ms.pageParameters)
          log.debug("...called doSDProcess")
        }
      }

    } catch { case e: Throwable => log.error("Navigation from Stock order to Stock Distribution : ", e) }
  }

  def onAbort = (target: AjaxRequestTarget) => {
    log.trace("...called onAbort")
    ms.removeMsg(target)
    modalEnty.delDay = ms.tempModalOrdEnty.delDay
    window.close(target)
  }

  window.setCloseButtonCallback(new ModalWindow.CloseButtonCallback() {
    def onCloseButtonClicked(target: AjaxRequestTarget) = {
      ms.removeMsg(target)
      modalEnty.delDay = ms.tempModalOrdEnty.delDay
      true
    }
  })

  /*
  * Start Form processing via Ajax ... . 
  * be sure that all FormComponents are already added to the form!!! 
  */
  AjaxFormValidatingBehavior.addToAllFormComponents(form, "onblur");

  override def onInitialize() {
    super.onInitialize()
    ms.tempModalOrdEnty = OMSOOrderEntity(modalEnty.ordNo, modalEnty.ordType, modalEnty.ordDay, modalEnty.delDay, modalEnty.suppNo, modalEnty.suppName, modalEnty.dcNo, modalEnty.tid, modalEnty.projectId, modalEnty.ordStatus, modalEnty.isSelected)
  } //end of onInitialize

}// end of OMSODatEditPanel  class 