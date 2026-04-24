package net.metrosystems.ufm.ordermaintenance.comp

import net.metrosystems.base.web.component.textfield.MSRichGenTextField
import net.metrosystems.base.web.model.VarModel
import org.apache.wicket.markup.html.form.Form
import net.metrosystems.base.web.component.link.MSAjaxSubmitLink
import net.metrosystems.base.web.component.link.MSAjaxLink
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.request.mapper.parameter.PageParameters
import net.metrosystems.ufm.storequantities.StoreQtyScreen
import org.apache.wicket.ajax.form.AjaxFormValidatingBehavior
import net.metrosystems.base.web.component.MSModalWindow
import net.metrosystems.base.web.component.panel.MSFilterPanel
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.component.label.MSLabel
import scala.collection.mutable.ListBuffer
import org.apache.wicket.markup.html.form.DropDownChoice
import org.apache.wicket.markup.html.panel.Panel
import org.apache.wicket.extensions.ajax.markup.html.modal.ModalWindow
import net.metrosystems.base.web.component.link.MSAjaxSubmitLink
import org.apache.wicket.markup.html.WebMarkupContainer
import net.metrosystems.ufm.storequantities.StoreQtyValidation
import net.metrosystems.base.web.session.UserPrefFilterEntity
import scala.collection.JavaConversions.asScalaSet
import org.apache.wicket.ajax.form.AjaxFormComponentUpdatingBehavior
import scala.collection.JavaConversions.bufferAsJavaList
import scala.collection.JavaConversions.mapAsScalaMap
import net.metrosystems.ufm.ordermaintenance.OMFilterPanel
import net.metrosystems.ufm.ordermaintenance.OMScreen
import net.metrosystems.ufm.ordermaintenance.entity.OMFilterEntity
import net.metrosystems.ufm.common.masterdata.AssortmentEntity
import scala.collection.mutable.ArrayBuffer


/**
 * @author phaneendra.pappu
 */
class OMFilterSavePanel(id: String, modal: ModalWindow, omEntity: OMFilterEntity, mainPage: OMScreen, omfp: OMFilterPanel) extends Panel(id) {
  // val validate = new StoreQtyValidation(mainPage)
  var isFromOK = false
  val omform = new Form("sqpform")
  omform.setOutputMarkupId(true)
  add(omform)
  val wmc = new WebMarkupContainer("wmc")
  wmc.setOutputMarkupId(true)
  omform.add(wmc)

  val filterName = new MSRichGenTextField("filterName", VarModel(omEntity.savedFilter, omEntity.savedFilter_=))
  filterName.setOutputMarkupId(true)
  omform.add(filterName)
  wmc.add(filterName)

  var okButton = MSAjaxSubmitLink("ok", omform,
    (target: AjaxRequestTarget, form: Form[_]) => {
      var sbRes = isValidFilterSaveName(omEntity)
      if (sbRes == null) {
        isFromOK = true
        onExecute(target)
      } else {
        mainPage.showErrorMsg(sbRes.toString(), target)
        modal.close(target)
      }
    },
    (target: AjaxRequestTarget, form: Form[_]) => {})
  wmc.add(okButton)

  val lnk2 = MSAjaxLink("cancel",
    (target: AjaxRequestTarget) => {
      modal.close(target)
    },
    (target: AjaxRequestTarget) => {
      onAbort(target)
    })
  wmc.add(lnk2)

  def onAbort = (target: AjaxRequestTarget) => {
    log.trace("called onExecute")
    target.add(getPage())
    modal.close(target)
  }

  /** onExecute called when F7 is pressed*/
  def onExecute = (target: AjaxRequestTarget) => {
    log.trace("called onExecute")
    if (isFromOK)
      doOnExecute(target)

  } //end of onExecute 

  def doOnExecute = (target: AjaxRequestTarget) => {
    log.trace("called onExecute")
    /** if F8 shall be limited to execute only when modal is shown ... */
    if (modal.isShown()) {
      log.debug("called F8 with modal ...")
      try {
        var sbRes: StringBuffer = null
        var omfEntity = OMFilterEntity(omEntity.puar, omEntity.assortment, "", omEntity.dcNo, omEntity.ordDay, omEntity.delDayFrom, omEntity.delDayUntil, omEntity.ordNos, omEntity.suppNos, omEntity.suppName, omEntity.artNos, omEntity.sgNr, omEntity.subSysNr, omEntity.artDesc, omEntity.merGroupId, omEntity.isrecievedOrders, omEntity.selStId, new ArrayBuffer(), omEntity.isNewDist, omEntity.supNo, omEntity.supName, omEntity.orderView)
        omfEntity.disOrdTyp_=(omEntity.disOrdTyp); omfEntity.isNewDist_=(omEntity.isNewDist)
        omfEntity.isPreferredSt = (omEntity.isPreferredSt)
        omfEntity.savedFilter = (omEntity.savedFilter)
        omfEntity.splitOrdAllowed = (omEntity.splitOrdAllowed)
        omfEntity.artSelect = (omEntity.artSelect)
        omfEntity.prmBC_=(omEntity.prmBC)
        if(omEntity.isRushType && omEntity.isNewDist)omfEntity.dcNos_=(omEntity.dcNos)
        omfEntity.isOrderSchemaBtnDis_=(mainPage.isOrderSchemaBtnDis)
        omfEntity.isOrderSchemaBtnEnable_=(mainPage.isOrderSchemaBtnEnable)
        omfEntity.isOrderSchemaBtnValDis_=(mainPage.isOrderSchemaBtnValDis)
        omfEntity.isOrderSchemaBtnValEnable_=(mainPage.isOrderSchemaBtnValEnable)
        omfEntity.assrtPuarDbList = mainPage.assrtLi.toList.filter { ele => ele.puar == omfEntity.puar }.toArray
        if (mainPage.rootSession.userPrefFilterEntity == null) {
          mainPage.rootSession.userPrefFilterEntity = new UserPrefFilterEntity()
          mainPage.rootSession.userPrefFilterEntity.userName = mainPage.rootSession.userId()
          mainPage.rootSession.userPrefFilterEntity.omFilterMap.put(omfEntity.savedFilter, omfEntity)
          mainPage.rootSession.setUserFilterPreferencesInDB()
        } else {
          mainPage.rootSession.userPrefFilterEntity.omFilterMap.put(omfEntity.savedFilter, omfEntity)
          mainPage.rootSession.setUserFilterPreferencesInDB()
        }
        mainPage.showInfoMsg(mainPage.getKeyVal("SaveFilterSaved"), target)

        /* Get the list of saved Filters w.r.t user */
        omfp.rootSession.setUserPref()
        omfp.savedFilterList.clear()
        omfp.savedFilterList ++= (omfp.rootSession.userPrefFilterEntity.omFilterMap.keySet().toList.sortBy { ele => ele.toLowerCase() })
        target.add(omfp.savedFilter)
        omfp.clearSelectedData(target)
        modal.close(target)

      } catch {
        case e: Exception => log.error("Unable to set the selected values in filter:" + e.printStackTrace())
      } //end of try.
    } else {
      log.debug("called F8, but no modal.shown ...")
    } //end of model visibility check.
  } //end of doOnExecute
  
  def isValidFilterSaveName(fltrEnty: OMFilterEntity): StringBuffer = {
    var sb: StringBuffer = null
    if (fltrEnty.savedFilter == null || fltrEnty.savedFilter.toString().trim().equals("") || fltrEnty.savedFilter.length() > 40)
      sb = new StringBuffer(mainPage.getKeyVal("savedFilterRequried"))
     sb
    }
}