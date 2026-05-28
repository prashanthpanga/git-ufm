package net.metrosystems.ufm.orderinfo.comp

import java.util.Date

import scala.collection.JavaConversions.bufferAsJavaList
import scala.collection.JavaConversions.collectionAsScalaIterable
import scala.collection.mutable.ArrayBuffer
import scala.collection.mutable.ListBuffer

import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.ajax.form.AjaxFormComponentUpdatingBehavior
import org.apache.wicket.ajax.form.AjaxFormValidatingBehavior
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.markup.html.form.ListMultipleChoice
import org.apache.wicket.request.mapper.parameter.PageParameters

import net.metrosystems.base.util.DateUtil
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.RootApp
import net.metrosystems.base.web.component.MSModalWindow
import net.metrosystems.base.web.component.label.MSLabel
import net.metrosystems.base.web.component.link.MSAjaxLink
import net.metrosystems.base.web.component.link.MSAjaxSubmitLink
import net.metrosystems.base.web.component.panel.MSFilterPanel
import net.metrosystems.base.web.component.textfield.MSRichDateTextField
import net.metrosystems.base.web.component.textfield.MSRichGenTextField
import net.metrosystems.base.web.component.util.MSCompSettings
import net.metrosystems.base.web.component.wmc.MSWebMarkupContainer
import net.metrosystems.base.web.model.VarModel
import net.metrosystems.ufm.common.masterdata.AssortmentEntity
import net.metrosystems.ufm.orderinfo.OrderInfoScreen
import net.metrosystems.ufm.orderinfo.entity.OrderInfoFilterEntity

class OrderInfoFilterPanel(id: String, modal: MSModalWindow, inputParams: PageParameters, mainScreen: OrderInfoScreen)
  extends MSFilterPanel(id, modal) {

  var dcList1 = mainScreen.dcDBList.sorted
  val dateFormat = RootApp.dateFormat
  var sortDCDBList = new ListBuffer[String]
  sortDCDBList = dcList1.to[ListBuffer]
  var selectedVals = ArrayBuffer[String]()

  /** Get the list of available Assortments  w.r.t user rights from the database */
  val assrtdbList: List[AssortmentEntity] = mainScreen.session.userAssortments
  log.debug("List of Assortments:assrtdbList...:" + assrtdbList)
  /** Get the page parameters */
  val prmOrderDay = inputParams.get("paramOrderDay").toString
  val prmOrderDayUntil = inputParams.get("paramOrderDayUntil").toString
  val prmDelDayFrom = inputParams.get("paramDelDayFrom").toString
  val prmDelDayUntil = inputParams.get("paramDelDayUntil").toString
  val prmSupplier = if (inputParams.get("paramSupplier").isNull()) "" else inputParams.get("paramSupplier").toString
  val prmArtNr = inputParams.get("paramArtNr").toString
  val prmSubArtNr = inputParams.get("paramSubArtNr").toString
  val prmStoreId = inputParams.get("paramStores")
  val prmHId = inputParams.get("paramStoresHid")
  val prmDc = inputParams.get("paramDC").toString()

  val listvalsAsString = inputParams.get("paramDcList").toString()
  if (listvalsAsString != null && listvalsAsString.length() > 0) {
    selectedVals.clear()
    listvalsAsString.split(",").foreach((s: String) => selectedVals.add(s.trim))
  } else {
    selectedVals.clear()
  }

  var orderDay: Date = (prmOrderDay != null & !prmOrderDay.equals("")) match {
    case true => try {
      dateFormat.parse(prmOrderDay)
    } catch {
      case _: Throwable => { log.error("Unable to parse the date:" + prmOrderDay); null }
    } //end of try.
    case _ => null
  }
  var oDayUntil: Date = (prmOrderDayUntil != null & !prmOrderDayUntil.equals("")) match {
    case true => try {
      dateFormat.parse(prmOrderDayUntil)
    } catch {
      case _: Throwable => { log.error("Unable to parse the date:" + prmOrderDay); null }
    } //end of try.
    case _ => null
  }

  var delDayFromDay: Date = (prmDelDayFrom != null & !prmDelDayFrom.equals("")) match {
    case true => try {
      dateFormat.parse(prmDelDayFrom)
    } catch {
      case _: Throwable => { log.error("Unable to parse the date:" + prmDelDayFrom); null }
    } //end of try.
    case _ => null
  }

  var delDayUntilDay: Date = (prmDelDayUntil != null & !prmDelDayUntil.equals("")) match {
    case true => try {
      dateFormat.parse(prmDelDayUntil)
    } catch {
      case _: Throwable => { log.error("Unable to parse the date:" + prmDelDayUntil); null }
    } //end of try. 
    case _ => null
  }

  var filterEnty = OrderInfoFilterEntity(orderDay, oDayUntil, delDayFromDay, delDayUntilDay, prmSupplier, prmDc, prmArtNr, prmSubArtNr, prmStoreId.toString, prmHId.toString, selectedVals)

  var showStoreView = false
  var vStIdLbl = "several"
  val form = new Form("form")
  form.setOutputMarkupId(true)
  add(form)

  val orderDayForm = new MSRichDateTextField("orderDayFrom", VarModel(filterEnty.orderDayFrom, filterEnty.orderDayFrom_=))
  orderDayForm.setOutputMarkupId(true)
  form.add(orderDayForm)

  val orderDayUntil = new MSRichDateTextField("orderDayUntil", VarModel(filterEnty.orderDayUntil, filterEnty.orderDayUntil_=))
  orderDayUntil.setOutputMarkupId(true)
  form.add(orderDayUntil)

  val delDayFromForm = new MSRichDateTextField("delDayFrom", VarModel(filterEnty.delDayFrom, filterEnty.delDayFrom_=))
  delDayFromForm.setOutputMarkupId(true)
  form.add(delDayFromForm)

  val delDayUntilDayForm = new MSRichDateTextField("delDayUntil", VarModel(filterEnty.DelDayUntil, filterEnty.DelDayUntil_=))
  delDayUntilDayForm.setOutputMarkupId(true)
  form.add(delDayUntilDayForm)

  if (filterEnty.dcList.isEmpty) {
    val defaultValue = ArrayBuffer[String]()
    if (sortDCDBList.size > 0) {
      defaultValue.append(sortDCDBList.get(0))
      filterEnty.dcList_=(defaultValue)
    }
  }

  val dcForm = new ListMultipleChoice[String]("dc", VarModel.forList(filterEnty.dcList), sortDCDBList)
  dcForm.setOutputMarkupId(true)
  dcForm.setMaxRows(4)
  form.add(dcForm)

  val stIdCompWmc = MSWebMarkupContainer("stIdCompWmc")(MSCompSettings(() => true, () => true))
  stIdCompWmc.setOutputMarkupId(true)
  stIdCompWmc.setOutputMarkupPlaceholderTag(true)
  form.add(stIdCompWmc)

  val storeID = MSRichGenTextField("storeID", VarModel(filterEnty.selStId, filterEnty.selStId_=))(MSCompSettings(() => true, () => false))
  storeID.setOutputMarkupId(true)
  storeID.setOutputMarkupPlaceholderTag(true)
  stIdCompWmc.add(storeID)
  val artNrForm = new MSRichGenTextField("artNR", VarModel(filterEnty.artNr, filterEnty.artNr_=))
  artNrForm.setOutputMarkupId(true)
  artNrForm.setOutputMarkupPlaceholderTag(true)
  form.add(artNrForm)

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
  showStSearchBtn.setOutputMarkupPlaceholderTag(true)
  stIdCompWmc.add(showStSearchBtn)

  val showStSearchLnk = MSAjaxLink("showStSearchLnk",
    (target: AjaxRequestTarget) => {
      log.debug("Do show article search")
    },
    (target: AjaxRequestTarget) => {
      log.error("error on call puarLink")
    })
  showStSearchLnk.setOutputMarkupId(true)
  showStSearchLnk.setOutputMarkupPlaceholderTag(true)
  showStSearchLnk.add(new MSLabel("stIDLabel", VarModel(vStIdLbl)))
  stIdCompWmc.add(showStSearchLnk)

  val stViewCompWmc = MSWebMarkupContainer("stViewCompWmc")(MSCompSettings(() => (showStoreView), () => true))
  stViewCompWmc.setOutputMarkupId(true)
  stViewCompWmc.setOutputMarkupPlaceholderTag(true)
  form.add(stViewCompWmc)

  val storeSearch = StoreSearch("StSearchComp", this, mainScreen)
  storeSearch.setOutputMarkupId(true)
  storeSearch.setOutputMarkupPlaceholderTag(true)
  stViewCompWmc.add(storeSearch)

  def doSetSelSts(selSts: List[Int]) = {
    filterEnty.selStIdLi.clear(); filterEnty.selStIdLi.appendAll(selSts)
    selSts.size match {
      case x if (x == 0) => { filterEnty.selStId_=(selSts.mkString(",")); vStIdLbl_=(" "); filterEnty.selStId = filterEnty.selStId }
      case x if (x == 1) => { filterEnty.selStId_=(selSts.mkString(",")); vStIdLbl_=(mainScreen.allStores.filter(_.id == selSts.head).head.name); filterEnty.selStId = filterEnty.selStId }
      case _             => { filterEnty.selStId_=(selSts.mkString(",")); vStIdLbl_=("several"); filterEnty.selStId = filterEnty.selStId }
    }
  }
  def doSetSelStHids(selSts: List[Int]) = {
    filterEnty.selHIdLi.clear(); filterEnty.selHIdLi.appendAll(selSts)
    selSts.size match {
      case x if (x == 0) => { filterEnty.selhId_=(selSts.mkString(",")); vStIdLbl_=(" "); filterEnty.selhId = filterEnty.selhId }
      case x if (x == 1) => { filterEnty.selhId_=(selSts.mkString(",")); vStIdLbl_=(mainScreen.allStores.filter(_.hid == selSts.head).head.name); filterEnty.selhId = filterEnty.selhId }
      case _             => { filterEnty.selhId_=(selSts.mkString(",")); vStIdLbl_=("several"); filterEnty.selhId = filterEnty.selhId }
    }
  }
  val subArtNrForm = new MSRichGenTextField("subArt_nr", VarModel(filterEnty.subArtNr, filterEnty.subArtNr_=))
  subArtNrForm.setOutputMarkupId(true)
  form.add(subArtNrForm)

  val supNrForm = new MSRichGenTextField("Supplier_nr", VarModel(filterEnty.supplier, filterEnty.supplier_=))
  supNrForm.setOutputMarkupId(true)
  form.add(supNrForm)

  orderDayForm.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    override def onUpdate(target: AjaxRequestTarget) {
      if (filterEnty.orderDayFrom != null && filterEnty.orderDayUntil != null) {
        if (filterEnty.orderDayFrom.getTime < filterEnty.orderDayUntil.getTime)
          filterEnty.orderDayFrom = filterEnty.orderDayUntil
        target.add(orderDayForm)
      }
    }
  })
  orderDayUntil.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    override def onUpdate(target: AjaxRequestTarget) {
      if (filterEnty.orderDayFrom != null && filterEnty.orderDayUntil != null) {
        if (filterEnty.orderDayFrom.getTime < filterEnty.orderDayUntil.getTime)
          filterEnty.orderDayUntil = filterEnty.orderDayFrom
        target.add(orderDayUntil)
      }
    }
  })
  delDayFromForm.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    override def onUpdate(target: AjaxRequestTarget) {
      if (filterEnty.delDayFrom != null && filterEnty.DelDayUntil != null) {
        if (filterEnty.orderDayUntil != null) {
          if (filterEnty.orderDayUntil.getTime > filterEnty.delDayFrom.getTime) {
            filterEnty.delDayFrom = filterEnty.orderDayUntil
          } else if (filterEnty.delDayFrom.getTime > filterEnty.DelDayUntil.getTime)
            filterEnty.delDayFrom = filterEnty.DelDayUntil
        } else if (filterEnty.delDayFrom.getTime > filterEnty.DelDayUntil.getTime)
          filterEnty.delDayFrom = filterEnty.DelDayUntil
      }
      target.add(delDayFromForm)
    }
  })
  delDayUntilDayForm.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    override def onUpdate(target: AjaxRequestTarget) {
      if (filterEnty.delDayFrom != null && filterEnty.DelDayUntil != null) {
        if (filterEnty.delDayFrom.getTime > filterEnty.DelDayUntil.getTime)
          filterEnty.DelDayUntil = filterEnty.delDayFrom
        target.add(delDayUntilDayForm)
      }

    }
  })
  var isFromOK = false
  /** OK button of a dialog */
  var okSubmitLink = MSAjaxSubmitLink("ok", form,
    // if no Values are transfered, check if form processing was done -
    // and have in Mind that F7/F8 use AJAX  (no form processing by default!) 
    (target: AjaxRequestTarget, form: Form[_]) => {
      var sbRes = mainScreen.validate.isValidFilterCriteria(filterEnty)
      if (sbRes == null) {
        isFromOK = true
        onExecute(target)
      } else {
        if (sbRes != null)
          mainScreen.showErrorMsg(sbRes.toString(), target)
      }
    },
    (target: AjaxRequestTarget, form: Form[_]) => {})
  form.add(okSubmitLink)

  /** Cancel button of a dialog */
  val lnk = MSAjaxLink("cancel",
    (target: AjaxRequestTarget) => {
      onAbort(target)
    },
    (target: AjaxRequestTarget) => {
      onAbort(target)
    })

  form.add(lnk)

  /*
  * Start Form processing via Ajax ... . 
  * be sure that all FormComponents are already added to the form!!! 
  */
  AjaxFormValidatingBehavior.addToAllFormComponents(form, "onkeyup");

  /*
  * Start Form processing via Ajax ... . 
  * be sure that all FormComponents are already added to the form!!! 
  */
  AjaxFormValidatingBehavior.addToAllFormComponents(form, "onchange");
  /** onExecute called when F8 is pressed*/
  def onExecute = (target: AjaxRequestTarget) => {
    log.trace("called onExecute")
    var sbRes = null

    // doOnExecute(target)
    if (isFromOK) doOnExecute(target)
    else if (mainScreen.validate.isValidFilterCriteria(filterEnty) == null) doOnExecute(target)
    else {
      var sbRes = mainScreen.validate.isValidFilterCriteria(filterEnty)
      mainScreen.showErrorMsg(sbRes.toString(), target)
    }
    isFromOK = false

  } //end of onExecute  

  def doOnExecute = (target: AjaxRequestTarget) => {
    log.trace("called doOnExecute")
    /** if F8 shall be limited to execute only when modal is shown ... */
    if (modal.isShown()) {
      log.debug("called F8 with modal ...")
      try {
        //  doRespond(target)
        log.trace("called onExecute")
        var sbRes = null

        // doOnExecute(target) 
        if (isFromOK) doRespond(target)
        else if (mainScreen.validate.isValidFilterCriteria(filterEnty) == null) doRespond(target)
        else {
          var sbRes = mainScreen.validate.isValidFilterCriteria(filterEnty)
          mainScreen.showErrorMsg(sbRes.toString(), target)
        }
        isFromOK = false
        log.info("...called doRespond")
      } catch {
        case e: Exception => log.error("Unable to set the selected values in filter:", e);
      } //end of try.
    } else {
      log.debug("called F8, but no modal.shown ...")
    } //end of model visibility check.
  } //end of doOnExecute

  /**
   * Will respond for dialog abort.
   */
  def onAbort = (target: AjaxRequestTarget) => {
    log.trace("...called onAbort")
    target.add(getPage())
    modal.close(target)
  } //end of onAbort

  def doRespond(target: AjaxRequestTarget) = {
    log.info("...called doRespond")
    var submitParameters: PageParameters = new PageParameters
    submitParameters.set("paramOrderDay", if (filterEnty.orderDayFrom == null) "" else DateUtil.df format filterEnty.orderDayFrom toString)
    submitParameters.set("paramOrderDayUntil", if (filterEnty.orderDayUntil == null) "" else DateUtil.df format filterEnty.orderDayUntil toString)
    submitParameters.set("paramDelDayFrom", if (filterEnty.delDayFrom == null) "" else DateUtil.df format filterEnty.delDayFrom toString)
    submitParameters.set("paramDelDayUntil", if (filterEnty.DelDayUntil == null) "" else DateUtil.df format filterEnty.DelDayUntil toString)
    submitParameters.set("paramSupplier", if (filterEnty.supplier == null) "" else filterEnty.supplier)
    submitParameters.set("isFromFilter", "true")
    if (filterEnty.dcList.size() > 0) {
      filterEnty.dc = filterEnty.dcList.mkString(",")
      submitParameters.set("paramDC", filterEnty.dc)
    } else submitParameters.set("paramDC", sortDCDBList.mkString(","))
    submitParameters.set("paramArtNr", if (filterEnty.artNr == null) "" else filterEnty.artNr)
    submitParameters.set("paramSubArtNr", if (filterEnty.subArtNr == null) "" else filterEnty.subArtNr)
    submitParameters.set("paramStoresHid", if (filterEnty.selhId == null) "" else filterEnty.selhId)
    if (filterEnty.dcList.size() > 0) {
      submitParameters.set("paramDcList", filterEnty.dcList.mkString(","))
    } else submitParameters.set("paramDcList", "")
    submitParameters.set("paramStores", if (filterEnty.selStId == null) "" else filterEnty.selStId)
    log.info("submitparameter for Price maintenance screen: " + submitParameters)
    mainScreen.yellowPanel.isModalEnabled = false
    target.add(mainScreen.getYellowPanel.modalpanel)
    val url = urlFor(classOf[OrderInfoScreen], submitParameters)
    target.appendJavaScript("window.location='" + url + "';")
  }

}