package net.metrosystems.ufm.reportsUI.comp

import java.util.Calendar
import java.util.Date

import scala.annotation.serializable
import scala.collection.JavaConversions.bufferAsJavaList
import scala.collection.mutable.ListBuffer

import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.ajax.form.AjaxFormComponentUpdatingBehavior
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.markup.html.form.DropDownChoice
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.markup.html.panel.Panel
import org.apache.wicket.model.IModel

import net.metrosystems.base.util.DateUtil
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.RootApp
import net.metrosystems.base.web.RootAppConstants
import net.metrosystems.base.web.component.checkbox.MSAjaxCheckBox
import net.metrosystems.base.web.component.dropdown.MSDropDownChoice
import net.metrosystems.base.web.component.textfield.MSRichDateTextField
import net.metrosystems.base.web.component.textfield.MSRichGenTextField
import net.metrosystems.base.web.component.util.MSAjaxSettings.convert
import net.metrosystems.base.web.component.util.MSCompSettings
import net.metrosystems.base.web.model.VarModel
import net.metrosystems.ufm.common.masterdata.AssortmentEntity
import net.metrosystems.ufm.reportsUI.ReportsScreen
import net.metrosystems.ufm.reportsUI.entity.ReportsSelectedEntity

/**
 * The main reports panel which is shown always in Reports UI screen
 */

class ReportsPanel(id: String, ms: ReportsScreen) extends Panel(id) {

  /**variables to hold contents of drop down lists followed by their data filling*/
  val rptTypLst = ListBuffer[String]()
  val puarList = ListBuffer[Int]()
  val slList = ListBuffer[Int]().+=(RootApp.vl)
  val assrtNameList = ListBuffer[String]()
  val dcDBList = ms.dcDBList.sorted

  rptTypLst.+=(ms.getKeyVal("devLst")).+=(ms.getKeyVal("paxd")).+=(ms.getKeyVal("soq"))

  /** Get the list of available Assortments  w.r.t user rights from the database */
  val assrtdbList = ms.rootSession.userAssortmentsWthAllStatus
  log.debug("List of Assortments:assrtdbList...:" + assrtdbList)

  /** Prepare the PUAR List */
//  assrtdbList.map(a => puarList.append(a.puar))
  
  /** PUAR List preparation with respect to user role access */
  setPuarList()
  def setPuarList() = {
   /* val z = ms.screenPuarList.get("menu_report_generate").get.map(_.toInt)
    val r = assrtdbList.map(assortment => assortment.puar.toString).distinct*/
    val puars = ms.screenPuarList.get("menu_report_generate") match {
      case Some(x) => assrtdbList.map(assortment => assortment.puar.toString()).distinct.intersect(ms.screenPuarList.get("menu_report_generate").get)
      case None    => assrtdbList.map(assortment => assortment.puar.toString())
    }
    puars.foreach { ele => puarList += ele.toInt }
  }

  /**
   * Create Form component and all other components
   * to the form
   */

  val form = new Form("form")
  form.setOutputMarkupId(true)
  add(form)

  //WMC to hold reports panel

  val wmc = new WebMarkupContainer("rptsPanelWmc")
  wmc.setOutputMarkupId(true)
  wmc.setOutputMarkupPlaceholderTag(true)
  form.add(wmc)

//  var assortList = assrtdbList.filter(elePuar => elePuar.puar == puarList.head)
    var assortList = List[AssortmentEntity]() 

  if(!puarList.isEmpty) 
  assortList = assrtdbList.filter(elePuar => elePuar.puar == puarList.head) 
  def caldate(nodays: Int, givendate: Date) = {
    var cal = Calendar.getInstance()
    cal.setTime(new Date(givendate.getTime))
    cal.add(Calendar.DATE, nodays)
    cal.getTime()
  }
  val a = caldate(-451, new Date(System.currentTimeMillis()))
 val validAssortList = assortList.filter { eleList => eleList.validUntil.after(a) }
  if (validAssortList.size > 0) buildFreshMap(validAssortList)

  /**
   * building reports selected entity
   * followed by defining various components and hadling their events
   */
  val rptsEnty = ReportsSelectedEntity(rptTypLst.head, if(puarList.size>0) puarList.head else 0, slList.head, new Date(), null, null, null, "", "", "", "", false, false, false)
  rptsEnty.rptTypVal_=(RootAppConstants.DEVIATION_LIST)

  val rType = new MSDropDownChoice("rType", VarModel(rptsEnty.rType, rptsEnty.rType_=), rptTypLst.toList)
  rType.setNullValid(false)
  wmc.add(rType)

  rType.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    override def onUpdate(target: AjaxRequestTarget) {
      val rptTypes = (ms.getKeyVal("devLst"), ms.getKeyVal("paxd"), ms.getKeyVal("soq"))
      rptsEnty.rptTypVal_=(rType.getModelObject() match {
        case rptTypes._1 => RootAppConstants.DEVIATION_LIST
        case rptTypes._2 => RootAppConstants.PAXD_ORDER
        case rptTypes._3 => RootAppConstants.SOQ
        case _ => log.info("No matching condition"); RootAppConstants.REPORT_TYPE_NONE
      })
      makeReqChanges(target)
    }
  })

  val puar = new MSDropDownChoice("puar", VarModel(rptsEnty.puar, rptsEnty.puar_=), puarList.distinct.toList)
  puar.setNullValid(false)
  wmc.add(puar)

  puar.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    override def onUpdate(target: AjaxRequestTarget) {
      assortList = assrtdbList.filter(elePuar => elePuar.puar == rptsEnty.puar)
      val validAssortList = assortList.filter { eleList => eleList.validUntil.after(a) }
      if (validAssortList.size > 0) buildFreshMap(validAssortList)
      makeReqChanges(target)
    }
  })

  val sl = new MSDropDownChoice("sl", VarModel(rptsEnty.sl, rptsEnty.sl_=), slList.toList)
  sl.setNullValid(false)
  wmc.add(sl)

  sl.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    override def onUpdate(target: AjaxRequestTarget) {
      makeReqChanges(target)
    }
  })

  val dcNoMSCSettings = MSCompSettings(() => true, () => (!rptsEnty.rType.trim().equals(ms.getKeyVal("paxd"))))
  var dcNo = MSDropDownChoice("dcNo", VarModel(rptsEnty.dcNo, rptsEnty.dcNo_=), dcDBList, true)(dcNoMSCSettings)
  dcNo.setNullValid(true)
  wmc.add(dcNo)

  dcNo.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    override def onUpdate(target: AjaxRequestTarget) {
      //makeReqChanges(target)
    }
  })

  val ordDayFrm = new MSRichDateTextField("ordDayFrm", VarModel(rptsEnty.ordDayFrm, rptsEnty.ordDayFrm_=))
  ordDayFrm.setOutputMarkupId(true)
  wmc.add(ordDayFrm)

  ordDayFrm.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    override def onUpdate(target: AjaxRequestTarget) {
      ms.removeMsg(target)
    }
  })

  val ordDayTill = new MSRichDateTextField("ordDayTill", VarModel(rptsEnty.ordDayTill, rptsEnty.ordDayTill_=))
  ordDayTill.setOutputMarkupId(true)
  wmc.add(ordDayTill)

  ordDayTill.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    override def onUpdate(target: AjaxRequestTarget) {
      ms.removeMsg(target)
    }
  })

  val delDayFrm = new MSRichDateTextField("delDayFrm", VarModel(rptsEnty.delDayFrm, rptsEnty.delDayFrm_=))
  delDayFrm.setOutputMarkupId(true)
  wmc.add(delDayFrm)

  delDayFrm.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    override def onUpdate(target: AjaxRequestTarget) {
      ms.removeMsg(target)
    }
  })

  val delDayTill = new MSRichDateTextField("delDayTill", VarModel(rptsEnty.delDayTill, rptsEnty.delDayTill_=))
  delDayTill.setOutputMarkupId(true)
  wmc.add(delDayTill)

  delDayTill.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    override def onUpdate(target: AjaxRequestTarget) {
      ms.removeMsg(target)
    }
  })

  val assrt = new DropDownChoice("assrt", VarModel(rptsEnty.assrtNameWithStatus, rptsEnty.assrtNameWithStatus_=), assrtNameList)
  assrt.setOutputMarkupId(true)
  assrt.setNullValid(true)
  wmc.add(assrt)

  assrt.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    override def onUpdate(target: AjaxRequestTarget) {
      if (rptsEnty.assrtNameWithStatus == null || rptsEnty.assrtNameWithStatus.trim.size <= 19) rptsEnty.assrt_=("") else rptsEnty.assrt_=(rptsEnty.assrtNameWithStatus.dropRight(19))
      ms.removeMsg(target)
    }
  })

  val suplrNosMSCSettings = MSCompSettings(() => true, () => (!rptsEnty.rType.trim().equals(ms.getKeyVal("devLst"))))
  val suplrNos = textBox("suplrNos", VarModel(rptsEnty.suplrNos, rptsEnty.suplrNos_=), wmc, suplrNosMSCSettings).setEnabled(false)
  suplrNos.setOutputMarkupId(true)

  suplrNos.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    override def onUpdate(target: AjaxRequestTarget) {
      ms.removeMsg(target)
    }
  })

  val artNosMSCSettings = MSCompSettings(() => true, () => (!rptsEnty.rType.trim().equals(ms.getKeyVal("paxd"))))
  val artNos = textBox("artNos", VarModel(rptsEnty.artNos, rptsEnty.artNos_=), wmc, artNosMSCSettings)
  new MSRichGenTextField("artNos", VarModel(rptsEnty.artNos, rptsEnty.artNos_=))
  artNos.setOutputMarkupId(true)

  artNos.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    override def onUpdate(target: AjaxRequestTarget) {
      ms.removeMsg(target)
    }
  })

  val storesMSCSettings = MSCompSettings(() => true, () => (!rptsEnty.rType.trim().equals(ms.getKeyVal("devLst"))))
  val stores = textBox("stores", VarModel(rptsEnty.stores, rptsEnty.stores_=), wmc, storesMSCSettings).setEnabled(false)
  stores.setOutputMarkupId(true)

  stores.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    override def onUpdate(target: AjaxRequestTarget) {
      ms.removeMsg(target)
    }
  })

  val pricesMSCSettings = MSCompSettings(() => true, () => setEnabability, () => setEnabability)
  val prices = chkBox("prices", pricesMSCSettings)
  prices.setOutputMarkupId(true)

  wmc.add(prices)

  val subSysMSCSettings = MSCompSettings(() => true, () => setEnabability, () => setEnabability)
  val subSys = chkBox("subSys", subSysMSCSettings)
  subSys.setOutputMarkupId(true)
  wmc.add(subSys)

  val eanMSCSettings = MSCompSettings(() => true, () => setEnabability, () => setEnabability)
  val EAN = chkBox("EAN", eanMSCSettings)
  EAN.setOutputMarkupId(true)
  wmc.add(EAN)

  /**
   *  Get the assortment for the selected puar
   */

  def buildFreshMap(filterDataList: List[AssortmentEntity]) = {
    assrtNameList.clear()
    val tmpList = ListBuffer[String]()
    for (le <- filterDataList.sortBy(ele => (ele.status, ele.assrtName))) {
      tmpList += le.assrtName + " - " + le.status + " - " + DateUtil.dateFormat.format(le.validFrom)
    } //end of for loop 
    assrtNameList.++=(tmpList.reverse)

  } //end of buildFreshMap

  /**
   * Sets the enable and disable of prices, subsysart and ean checkboxes
   */

  def setEnabability() = if (!rptsEnty.rType.trim().equals(ms.getKeyVal("devLst"))) true else false

  /**
   * This method creates ajax enabled text box
   */
  def textBox[T](markupId: String, model: IModel[T], container: WebMarkupContainer, settings: MSCompSettings): MSRichGenTextField[T] = {
    val txtBox = MSRichGenTextField(markupId /*match {
      case "suplrNos" => "suplrNos"
      case "artNos" => "artNos"
      case "stores" => "stores"
      case _ => { log.error("Error occured"); "" }
    }*/, model, container)(settings) 
    txtBox 
  }
  /**
   *  This method creates an ajax enabled check box
   */
  def chkBox[T](markupId: String, settings: MSCompSettings): MSAjaxCheckBox = {
    if (!setEnabability) rptsEnty.prices_=(false)
    
    val chkBox = markupId match {
      case "prices" => MSAjaxCheckBox(markupId, VarModel(rptsEnty.prices, rptsEnty.prices_=), (target: AjaxRequestTarget) => {})(settings)

      case "subSys" => MSAjaxCheckBox(markupId, VarModel(rptsEnty.subSysArt, rptsEnty.subSysArt_=), (target: AjaxRequestTarget) => {})(settings)

      case "EAN" => MSAjaxCheckBox(markupId, VarModel(rptsEnty.ean, rptsEnty.ean_=), (target: AjaxRequestTarget) => {})(settings)
    }

    /* if (markupId.equals("prices")) {
      chkBox = MSAjaxCheckBox(markupId, VarModel(if (setEnabability) rptsEnty.prices else {
        rptsEnty.prices_=(false)
        false
      }, rptsEnty.prices_=), (target: AjaxRequestTarget) => {
      })(settings)
    } else if (markupId.equals("subSys")) {
      chkBox = MSAjaxCheckBox(markupId, VarModel(if (setEnabability) rptsEnty.subSysArt else {
        rptsEnty.subSysArt_=(false)
        false
      }, rptsEnty.subSysArt_=), (target: AjaxRequestTarget) => {
      })(settings)
    } else if (markupId.equals("EAN")) {
      chkBox = MSAjaxCheckBox(markupId, VarModel(if (setEnabability) rptsEnty.ean else {
        rptsEnty.ean_=(false)
        false
      }, rptsEnty.ean_=), (target: AjaxRequestTarget) => {
      })(settings)
    }*/

    chkBox
  }

  /**
   * Changes that are to be made while refreshing/report type or puar change
   */
  def makeReqChanges(target: AjaxRequestTarget) = {
    /*if (rptsEnty.rType.trim().equals(ms.getKeyVal("devLst"))) {
      suplrNos.setEnabled(false)
      artNos.setEnabled(true)
      stores.setEnabled(false)
    } else if (rptsEnty.rType.trim().equals(ms.getKeyVal("paxd"))) {
      suplrNos.setEnabled(true)
      artNos.setEnabled(false)
      stores.setEnabled(true)
    } else if (rptsEnty.rType.trim().equals(ms.getKeyVal("soq"))) {
      suplrNos.setEnabled(true)
      artNos.setEnabled(true)
      stores.setEnabled(true)
    }*/
    rptsEnty.suplrNos_=("")
    rptsEnty.artNos_=("")
    rptsEnty.stores_=("")
    rptsEnty.ordDayFrm_=(new Date())
    rptsEnty.ordDayTill_=(null)
    rptsEnty.delDayFrm_=(null)
    rptsEnty.delDayTill_=(null)
    rptsEnty.assrt_=("")
    rptsEnty.dcNo_=("")
    if (rptsEnty.rType.trim().equals(ms.getKeyVal("soq"))) rptsEnty.prices_=(true) else rptsEnty.prices_=(false)
    if (rptsEnty.subSysArt) rptsEnty.subSysArt_=(false)
    if (rptsEnty.ean) rptsEnty.ean_= (false)
    target.add(wmc)
    target.add(ms.feedbackPanel)
  }

}