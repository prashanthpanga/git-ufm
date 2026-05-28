package net.metrosystems.ufm.projectarticle.comp

import scala.annotation.serializable
import scala.collection.JavaConversions.bufferAsJavaList
import scala.collection.mutable.ListBuffer
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.request.mapper.parameter.PageParameters
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.component.dropdown.MSDropDownChoice
import net.metrosystems.base.web.component.panel.MSFilterPanel
import net.metrosystems.base.web.component.MSModalWindow
import net.metrosystems.base.web.session.RootSession
import net.metrosystems.base.web.RootApp
import net.metrosystems.base.web.RootAppConstants
import net.metrosystems.ufm.common.masterdata.AssortmentEntity
import net.metrosystems.ufm.projectarticle.entity.ProjectArtSelFilterEntity
import net.metrosystems.ufm.projectarticle.ProjectArtScreen
import org.apache.wicket.ajax.markup.html.form.AjaxSubmitLink
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.ajax.form.AjaxFormValidatingBehavior
import org.apache.wicket.ajax.markup.html.AjaxLink
import net.metrosystems.base.web.model.VarModel
import scala.collection.JavaConversions._
import org.apache.wicket.ajax.form.AjaxFormComponentUpdatingBehavior
import org.apache.wicket.markup.html.form.DropDownChoice
import net.metrosystems.base.web.component.textfield.MSRichGenTextField
import net.metrosystems.base.util.DateUtil
import net.metrosystems.base.web.behavior.KeyBehavior
import net.metrosystems.base.web.component.link.MSAjaxSubmitLink
import net.metrosystems.base.web.component.link.MSAjaxLink
import net.metrosystems.ufm.projectarticle.entity.ProjectArtSelFilterEntity

class ProjectArtFilterPanel(id: String, modal: MSModalWindow, inputParams: PageParameters, ms: ProjectArtScreen) extends MSFilterPanel(id, modal) {

  this.setOutputMarkupId(true)
  val dateFormat = RootApp.dateFormat
  
  var ibcType= ListBuffer("All","Yes","No")

  /** Get the page parameters */

  val prmPuar = inputParams.get("paramPuar").toInt
  val prmProName = inputParams.get("paramProName").toString()
  val prmSgNr = inputParams.get("paramSgNr").toString()
  val prmArtNos = inputParams.get("paramArtNos").toString()
  val prmArtDesc = inputParams.get("paramArtDesc").toString()
  val prmIbc = inputParams.get("paramIbc").toString()
  val prmProNameWthStatus = inputParams.get("paramProNameWthStatus").toString()
  var prmProId = inputParams.get("paramProId").toString()
  
  prmProId = if(prmProId.equals("")) "0" else prmProId
  val puarList = ListBuffer[Int]()
  var proNameList = ListBuffer[String]()

  var filterEnty = ProjectArtSelFilterEntity(prmPuar, prmProName, prmSgNr, prmArtNos, prmArtDesc,prmIbc,prmProId.toInt)
  filterEnty.proNameWthStatus_=(prmProNameWthStatus)

  /** Get the list of available Assortments  w.r.t user rights from the database */
  val assrtdbList = ms.assrtdbList
  
  //userAssortmentsWthAllStatus
  log.debug("List of Assortments:assrtdbList...:" + assrtdbList)

  /** Prepare the PUAR List */
//  assrtdbList.map(a => puarList.append(a.puar))
  
  /** PUAR List preparation with respect to user role access */
  setPuarList()
  def setPuarList() = {
    /*val z = ms.screenPuarList.get("mainmenu_projectarticlexd").get.map(_.toInt)
    val r = rootSession.userAssortments.map(assortment => assortment.puar.toString).distinct*/
    val puars = ms.screenPuarList.get("mainmenu_projectarticlexd") match {
      case Some(x) => assrtdbList.map(assortment => assortment.puar.toString()).distinct.intersect(ms.screenPuarList.get("mainmenu_projectarticlexd").get)
      case None    => assrtdbList.map(assortment => assortment.puar.toString())
    }
    puars.foreach { ele => puarList += ele.toInt }
  }
  

  /**
   * Refreshing the assortment list based on the puar value.
   */
  val assortList = assrtdbList.filter(elePuar => elePuar.puar == prmPuar.toInt)
  if (assortList.size > 0) buildFreshMap(assortList)

  /**
   *  Get the assortment for the selected puar
   */
  def buildFreshMap(filterDataList: List[AssortmentEntity]) = {
    proNameList.clear()
    for (le <- filterDataList) {
 
      //tmpList += le.assrtName + " - " + le.status+" - "+DateUtil.dateFormat.format(le.validFrom)
      proNameList +=le.assrtName+ " - " + le.status+" - "+DateUtil.dateFormat.format(le.validFrom) 

} //end of for loop
   
  } //end of buildFreshMap

  if ((filterEnty.proNameWthStatus == null || filterEnty.proNameWthStatus.equals("")) && (filterEnty.proName != null && !filterEnty.proName.equals(""))) {
    if(filterEnty.proId != 0){
    val  selAssort =  assrtdbList.filter(_.projektID == filterEnty.proId).headOption
     selAssort.headOption match {
      case Some(x) => { val proNameStatus = selAssort.get.assrtName + " - " + selAssort.get.status+" - "+DateUtil.dateFormat.format(selAssort.get.validFrom)
    filterEnty.proNameWthStatus_=(proNameStatus)}
      case _ => log.debug(" no assortments in selected puar")       
      }
   
    }else if (filterEnty.proName.equals("*")) {
       proNameList.headOption match {
      case Some(x) => filterEnty.proNameWthStatus_=(proNameList.head)
      case _ => log.debug(" no assortments in selected puar")       
      }
    }else{     
    proNameList.foreach(el => {
       if (el.dropRight(19).equals(filterEnty.proName)) filterEnty.proNameWthStatus_=(el)
    })
    }
    
  }

  /**
   * Create Form component and all other components
   * to the form
   */
  val form = new Form("proArtform")
  form.setOutputMarkupId(true)
  form.setOutputMarkupPlaceholderTag(true)
  add(form)

  val puar = MSDropDownChoice("puar", VarModel(filterEnty.puar, filterEnty.puar_=), puarList.distinct.toList, form)

  var proName = new DropDownChoice("proName", VarModel(filterEnty.proNameWthStatus, filterEnty.proNameWthStatus_=), proNameList)
  proName.setOutputMarkupId(true)
  form.add(proName)

  val sgNr = new MSRichGenTextField("sgnr", VarModel(filterEnty.sgNr, filterEnty.sgNr_=))
  sgNr.setOutputMarkupId(true)
  form.add(sgNr)

  val artNos = new MSRichGenTextField("artnos", VarModel(filterEnty.artNos, filterEnty.artNos_=))
  artNos.setOutputMarkupId(true)
  form.add(artNos)

  val artDesc = new MSRichGenTextField("artdesc", VarModel(filterEnty.artDesc, filterEnty.artDesc_=))
  artDesc.setOutputMarkupId(true)
  form.add(artDesc)
  
  val intraDay = MSDropDownChoice("block", VarModel(filterEnty.intradayType, filterEnty.intradayType_=), ibcType.distinct.toList, form)
 

  /**
   *  On change event on Assortment filed
   */
  puar.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    override def onUpdate(target: AjaxRequestTarget) {
      val proList = assrtdbList.filter(elePuar => elePuar.puar == filterEnty.puar)
      buildFreshMap(proList)
      filterEnty.proNameWthStatus_=(proNameList.head)
      filterEnty.proName_=(filterEnty.proNameWthStatus.dropRight(19))
      target.add(proName)
     }
  })

  proName.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    override def onUpdate(target: AjaxRequestTarget) {

      filterEnty.proNameWthStatus_=(filterEnty.proNameWthStatus)
      filterEnty.proName_=(filterEnty.proNameWthStatus.dropRight(19))

    }
  })
  
  intraDay.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    override def onUpdate(target: AjaxRequestTarget) {
      filterEnty.intradayType_=(filterEnty.intradayType)

    }
  })

  /** To add the enter key behavior */
//  form.add(new RuturnBehavior(onExecute))
  form.add(KeyBehavior(13, onExecute))

  var isFromOK = false

  /** OK button of a dialog */
  var okSubmitLink = MSAjaxSubmitLink("ok", form,
    // if no Values are transfered, check if form processing was done - 
    // and have in Mind that F7/F8 use AJAX  (no form processing by default!) 
    (target: AjaxRequestTarget, form: Form[_]) => {
      var sbRes = ms.validate.isValidFilterCriteria(filterEnty)
      if (sbRes == null) {
        isFromOK = true
        onExecute(target)
      } else {
        ms.showErrorMsg(sbRes.toString(), target)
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

  /** onExecute called when F8 is pressed*/
  def onExecute = (target: AjaxRequestTarget) => {
    log.trace("called onExecute")
    if (isFromOK) doOnExecute(target)
    else if (ms.validate.isValidFilterCriteria(filterEnty) == null) doOnExecute(target)
    else {
      var sbRes = ms.validate.isValidFilterCriteria(filterEnty)
      ms.showErrorMsg(sbRes.toString(), target)
    }

  } //end of onExecute  
  /*else {
      var sbRes = ms.validate.isValidFilterCriteria(filterEnty)
      if (sbRes == null) doOnExecute(target)
      else { isFromOK = false; ms.showErrorMsg(sbRes.toString(), target) }*/

  def doOnExecute = (target: AjaxRequestTarget) => {
    log.trace("called onExecute")
    /** if F8 shall be limited to execute only when modal is shown ... */
    if (filterEnty.proName != null && filterEnty.proName.equals("*")) {
      filterEnty.proNameWthStatus_=(proNameList.head)
      filterEnty.proName_=(filterEnty.proNameWthStatus.dropRight(19))
       //filterEnty.proName_=(filterEnty.proNameWthStatus.substring(0, filterEnty.proNameWthStatus.lastIndexOf("-")).trim)
     }

    if (modal.isShown()) {
      log.debug("called F8 with modal ...")
      try {
        doRespond(target)
      } catch {
        case e:Throwable => log.error("Unable to set the selected values in filter:" ,e)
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
    filterEnty = ms.tempFltrEnty
    target.add(ms.feedbackPanel)
    target.add(getPage())
    modal.close(target)
  } //end of onAbort

  def doRespond(target: AjaxRequestTarget) = {
    log.info("...called doRespond")
    var submitParameters: PageParameters = new PageParameters

    submitParameters.set("paramPuar", filterEnty.puar)
    submitParameters.set("paramProNameWthStatus", if (filterEnty.proNameWthStatus == null) "" else filterEnty.proNameWthStatus)
    submitParameters.set("paramProId", if (filterEnty.proName == null) "" else findProId)
    submitParameters.set("paramProName", if (filterEnty.proName == null) "" else filterEnty.proName)
    submitParameters.set("paramSgNr", if (filterEnty.sgNr == null) "" else filterEnty.sgNr)
    submitParameters.set("paramArtNos", if (filterEnty.artNos == null) "" else filterEnty.artNos)
    submitParameters.set("paramArtDesc", if (filterEnty.artDesc == null) "" else filterEnty.artDesc)
    submitParameters.set("paramIbc", if (filterEnty.intradayType == null) "" else filterEnty.intradayType)

    //To differentiate whether it is from main screen or from filter 
    submitParameters.set("isFromFilter", "true")
    log.info("submitparameter for Project article: " + submitParameters)
    /* In order to address the QC:22333 - Disable modal window to prevent multiple clicks*/
    //setResponsePage(classOf[ProjectArtScreen], submitParameters)
    ms.yellowPanel.isModalEnabled = false
    target.add(ms.getYellowPanel.modalpanel)
    val url = urlFor(classOf[ProjectArtScreen], submitParameters)
    target.appendJavaScript("window.location='" + url + "';")                
  }

  def findProId: Int = {
    val validFrom =DateUtil.dateFormat.parse(filterEnty.proNameWthStatus.substring(filterEnty.proNameWthStatus.lastIndexOf("-")+1).trim)
    val selProOption = assrtdbList.filter(elePro => elePro.assrtName.equalsIgnoreCase(filterEnty.proName)).filter(ele => DateUtil.isSameDay(ele.validFrom, validFrom)).headOption
    val proId = selProOption match { case Some(x) => selProOption.get.projektID case _ => 0 }
    proId
    }

  override def onInitialize() {
    super.onInitialize()
    ms.tempFltrEnty = ProjectArtSelFilterEntity(prmPuar, prmProName, prmSgNr, prmArtNos,prmArtDesc,prmIbc)
  } //end of onInitialize

  /**
   * Start Form processing via Ajax ... .
   * be sure that all FormComponents are already added to the form!!!
   */
  AjaxFormValidatingBehavior.addToAllFormComponents(form, "onblur");
} // end of ProjectFilterPanel  class 
