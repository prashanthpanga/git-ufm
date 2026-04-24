package net.metrosystems.ufm.common.util.articlesearch.comp

import scala.annotation.serializable
import org.apache.wicket.ajax.form.AjaxFormValidatingBehavior
import org.apache.wicket.ajax.markup.html.form.AjaxButton
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.markup.html.panel.Panel
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.model.ResourceModel
import org.apache.wicket.validation.validator.PatternValidator
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.component.label.MSLabel
import net.metrosystems.base.web.component.textfield.MSRichGenTextField
import net.metrosystems.base.web.component.MSModalWindow
import net.metrosystems.base.web.model.VarModel
import net.metrosystems.base.web.RootWebpage
import net.metrosystems.ufm.common.util.articlesearch.entity.ArtFilterEntity
import net.metrosystems.ufm.common.util.articlesearch.entity.ArtSearchGlue
import org.apache.wicket.markup.html.form.DropDownChoice
import net.metrosystems.base.web.component.dropdown.MSDropDownChoice
import scala.collection.JavaConversions._
import net.metrosystems.base.web.component.util.MSCompSettings
import scala.collection.mutable.ListBuffer
import scala.collection.mutable.HashMap
import net.metrosystems.base.web.component.wmc.MSWebMarkupContainer
import net.metrosystems.base.web.behavior.KeyBehavior
import net.metrosystems.base.web.component.button.MSAjaxButton
import org.apache.wicket.ajax.form.AjaxFormComponentUpdatingBehavior


/**
 * A base panel for article search, which needs to be added to the dialog component to show it to the user in main screen.
 */
class ArtSearchPanel(id: String, modal: MSModalWindow, parent: RootWebpage) extends Panel(id) {
  var isArticleBlockVisible = false
  val title = new ResourceModel("panelTitle").getObject().trim()
  modal.setTitle(title);
  setOutputMarkupId(true)
  
  val ordNoSuppMap: HashMap[Long, Int] = HashMap()
  val afEntity = ArtFilterEntity(searhParent = parent.getArtSearchSpecificParams.className)
  /* To load the specific parameters */
  afEntity.loadSpecificParams(parent.getArtSearchSpecificParams)
  
  log.debug("Selected ParentInfo:" + afEntity)
  
  var searchform = new Form("searchform")
  add(searchform)
  searchform.setOutputMarkupId(true)
  
  var puarLbl = MSLabel("puar", VarModel(afEntity.puar), searchform)
  val ordwmc = MSWebMarkupContainer("ordWmc") (MSCompSettings(() => (afEntity.isForRU || afEntity.isForBBXD), () => true)) 
  ordwmc.setOutputMarkupId(true)
  searchform.add(ordwmc)
  
  val reqOrdLi = ListBuffer[String]()
  var ordNo = new DropDownChoice("orderNo", VarModel(afEntity.selOrdNo, afEntity.selOrdNo_=), reqOrdLi)
  ordNo.setOutputMarkupId(true)
  ordNo.setNullValid(true)
  ordwmc.add(ordNo)
  ordNo.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    override def onUpdate(target: AjaxRequestTarget) {
      isArticleBlockVisible = false
      target add aBlock
    }
  })
  
  var srchsgno = MSRichGenTextField[String]("srch_sgno", VarModel(afEntity.sgNo, afEntity.sgNo_=), searchform)
  srchsgno.add(new PatternValidator("[0-9<>=,; ]+"))
  
  var srchartno = MSRichGenTextField[String]("srch_artno", VarModel(afEntity.artNo, afEntity.artNo_=), searchform)
  srchartno.add(new PatternValidator("[0-9<>=,; ]+"))

  var srchdesc = MSRichGenTextField[String]("srch_desc", VarModel(afEntity.desc, afEntity.desc_=), searchform)

  var srchvarno = MSRichGenTextField[String]("srch_varno", VarModel(afEntity.varNo, afEntity.varNo_=), searchform)
  srchvarno.add(new PatternValidator("[0-9<>=,; ]+"))

  var searchbtn = MSAjaxButton("searchbtn",
    (target: AjaxRequestTarget, form: Form[_]) => {
      if(parent.getArtSearchDymamicParams != None) afEntity.loadDynamicParams(parent.getArtSearchDymamicParams.get)
      (!afEntity.isValidCriteria() || !afEntity.isValidCriteriaForXD()) match{
        case true => afEntity.isCheckReq_=(true)
        case false => afEntity.isCheckReq_=(false)
      }
      onExecute(target)
    },
    (target: AjaxRequestTarget, form: Form[_]) => {
      log.error("error on Ajax communication :")
    });

  searchform add (searchbtn)
  searchform.setDefaultButton(searchbtn)

  /* To add the enter key behavior */
  //#W6_S  
//  searchform.add(new RuturnBehavior(onExecute))
  searchform.add(KeyBehavior(13, onExecute))
//#WS_E  

  /**
   * To respond the search option.
   */
  def onExecute = (target: AjaxRequestTarget) => {
    try {
      parent.removeMsg(target)
      if (!afEntity.isValidCriteria() && afEntity.isCheckReq) {
        parent.showInfo("omReqArtFilter", target)
      } else if (!afEntity.isValidCriteriaForXD() && afEntity.isCheckReq) {
        parent.showInfo("omReqOrdNoForRu", target)
      } else {
        val searchGlue = new ArtSearchGlue(afEntity)
        val actList = searchGlue.getResults()
        if (!actList.isEmpty) {
          val aResult = new ArtResultPanel("artResultPanel", actList, this, parent)
          aBlock addOrReplace aResult
          isArticleBlockVisible = true;
        } else {
          isArticleBlockVisible = false
          parent.showInfo("articleNotFound", target)
        }
        target add aBlock
      }
    } catch {
      case e: Exception => {
        log.error("Article searh is failed for a given criteria:" ,e)
        parent.showInfo("articleSearchFailed", target)
      }
    }
  } //end of onExecute 

  val aBlock = MSWebMarkupContainer("artBlock") (MSCompSettings(() => isArticleBlockVisible, () => true))    
  aBlock.setOutputMarkupId(true)
  aBlock.setOutputMarkupPlaceholderTag(true)
  this add aBlock
  
  def loadOrderMap(ordNoMap: HashMap[Long, Int]) = { 
    ordNoSuppMap.clear(); ordNoSuppMap.++=(ordNoMap) 
    log.debug("Result ord no and supp map:" + ordNoSuppMap)
    reqOrdLi.clear(); reqOrdLi.appendAll(ordNoMap.map(ele => ele._1 + "")) 
    (reqOrdLi.isEmpty) match { case true => /* Nothing to do */; case false => afEntity.selOrdNo_=(reqOrdLi.head) }
  }
  
  def getSelOrderNo = if(afEntity.selOrdNo != null && afEntity.selOrdNo.nonEmpty) afEntity.selOrdNo.toInt else -1
  
  def closeModal = (target: AjaxRequestTarget) => {
    modal.close(target)
  }
  
  /* Start Form processing via Ajax ... . 
  * be sure that all FormComponents are already added to the form!!!*/
  AjaxFormValidatingBehavior.addToAllFormComponents(searchform, "onblur");
}
