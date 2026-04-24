package net.metrosystems.ufm.articleosproinfo.comp

import net.metrosystems.base.web.component.panel.MSYellowPanel
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.request.mapper.parameter.PageParameters
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.ajax.markup.html.form.AjaxSubmitLink
import org.apache.wicket.ajax.AjaxRequestTarget
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.component.textfield.MSRichGenTextField
import net.metrosystems.base.web.model.VarModel
import net.metrosystems.base.web.component.panel.EmptyPanel
import net.metrosystems.ufm.articleosproinfo.AOSPInfoScreen
import net.metrosystems.ufm.articleosproinfo.entity.AOSPSelEntity
import net.metrosystems.base.web.component.link.MSAjaxSubmitLink

class AOSPYellowPanel(id: String, var pageParam: PageParameters, ms: AOSPInfoScreen) extends MSYellowPanel(id) {

  val modalpanel = new AOSPFilterPanel(modal.getContentId, modal, pageParam, ms)
  /** Create form and wmc */
  val yellowPnlForm = new Form("YellowForm")
  this add (yellowPnlForm)
  this.setOutputMarkupId(true)
  yellowPnlForm.setOutputMarkupId(true)

  val wmc = new WebMarkupContainer("wmc")
  wmc.setOutputMarkupId(true)
  wmc.setOutputMarkupPlaceholderTag(true)
  val form = new Form("form")
  form.setOutputMarkupId(true)
  wmc.add(form)

  var prmArtno = pageParam.get("paramArticleNos").toString()

  var aospEntity = new AOSPSelEntity(prmArtno)

  val artNo = new MSRichGenTextField("artno", VarModel(aospEntity.artNrs, aospEntity.artNrs_=))
  artNo.setOutputMarkupId(true)

  var okSubmitLink = MSAjaxSubmitLink("ok", form,
    (target: AjaxRequestTarget, form: Form[_]) => {
      log.debug(" called onSubmitLink with articleNos :" + aospEntity.artNrs)
      val sb = isValidFilterCriteria(aospEntity.artNrs)
      if (sb == null) {
        pageParam.set("paramArticleNos", aospEntity.artNrs)
        setResponsePage(classOf[AOSPInfoScreen], pageParam)
      } else {
        ms.lbArtList.clear()
        ms.setVisibilityStatus
        target.add(ms.imageWmc)
        target.add(ms.showDataWmc)
        ms.showErrorMsg(sb.toString(), target)
      }
    },
    (target: AjaxRequestTarget, form: Form[_]) => {});
    
  form.add(artNo)
  form.add(okSubmitLink)
  wmc.add(form)
  yellowPnlForm.add(wmc)

  /** This method checks if an article no is entered */
  def isValidFilterCriteria(articles: String): StringBuffer = {
    var sb: StringBuffer = null
    if (articles == null || (articles.trim().equals(""))) {
      sb = new StringBuffer(ms.getKeyVal("articleMandatory"))
    }
    if (articles != null && !(articles.trim().equals(""))) {
      if (!isValidAdlCriteriaString(articles)) sb = new StringBuffer(ms.getKeyVal("artCriteriaNtValid"))
    }

    sb
  }
  def isValidAdlCriteriaString(criteria: String): Boolean = {
	var result = true 
    val wordsArray = criteria.split("[ ,;]+")
    for (word <- wordsArray) try { word.toInt } catch { case e:Throwable => { result = false } }
    result
  } //end of isValidAdlFilterString
  
  override def onInitialize() {
    super.onInitialize()
    modal.setContent(modalpanel)
    add(modal)
  }

//  override def f7CallbackFN(target: AjaxRequestTarget) {}
}