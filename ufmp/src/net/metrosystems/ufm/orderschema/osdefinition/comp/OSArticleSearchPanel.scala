package net.metrosystems.ufm.orderschema.osdefinition.comp

import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.ajax.form.AjaxFormValidatingBehavior
import org.apache.wicket.ajax.markup.html.form.AjaxButton
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.markup.html.panel.Panel
import org.apache.wicket.validation.validator.PatternValidator
import net.metrosystems.base.util.DateUtil._
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.behavior.KeyBehavior
import net.metrosystems.base.web.component.label.MSLabel
import net.metrosystems.base.web.component.textfield.MSRichGenTextField
import net.metrosystems.base.web.model.VarModel
import net.metrosystems.base.web.RootApp
import net.metrosystems.ufm.common.calc.ArtVarGeb
import net.metrosystems.ufm.orderschema.osdefinition.entity.OSArticleSearchGlue
import net.metrosystems.ufm.orderschema.osdefinition.OSDetailsScreen
import net.metrosystems.base.web.component.button.MSAjaxButton

@serializable
class OSArticleSearchPanel(id: String, mainPage: OSDetailsScreen) extends Panel(id) {

  //vars for validation
  var artnores = ""
  var descres = ""
  var varnores = ""
  val puar = mainPage.rootPageParameters.get("paramPUAR").toInt()
  var isArticleBlockVisible = false
  
  MSLabel("puar", VarModel(mainPage.rootPageParameters.get("paramPUAR").toInt()),this )

  var searchform = new Form("searchform") {
    //    override def wantSubmitOnNestedFormSubmit() = {
    //      false
    //    }

  }
  add(searchform)
  searchform.setOutputMarkupId(true)

  var srchartno = MSRichGenTextField[String]("srch_artno", VarModel(artnores,artnores_=), searchform )
  srchartno.add(new PatternValidator("[0-9<>=,; ]+"))
  
  var srchdesc = MSRichGenTextField[String]("srch_desc", VarModel(descres, descres_=), searchform)
  
  var srchvarno = MSRichGenTextField[String]("srch_varno", VarModel(varnores,varnores_=), searchform)
  srchvarno.add(new PatternValidator("[0-9<>=,; ]+"))

  
  def selectedOSDef()= mainPage.selGroup.getSelectedDef()

  var searchbtn = MSAjaxButton("searchbtn",
    (target: AjaxRequestTarget, form: Form[_]) => {
      onExecute(target)
    },
    (target: AjaxRequestTarget, form: Form[_]) => {
      log.error("error on Ajax communication :")
    });

  searchform add (searchbtn)
  searchform.setDefaultButton(searchbtn)
  
  /* To add the enter key behavior */
//  searchform.add(new RuturnBehavior(onExecute))
  searchform.add(KeyBehavior(13, onExecute))
  
  
  def onExecute = (target: AjaxRequestTarget) => {
    try {
      log.info("Start: OS article search clicked"); val startTime = getLogTime
      mainPage.removeMsg(target)
      if (artnores == null && descres == null) {
        mainPage.showInfo("ReqArtFilter", target)
      } else {
        val searchGlue = new OSArticleSearchGlue()
        val actList = searchGlue.loadFilter(artnores, descres, varnores, mainPage.rootPageParameters.get("paramPUAR").toInt(), selectedOSDef.get.validFrom, selectedOSDef.get.validTill)
        /*val artDCSt =  searchGlue.getValidArticles(selectedOSDef.get.validFrom, puar)
	           val filteredArtList = artList.map(art => ArtVarGeb(art.art_no, art.varnr, art.gebi_nr)) intersect artDCSt
	           val actList = artList.filter(art => filteredArtList.find(avg => avg==ArtVarGeb(art.art_no,art.varnr,art.gebi_nr)).size > 0)*/

        if (!actList.isEmpty) {
          val aResult = new OSArticleResultPanel("articleResultPanel", actList.toList, mainPage)
          aBlock addOrReplace aResult
          isArticleBlockVisible = true
          target add aBlock
        } else
           mainPage.showInfo("osArticleNotFound", target)
      }
      log.info("End: OS article search clicked" + getLogDuration(startTime))
    } catch {
      case e: Exception => {
        log.error("Article searh is failed for a given criteria:" ,e)
         mainPage.showInfo("osArticleSearchFailed", target)
      }
    }
  }//end of onExecute  
  
  
  val aBlock = new WebMarkupContainer("articleBlock") {
    override protected def onConfigure() = {
      setVisibilityAllowed(isArticleBlockVisible)
    }
  } //end of artDcBlock wmc def   
  aBlock.setOutputMarkupId(true)
  aBlock.setOutputMarkupPlaceholderTag(true)
  
  
  add(aBlock)

  /* Start Form processing via Ajax ... . 
  * be sure that all FormComponents are already added to the form!!!*/
  AjaxFormValidatingBehavior.addToAllFormComponents(searchform, "onblur");
}