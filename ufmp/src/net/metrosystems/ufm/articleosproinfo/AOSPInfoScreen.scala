package net.metrosystems.ufm.articleosproinfo

import org.apache.wicket.request.mapper.parameter.PageParameters
import net.metrosystems.base.web.RootWebpage
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.component.panel.EmptyPanel
import net.metrosystems.base.util.UFMLogger.log
import org.apache.wicket.markup.html.image.Image
import org.apache.wicket.request.resource.ContextRelativeResource
import org.apache.wicket.markup.html.WebMarkupContainer
import scala.collection.mutable.ListBuffer
import net.metrosystems.ufm.articleosproinfo.entity.{ AOSPSelEntity, AOSPInfoEntity, AOSPInfoGlue }
import net.metrosystems.ufm.articleosproinfo.comp.AOSPInfoPanel
import net.metrosystems.ufm.articleosproinfo.comp.AOSPYellowPanel

class AOSPInfoScreen(val pageParameters: PageParameters = new PageParameters()) extends RootWebpage(pageParameters) {

  def pageCaption(): String = { "Article-Information" }
  def content(): String = { "ArticleInformation Screen" }

  var filterImg = false
  var lbArtList = ListBuffer[AOSPInfoEntity]()

  /** To decide whether the search results need to be shown or not */
  var showData = false;
  /** Yellow Panel --Button Panel and Empty image */
  var yelPanel: AOSPYellowPanel = null
  def yellowPanel = getYellowPanel
  def getYellowPanel(): AOSPYellowPanel = {
    if (yelPanel == null) { yelPanel = new AOSPYellowPanel("yellowPanel", pageParams, this) }
    yelPanel
  } //end getYellowpanel

  def buttonPanel = new EmptyPanel("buttonPanel")

  val imageWmc = new WebMarkupContainer("imageWmc") {
    override protected def onConfigure() = {
      setVisibilityAllowed(!showData)
    }
  } //end of imageWmc     
  imageWmc.setOutputMarkupId(true)
  imageWmc.setOutputMarkupPlaceholderTag(true)
  this.add(imageWmc)

  val img = new Image("empty", new ContextRelativeResource("/img/emptySet.png"))
  imageWmc.add(img)

  lazy val pageParams = loadPageParams
  def loadPageParams = {
    pageParameters
  }

  var selEntity = getSelEntity

  def getSelEntity = {
    log.debug("getSelEntity called with page paramenters :" + pageParameters)
    var entity: AOSPSelEntity = null
    if (pageParameters.get("paramArticleNos") != null && (!pageParameters.get("paramArticleNos").equals(""))) {
      val artNrs = pageParameters.get("paramArticleNos").toString()
      entity = new AOSPSelEntity(artNrs)
    }
    entity
  }
  /**
   * Switch webmarkupcontainer's On/Off
   */
  def setVisibilityStatus(): Unit = {
    if (lbArtList.size == 0) {
      this.showData = false
      img.setVisible(true)
    } else {
      this.showData = true
      img.setVisible(false)
    }
  } //end of setVisibilityStatus

  if (selEntity != null) {
    try {
      lbArtList = new AOSPInfoGlue(selEntity).getArtInfoEntites()
    } catch {
      case sqlE: Exception => {
        log.error("Load all Articles failed (SQL):" ,sqlE)
      }
      case e: Exception => {
        log.error("Load all Articles failed:" ,e)
      }
    }
  }

  setVisibilityStatus

  val showDataWmc = new WebMarkupContainer("showDataWmc") {
    override protected def onConfigure() = {
      setVisibilityAllowed(showData)
    }
  } //end of showDataWmc  def   
  showDataWmc.setOutputMarkupId(true)
  showDataWmc.setOutputMarkupPlaceholderTag(true)
  this.add(showDataWmc)

  val asopPanel = new AOSPInfoPanel("aosppanel", lbArtList.toList, this)
  showDataWmc.add(asopPanel)

  override def onInitialize() {
    super.onInitialize()
    this.add(showDataWmc)
    this.menulv.setVisibilityAllowed(false)
  }

}