package net.metrosystems.ufm.supplierassignment
import java.util.{Date, Locale}
import net.metrosystems.base.web.RootApp
import net.metrosystems.base.web.RootWebpage
import net.metrosystems.base.web.component.panel.EmptyPanel
import net.metrosystems.base.web.session.RootSession
import net.metrosystems.ufm.common.calc.{ArtVarGeb, CalcRoutine}
import net.metrosystems.base.web.component.MSModalWindow
import net.metrosystems.ufm.supplierassignment.entity._
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.ufm.supplierassignment.comp.SuppAssArtExSearchPanel
import net.metrosystems.ufm.supplierassignment.comp.SuppAssArtExSearchModel
import net.metrosystems.base.util.DateUtil
import net.metrosystems.ufm.common.user.UserRole
import net.metrosystems.base.web.component.link.MSAjaxLink
import net.metrosystems.ufm.common.util.UFMUtils
import scala.annotation.serializable
import scala.math.BigDecimal.javaBigDecimal2bigDecimal
import scala.collection.mutable.ListBuffer
import scala.collection.mutable.HashMap
import org.apache.wicket.request.mapper.parameter.PageParameters
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.Component
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.ajax.markup.html.AjaxLink
import org.apache.wicket.behavior.Behavior
import org.apache.wicket.markup.head.IHeaderResponse
import org.apache.wicket.request.http.handler.RedirectRequestHandler
import org.apache.wicket.extensions.ajax.markup.html.modal.ModalWindow
import org.apache.wicket.markup.head.OnLoadHeaderItem




/**
 * @author: H. Weber
 */

class SupplierAssignmentScreen(val pageParameters: PageParameters = new PageParameters()) extends RootWebpage(pageParameters){

  setOutputMarkupId(true)	

  def pageCaption: String = { "SupplierAssignment" };
  def content(): String = { "Supplier Assignment" };
  def buttonPanel = new EmptyPanel("buttonPanel")
  def yellowPanel() = { new EmptyPanel("yellowPanel") }

  var filterImg = false
  
  val formSA = new Form("formSA")
  this add (formSA)
  formSA.setOutputMarkupId(true)
  
  val wmcSA = new WebMarkupContainer("wmcSA")
  formSA add wmcSA
  wmcSA.setOutputMarkupId(true)
  
  /**
   *  Exchange Article dialogue modal window
   */
  val mainPage = this
  var modalform= new Form("modalform"){}
  var modal = new MSModalWindow("modalsearch")
  modal.setInitialWidth(820)
  modal.setInitialHeight(600)
  modalform add modal
  mainPage.add(modalform)

  
  /**
   * Determine Page Parameters
   */
  val art_nr = if (!rootPageParameters.get("artnr").isEmpty()) rootPageParameters.get("artnr").toInt() else 120502
  val varno = if(!rootPageParameters.get("varnr").isEmpty()) rootPageParameters.get("varnr").toInt() else 1
  val gebi = if(!rootPageParameters.get("gebinr").isEmpty()) rootPageParameters.get("gebinr").toInt() else 1
//  val orderDate: Date = if(!rootPageParameters.get("orderDate").isEmpty()) DateUtil.getDate(rootPageParameters.get("orderDate").toString()) else DateUtil.getShiftedDay(DateUtil.today, -12) // DateUtil.getShiftedDay(DateUtil.today, -2)// DateUtil.today //DateUtil.getPriviousDayDate(DateUtil.today)
  // order day can only be today!
  val orderDate: Date = if(!rootPageParameters.get("orderDate").isEmpty()) DateUtil.getDate(rootPageParameters.get("orderDate").toString()) else DateUtil.today // DateUtil.getShiftedDay(DateUtil.today, -2)// DateUtil.today //DateUtil.getPriviousDayDate(DateUtil.today)  
  val deliveryDayDC: Date = if(!rootPageParameters.get("deliveryDayDC").isEmpty()) DateUtil.getDate(rootPageParameters.get("deliveryDayDC").toString()) else DateUtil.getShiftedDay(DateUtil.today, 1)// DateUtil.getShiftedDay(DateUtil.today, -2)// DateUtil.today //DateUtil.getPriviousDayDate(DateUtil.today)  
  val deliveryDayStore: Date = if(!rootPageParameters.get("deliveryDayStore").isEmpty()) DateUtil.getDate(rootPageParameters.get("deliveryDayStore").toString()) else DateUtil.getShiftedDay(DateUtil.today, 2)// DateUtil.getShiftedDay(DateUtil.today, -2)// DateUtil.today //DateUtil.getPriviousDayDate(DateUtil.today)  
  val cutOff = if(!rootPageParameters.get("cutOff").isEmpty()) rootPageParameters.get("cutOff").toInt() else 1
  val articlesWithQuantitiesEnabled = if(!rootPageParameters.get("articlesWithQuantitiesEnabled").isEmpty()) rootPageParameters.get("articlesWithQuantitiesEnabled").toBoolean() else false
  val storesWithQuantitiesEnabled = if(!rootPageParameters.get("storesWithQuantitiesEnabled").isEmpty()) rootPageParameters.get("storesWithQuantitiesEnabled").toBoolean() else false  
  log.info("Pageparams: ART_NR: "+art_nr+ " / VAR: " +varno+ " / GEBI_NR: " +gebi+ " / OrderDate: " +orderDate+ " / Cut Off: " +cutOff + " / deliveryDayDC: " +deliveryDayDC + " / deliveryDayStore: " +deliveryDayStore + " / articlesWithQuantitiesEnabled: " +articlesWithQuantitiesEnabled + " / storesWithQuantitiesEnabled: " +storesWithQuantitiesEnabled)
  
  /** load additional Article Information from In-Memory */
  val selectedArtID = new ArtVarGeb(art_nr, varno, gebi)
  val artInfo = RootApp.proxyMD.getArticleInfoMap(orderDate,selectedArtID).get(selectedArtID)

 /**
   * create SuppAssFilterEntity with the page parameters from the Supplier Assignment legacy screen
   */
  val suppAssFilterEntity = new SuppAssFilterEntity(artInfo.get.projId, orderDate, deliveryDayDC, deliveryDayStore, cutOff)

  
  /**
   * Get overall Information on Article DC Store Level for Supplier Assignment
   */
  val filterEntity = {artInfo match {
    case Some(e) => new ArtExchangeFilterEntity(None, None, None, Option(UFMUtils.getsubStr(e.articleDescription)))
    case None => new ArtExchangeFilterEntity(None,None,None,None) // TODO give message into feedback panel as selected article was not found in In memory!!
    }}
  val suppAssGlue = new SupplierAssignmentGlue()
  val suppAssArticles = suppAssGlue.loadSuppAssArticle(filterEntity , suppAssFilterEntity)
  
  /** 
   * get Article Quantity Information to display 
   * ModalWindow - Header from Master Entity 
   */
  val searchEntity = suppAssArticles.find( searchArtVarGebi 
     => searchArtVarGebi.artNo == art_nr 
     && searchArtVarGebi.varNo == varno
     && searchArtVarGebi.bundleNo == gebi)
 

  
  
  
     
 /** Modal Window Definition */
  val artSearch = new SuppAssArtExSearchModel(modal.getContentId(), modal, Option(this), searchEntity,artInfo, orderDate, deliveryDayStore, cutOff, suppAssFilterEntity )
  modal.setContent(artSearch)
 
  /** Popup Target defined */
  def openPopup = MSAjaxLink("openPopup",
    (target: AjaxRequestTarget) => {
      target.prependJavaScript("Wicket.Window.unloadConfirmation = false;");
      modal.show( target );
    }, modalform)
  modalform.setOutputMarkupId(true)

  /** JQuery Solution to Popup Modal Window */
  mainPage add (new Behavior() {
    override def renderHead(comp: Component, response: IHeaderResponse) {
      val jQueryString = "jQuery('#openPopup').trigger('click');"
//      response.renderOnLoadJavaScript( jQueryString );
      response.render(OnLoadHeaderItem.forScript(jQueryString))
    } //end of renderHead()
  }) //end of add 
  
  modal.setCloseButtonCallback(new ModalWindow.CloseButtonCallback() {
	  def onCloseButtonClicked(target: AjaxRequestTarget) : Boolean = {
	    log.info("closed article exchange modal window")
	    onAbortSearch(target)
	    true
	  }
  })
  
  
  /** Define recall SupplierAssignment Screen UFM2 after press "cancel" */
  def onAbortSearch = (target: AjaxRequestTarget) => {
    log.info("...called onAbort")
    target.add(getPage())
    modal.close(target)
    articleExchangeFinished()
  } 
  
  
  /**
   * To know whether the logged in user capable of read and write operations or only read or no access
   * In no access case we should not give the menu item itself.
   */
  def getSuppAssUserRole() = {
    var lbUsrRoles: ListBuffer[Int] = new ListBuffer()
    var usrRole = UserRole.READ
    try {
      val optUsrEnty = getSession().asInstanceOf[RootSession].userRoles
      optUsrEnty.foreach(ue => lbUsrRoles.append(ue.funcID))
      if (lbUsrRoles.contains(UserRole.ADMIN) || lbUsrRoles.contains(UserRole.SC) || lbUsrRoles.contains(UserRole.CM)) {
        usrRole = UserRole.FULLACCESS
      } else if (lbUsrRoles.contains(UserRole.READ)) {
        usrRole = UserRole.READ
      } else if (lbUsrRoles.contains(UserRole.STORE) || lbUsrRoles.contains(UserRole.STORE2)) {
        usrRole = UserRole.NOACCESS
      }
    } catch {
      case e: Throwable => log.error("getSuppAssUserRole operation is failed:" ,e)
    } finally { log.info("getSuppAssUserRole status:" + usrRole) }

    usrRole
  } //end of getSuppAssUserRole  
 
  /**
   * this method is being called from the result panel to signal that the distribution is finished successful 
   * and data is saved to the database.
   * Now the main page can handle the process further e.g. refresh data 
   * In this case it will call the legacy url for supplier assignment in legacy supplier assignment screen
   * a refresh will be automatically done.
   */
  def articleExchangeFinished() = {
    callSupplierAssignment
  }
  
  /**
   * This method will take care to put all necessary information into the session and then build up 
   * an URL for supplier assignment and call that URL
   */
  def callSupplierAssignment() = {
    val session = getSession().asInstanceOf[RootSession]
    val appUrl = session.appURL
    val legacyUrl = appUrl.substring(0, appUrl.indexOf("/new"))
    val utils = new UFMUtils()
    val menu = "call_supplier_assignment_from_article_exchange"
    val url = legacyUrl + "/new.do?menu=" + menu + "&locale=" + session.getLocale().toString()

    //Set the required data
    setParametersIntoContext (session.userId(), deliveryDayStore, cutOff, articlesWithQuantitiesEnabled, storesWithQuantitiesEnabled)
    
    //Call Supplier Communication
    log.debug("calling Suppl Communication with following URL: " + url)
    getRequestCycle().scheduleRequestHandlerAfterCurrent(new RedirectRequestHandler(url))    
  }
  
  def setParametersIntoContext (userId : String , delDay : Date, cutOff : Int, articlesWithQuantitiesEnabled : Boolean, storesWithQuantitiesEnabled: Boolean) = {
    val ctx = UFMUtils.getContext()

    ctx.unbind(userId + "delDayStore")
    ctx.bind(userId + "delDayStore", delDay)

    ctx.unbind(userId + "cutOff")
    ctx.bind(userId + "cutOff", cutOff)
    
    ctx.unbind(userId + "articlesWithQuantitiesEnabled")
    ctx.bind(userId + "articlesWithQuantitiesEnabled", articlesWithQuantitiesEnabled)

    ctx.unbind(userId + "storesWithQuantitiesEnabled")
    ctx.bind(userId + "storesWithQuantitiesEnabled", storesWithQuantitiesEnabled)

  }
  
}