package net.metrosystems.base.web

import java.util.Locale
import scala.annotation.serializable
import scala.collection.JavaConversions.{ asJavaList, seqAsJavaList }
import scala.collection.mutable.ListBuffer
import org.apache.wicket.{ AttributeModifier, MarkupContainer }
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.markup.html.{ WebMarkupContainer, WebPage }
import org.apache.wicket.markup.head.IHeaderResponse
import org.apache.wicket.markup.html.link.{ AbstractLink, PopupSettings }
import org.apache.wicket.markup.html.list.ListItem
import org.apache.wicket.markup.html.panel.{ Fragment, Panel }
import org.apache.wicket.model.ResourceModel
import org.apache.wicket.request.http.handler.RedirectRequestHandler
import org.apache.wicket.request.mapper.parameter.PageParameters
import org.apache.wicket.request.resource.PackageResourceReference
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.behavior.JQueryBehavior
import net.metrosystems.base.web.behavior.KeepAliveBehavior
import net.metrosystems.base.web.component.label.MSLabel
import net.metrosystems.base.web.component.panel.CSSFeedbackPanel
import net.metrosystems.base.web.menu.{ ExternalURLink, WWSMenuItem, WWSMenuItemLink, WWSMenuItemList }
import net.metrosystems.base.web.session.{ RootSession, RootSessionGlue }
import net.metrosystems.base.web.welcome.Welcome
import net.metrosystems.test.mixinprocess.Mbo
import net.metrosystems.test.stockassignshow.{ StockAssignStoreScreen, StockAssignmentShow }
import net.metrosystems.ufm.common.user.UserRole.{ ADMIN, CM, READ, SC, STORE, STORE2 }
import net.metrosystems.ufm.generalparameter.GeneralParameter
import net.metrosystems.ufm.orderinfo.OrderInfoScreen
import net.metrosystems.ufm.orderschema.osdefinition.OSDetailsScreen
import net.metrosystems.ufm.orderschema.osgroupmaintenance.OSGroupScreen
import net.metrosystems.ufm.orderschema.osstoregroupmaintenance.OSStoreScreenMaintenance
import net.metrosystems.ufm.stockassignment.StockAssignmentScreen
import net.metrosystems.ufm.stockorder.StockOrderScreen
import net.metrosystems.ufm.stockordercorr.StockOrderCorrScreen
import net.metrosystems.ufm.storequantities.StoreQtyScreen
import net.metrosystems.ufm.totalOrderAmount.TotalOrderAmount
import org.apache.wicket.ajax.markup.html.AjaxLink
import net.metrosystems.base.web.component.link.MSLink
import org.apache.wicket.markup.html.list.ListView
import org.apache.wicket.markup.html.link.Link
import net.metrosystems.ufm.ordermaintenance.OMScreen
import scala.collection.mutable.HashMap
import org.apache.wicket.util.collections.MicroMap
import org.apache.wicket.model.Model
import scala.collection.JavaConversions.mutableMapAsJavaMap
import net.metrosystems.ufm.jobcontrol.JobControlScreen
import net.metrosystems.ufm.common.util.articlesearch.entity.ArtResultEntity
import net.metrosystems.ufm.common.util.articlesearch.entity.ArtSearchParentParamEntity
import net.metrosystems.ufm.template.TemplateScreen
import net.metrosystems.ufm.dsd.DSDOrdScreen
import net.metrosystems.base.web.model.VarModel
import net.metrosystems.ufm.supplierassignment.SupplierAssignmentScreen
import net.metrosystems.ufm.storeordertransfer.StOrdTransferScreen
import net.metrosystems.ufm.pricemaintenance.PMScreen
import net.metrosystems.ufm.project.ProjectScreen
import net.metrosystems.ufm.projectarticle.ProjectArtScreen
import net.metrosystems.ufm.articleosproinfo.AOSPInfoScreen
import net.metrosystems.ufm.reportsUI.ReportsScreen
import net.metrosystems.ufm.common.reportbox.ReportBoxScreen
import net.metrosystems.ufm.orderstatus.OrderStatusHelper
import net.metrosystems.ufm.common.masterdata.AssortmentEntity
import net.metrosystems.ufm.supplierassignment.SAScreen
import net.metrosystems.ufm.changepassword.ChangePwdScreen
import net.metrosystems.base.web.ufmlogin.UFMLogoutPage
import org.apache.wicket.markup.head.CssHeaderItem
import org.apache.wicket.request.resource.CssResourceReference
import net.metrosystems.ufm.orderimport.OIScreen
import net.metrosystems.ufm.palfactor.PalFactorScreen
import net.metrosystems.ufm.multisupplierassign.MultiSupplierAssignScreen
import net.metrosystems.ufm.order.selfservicestock.comp.SelfServiceStockOrderScreen
import net.metrosystems.ufm.stockmovement.StockMovementScreen
import net.metrosystems.ufm.vkpricemaintenance.VKPMScreen
import net.metrosystems.ufm.storegroup.STGScreen
import net.metrosystems.ufm.storeDistribution.STDScreen
import net.metrosystems.ufm.userroleaccess.UserRoleAccessScreen
import net.metrosystems.ufm.userroleaccess.UserRoleAccessUtil
import net.metrosystems.ufm.StoreExclusion.StoreExclusionScreen
import net.metrosystems.ufm.sendmessage.SendMessageScreen
import org.apache.wicket.ajax.AjaxSelfUpdatingTimerBehavior
import org.apache.wicket.extensions.ajax.markup.html.modal.ModalWindow
import net.metrosystems.base.web.component.link.MSAjaxLink
import org.apache.wicket.util.time.Duration
import net.metrosystems.base.web.component.MSModalWindow
import net.metrosystems.base.web.welcome.entity.RecieveMessageEntity
import net.metrosystems.base.web.welcome.RecieveMessageHomePanel
import net.metrosystems.base.web.welcome.Welcome
import org.apache.wicket.markup.html.pages.RedirectPage
import org.apache.wicket.Page
import net.metrosystems.ufm.common.user
import net.metrosystems.base.web.component.util.MSCompSettings
import net.metrosystems.ufm.preorderstore.PreOrderStoreScreen
import net.metrosystems.ufm.preordering.PreOrderingScreen
import net.metrosystems.ufm.preorderingDistribution.PreOrderingDistScreen
import net.metrosystems.ufm.storetourmaintenance.STMScreen

object RootWebpage {
  // used for Implementation of AjaxIndicatorAware IF
  val AJAXVEIL = "ajaxveil"
  val rtSesGlue = new RootSessionGlue()
  //Below five combination of roles present in then Legacy system.
  //These are defined in UserRole
  val COMMON = List(ADMIN, CM)
  val COMMON_SC=COMMON.::(SC)
  val READ_SC = COMMON ::: List(READ, SC)
  val READ_SC_DC = COMMON ::: List(READ, SC)
  val READ_SC_STORE2 = COMMON ::: List(READ, SC, STORE2)
  val READ_SC_STORE_STORE2 = COMMON ::: List(READ, SC, STORE, STORE2)

  /*
   * US1440
   * Roles zb 6 and 9 are not allowed to open screen 
   */
  val STKORD_NO_MENU_ITME = List(STORE, STORE2)

  val msgTypeInfo = "info"
  val msgTypeError = "error"
}

/**
 * This class is the base Page - all classes that extends that page are under setAuthorizationStrategy - set in RootApp
 */

abstract class RootWebpage(var rootPageParameters: PageParameters = null) extends WebPage {

  log.trace("... construction of RootWebpage starting :" + rootPageParameters)
  
   if(getPageParam != "")
   log.info(getPageParam +" submitparameters :" + rootPageParameters)

  val markup = this // needed in Fragment below ...

  override def renderHead(response: IHeaderResponse) {
    //    response.renderCSSReference(new PackageResourceReference(classOf[RootApp], "ufmplus.css"));
    response.render(CssHeaderItem.forReference(new CssResourceReference(classOf[RootApp], "ufmplus.css")))
  }
  
 /*
  * To get transaction begin
  * when it comes any of screen
  * */
  def getPageParam(): String = {
    try {
      if (rootPageParameters.get("tranBegin").toString == null) ""
      else rootPageParameters.get("tranBegin").toString
    } catch {
      case e: Exception => ""
    }
  }

  val modals = new MSModalWindow("modalsp")
   
    
   this add modals

  def yellowPanel: WebMarkupContainer
  def pageCaption: String
  def title = { "UFM - Next Generation - " + pageCaption }

  def buttonPanel: Panel

  //  val logoMS = new AjaxLink("logoMS") {
  //    def onClick(target: AjaxRequestTarget) {
  //    }
  //  }
  //  this add logoMS

  //  <!-- Feedbackpanel will be rendered if ERRORS occured -->
  val feedbackPanel = (new CSSFeedbackPanel("feedback")).setOutputMarkupId(true)

  //  <!-- Create MENU -->

  //  val filteredMenuList = constructMenu() //.filter(_.isAllowed(1073741823))
  val rootSession = getSession().asInstanceOf[RootSession]
  var userAccess = rootSession.userAccessSelMap
  val userRoles = new ListBuffer[Int]()
  val puarList = rootSession.preferredPuars.map(_.eksg)
  val userSidList = rootSession.userStores.map(_.toInt).toList
  //val userId = rootSession.userId()
  val appUrl = rootSession.appURL
  //No used variable
  lazy val legacyUrl = {
    if (RootApp.isLocal)
      //mapped to local oc4j
      "http://localhost:8888/ufmxd/de/mgb/v3"
    else
      appUrl.substring(0, appUrl.indexOf("/new"))
  }
  /*
   * The below variables are used to display header information user name and version
   */
  val userName = getI18n("app_username") + ": " + rootSession.userName
  val version = getI18n("app_version") + ": " + RootApp.pVersion
  val userAndVersion = userName + "  " + version
  val repMessage = MSLabel("repMsg", VarModel(""))
  repMessage.setOutputMarkupId(true)
 var timezone=RootApp.timeZone
  if(RootApp.appServerTimeZone.equalsIgnoreCase(RootApp.timeZone)){
    timezone = RootApp.appServerTimeZone
  }
  var timer=RootApp.timerStatus
  val wmc = new WebMarkupContainer("wmc")
  wmc.setOutputMarkupId(true)
  this.add(wmc)

  val menulv = new ListView("menu", asJavaList(constructMenu())) {
    log.debug("Menu Called : " + getSession().asInstanceOf[RootSession].getLocale())
    /**
     * used in Link AND List - extracted for Single Point Of Maintenance
     * WICKET1.5
     */

    def getMenuItemLinkFragment(mil: WWSMenuItemLink): MarkupContainer = {
      val frag = new Fragment("fragmentplaceholder", "menuitemlink", markup);
      //function that acts as action for MSLink
      def openPage() = {
        //Switch Language
        if (mil.clsToLoad == null) {
          val (language, country) = mil.key.replace("_", "").splitAt(2)
          rootSession.setLocale(new Locale(language, country))
        }
        setResponsePage(Option(mil.clsToLoad).getOrElse(classOf[Welcome]), mil.pageParam.getOrElse(null))

      }
      var menuLink: AbstractLink = null
      var popupSett: PopupSettings = null

      if (mil.targetwindow.isDefined) {
        //Pop-up settings are used to define the settings given in WWSMenuItem
        //as Option(windowName, height, width). The isDefined method is useful
        //to find out if the Option has value or not
        popupSett = new PopupSettings(mil.targetwindow.get._1, PopupSettings.RESIZABLE | PopupSettings.SCROLLBARS)
        popupSett.setHeight(mil.targetwindow.get._2)
        popupSett.setWidth(mil.targetwindow.get._3)
        //menuLink.setPopupSettings(popupSett)
      }

      if (mil.key.equals("menu_order_status_notified")
        || mil.key.equals("menu_order_status_ordered")
        || mil.key.equals("menu_order_status_open")) {
        menuLink = new Link("menulink") {
          def onClick() {
            val mesg = new OrderStatusHelper().initRepDesc(mil.key)
            showMsgWithOutTarget(mesg, "info")
          }
        }
      } else {
        menuLink = new MSLink("menulink", openPage, mil.key) {
          if (popupSett != null) setPopupSettings(popupSett)
        }
      }

      /*Added AttributeModifier id to the menu labels , so that when the html is rendered , it is visible
       * with id = classname. This is used for QTP Automation */
      menuLink.add(MSLabel("menulinklabel", getI18n(mil.key))).add(new AttributeModifier("id", mil.key))
      frag.addOrReplace(menuLink)
    }

    /**
     * The external link fragment is used to call legacy application via Servlet
     * with menu key and locale as parameters. The Servlet class then redirects
     * to the respective page of legacy application
     */
    def getExternalLinkFragment(elf: ExternalURLink): MarkupContainer = {
      val frag = new Fragment("fragmentplaceholder", "menuitemlink", markup);

      var popupSett = new PopupSettings(PopupSettings.STATUS_BAR
        | PopupSettings.SCROLLBARS)
      if (elf.key.equals("mainmenu_Reports_box")) popupSett.setHeight(150) else popupSett.setHeight(650)
      popupSett.setWidth(650)
      var extLink: AbstractLink = null
      var removeSession = true
      if (elf.key.equals("menu_order_status_notified")
        || elf.key.equals("menu_order_status_ordered")
        || elf.key.equals("menu_order_status_open")) {
        val urltoLoad = legacyUrl + "/reportmessage.jsf?menu=" + elf.key + "&newLocale=" + rootSession.getLocale().toString()
        extLink = new AjaxLink("menulink") {
          //      $('#repMsg').load('http://localhost:8888/ufmxd/de/mgb/v3/reportmessage.jsf?menu=menu_order_status_notified&newLocale=pt_PT', function(response){document.getElementById('mainform:output_report_message_button').click();})        
          val loadStyle = "$('#" + feedbackPanel.getMarkupId() + "').addClass('feedbackPanel')"
          val loadScript = "$('#" + feedbackPanel.getMarkupId() + "').load('" + urltoLoad + "', function(response){document.getElementById('mainform:output_report_message_button').click();})"
          def onClick(target: AjaxRequestTarget) {
            target.add(wmc)
            target.appendJavaScript(loadStyle)
            target.appendJavaScript(loadScript)
          }
        }
        //The above three menu items are not assigned id because the java script added is not working  
        extLink.add(MSLabel("menulinklabel", getI18n(elf.key)).add(new AttributeModifier("id", elf.key)))
      } else {
        extLink = new Link("menulink") {
          if (elf.key.equals("menu_store_order_transfer")
            || elf.key.equals("menu_article_orderscheme_project_info")
            || elf.key.equals("mainmenu_Reports_box")) {
            popupSett.setWindowName(getI18n(elf.key))
            setPopupSettings(popupSett)
            removeSession = false
          }
          def onClick() {
            redirectToLegacy(legacyUrl + "/new.do?menu=" + elf.key + "&locale=" + rootSession.getLocale().toString())
            if (removeSession) rootSession.invalidate()
          }

        }
        /*Added AttributeModifier id to the menu labels , so that when the html is rendered , it is visible
       * with id = classname. This is used for QTP Automation */
        extLink.add(MSLabel("menulinklabel", getI18n(elf.key))).add(new AttributeModifier("id", elf.key))
      }

      //      extLink.add(MSLabel("menulinklabel", getI18n(elf.key)))//.add (new AttributeModifier("id", elf.key))
      frag.add(extLink)
    }

    /*
     * This method used to redirect to the external URL at least the legacy URL
     */
    def redirectToLegacy(url: String) = {
      getRequestCycle().scheduleRequestHandlerAfterCurrent(new RedirectRequestHandler(url))
    }

    def getMenuItemListFragment(mil: WWSMenuItemList): MarkupContainer = {
      val frag = new Fragment("fragmentplaceholder", "menuitemlist", markup);
      // isallowed is the no of roles added (as 7 for rwx on unix)
      //commented because rework needed in future
      val filteredSubMenuList = mil.subMenuList //.filter(_.isAllowed(1073741823));
      frag.add(MSLabel("submenucaption", mil.caption))
      frag.add(new ListView("submenu", filteredSubMenuList) {
        def populateItem(item: ListItem[WWSMenuItem]) {
          item.getModelObject match {
            case mil: WWSMenuItemLink => {
              item.add(getMenuItemLinkFragment(mil));
            }
            case mil: WWSMenuItemList => {
              item.add(getMenuItemListFragment(mil));
            }
            /*case elf: ExternalURLink => {
              item.add(getExternalLinkFragment(elf));
            }*/
            case _ => {
              log.error("missing :-(MenuItemLink ...")
            }
          }
        }
      })
    }

    def populateItem(item: ListItem[WWSMenuItem]) {
      item.getModelObject match {
        case mil: WWSMenuItemLink => {
          item.add(getMenuItemLinkFragment(mil));
        }
        case mil: WWSMenuItemList => {
          item.add(getMenuItemListFragment(mil));
        }
        /*case elf: ExternalURLink => {
          item.add(getExternalLinkFragment(elf));
        }*/
        case _ => {
          // THAT SHOULD NEVER HAPPEN !!!
          log.error("missing :-(")
        }
      }

    }
  }


  override def onInitialize() {
    log.trace("entering onInitialize()")
    super.onInitialize()
    //IM20730005 the keepAliveBehavior un-commented to avoid session expire
    this add (new KeepAliveBehavior(4))
    this add (MSLabel("userinfo", userAndVersion))
    this add (MSLabel("usertimerOn", timer))
    this add (MSLabel("usertimezone", timezone))
    this add repMessage
    this add (feedbackPanel)

    this add yellowPanel

    this add MSLabel("title", title)

    this add MSLabel("pagecaption", pageCaption)

    this add buttonPanel
    wmc addOrReplace (menulv)
    //this add (new IFrameBehavior()) 
    this add (new JQueryBehavior())

    log.trace("leaving onInitialize()")
  }
  /*
   * This method construct the menu which looks similar to the 
   * legacy menu based on the user access rights.
   */
  def constructMenu(): List[WWSMenuItem] = {
    //0   NOACCESS
    //1   FULLACCESS
    //3   READ    Reading User
    //4   ADMIN   Administrator
    //5   CM  Category Manager **REMOVED**
    //6   BKZ Store
    //7   SC  Supply-Chain
    //8   CMCB    CB+CM (single SL)
    //9   BKZ2    Store 2
    val rtSes = getSession().asInstanceOf[RootSession]
    val userId = rtSes.userId()
    val userLocale = rtSes.getLocale()
    val userPuar = rtSes.getEksg(true)
    var popupPageParams = new PageParameters()
    popupPageParams.add("userid", userId)
    popupPageParams.add("locale", userLocale)
    popupPageParams.add("eksg", userPuar)

    println("userId : " + userId + "userLocale  :" + userLocale + "userPuar  :" + userPuar)

    val userEntityList = RootWebpage.rtSesGlue.getLoggedInUser(userId)
    userEntityList.foreach(usrEntity => userRoles.append(usrEntity._funcID))

    val ufmStart = List[WWSMenuItem](
      //WWSMenuItem("mainmenu_home", Option(new PageParameters())),
      WWSMenuItem("mainmenu_home", classOf[Welcome]),
      WWSMenuItem("mainmenu_changepw", classOf[ChangePwdScreen]),
      WWSMenuItem("mainmenu_logout", classOf[UFMLogoutPage]))

    val ufmMasterData = ListBuffer[WWSMenuItem]()
    val priceMaintenance = ListBuffer[WWSMenuItem]()
    val sortiment = ListBuffer[WWSMenuItem]()
    val preOrdering = ListBuffer[WWSMenuItem]()
    val ordering = ListBuffer[WWSMenuItem]()
    val reports = ListBuffer[WWSMenuItem]()
    val orderstatus = ListBuffer[WWSMenuItem]()
    val lang = ListBuffer[WWSMenuItem]()
    val sendMessage= ListBuffer[WWSMenuItem]()
    val locale = ListBuffer[WWSMenuItem](
      WWSMenuItem("de_DE"),
      WWSMenuItem("en_EN"),
      WWSMenuItem("pt_PT"),
      WWSMenuItem("tr_TR"),
      WWSMenuItem("ru_RU"),
      //WWSMenuItem("ar_EG"),
      WWSMenuItem("kz_KZ"),
      WWSMenuItem("pl_PL"),
      WWSMenuItem("ro_RO"),
      WWSMenuItem("uk_UA"),
      WWSMenuItem("es_ES"),//QC 29692
      WWSMenuItem("fr_FR"),
      WWSMenuItem("ja_JP"),
      WWSMenuItem("bg_BG"),
      WWSMenuItem("hu_HU"),
      WWSMenuItem("it_IT"), //UFM-599
      WWSMenuItem("cs_CZ"),
      WWSMenuItem("sk_SK")
      )
    val search = ListBuffer[WWSMenuItem]()
    val user = List[WWSMenuItem](
      WWSMenuItem("TestMixin", classOf[Mbo]),
      //      WWSMenuItem("TreeTest", classOf[TreeTest]),
      WWSMenuItem("menu_stock_assignment_showcase", classOf[StockAssignmentShow]),
      WWSMenuItem("menu_stock_assign_store_screen", classOf[StockAssignStoreScreen]))

    //Please take care that the order is matched while adding the entries.
    if (checkForAnyAllowedRole(userRoles.toList, RootWebpage.COMMON)) {
      ufmMasterData.append(WWSMenuItem("mainmenu_generalparameter", classOf[GeneralParameter]))
    }
    if (checkForAnyAllowedRole(userRoles.toList, List(ADMIN))) {
      ufmMasterData.append(WWSMenuItem("mainmenu_UserRoles", classOf[UserRoleAccessScreen]))
	   
    }

    if (checkForAnyAllowedRole(userRoles.toList, RootWebpage.READ_SC_STORE2)) {
      //ordering.append(WWSMenuItem("mainmenu_dsdordering", Option(new PageParameters())))
      ordering.append(WWSMenuItem("mainmenu_dsdordering", classOf[DSDOrdScreen]))
    }
   /*if( userRoles.toList.contains(ADMIN)||UserRoleAccessUtil.isScreenAccesible4User(userRoles.toList,screenName="masterData.ordering.selfservicestockorders.main_menu",puarList.map(_.toString),userAccess)){
      ordering.append(WWSMenuItem("masterData.ordering.selfservicestockorders.main_menu", classOf[SelfServiceStockOrderScreen], popupPageParams))
    }*/ 
    if (checkForAnyAllowedRole(userRoles.toList, RootWebpage.READ_SC_STORE_STORE2)) {
      ordering.append(WWSMenuItem("mainmenu_storeorderquantity", classOf[StoreQtyScreen], popupPageParams))
      preOrdering.append(WWSMenuItem("mainmenu_preorderstore", classOf[PreOrderStoreScreen], popupPageParams))
      
      lang.append(WWSMenuItem(getI18n("menu_language"), locale.toList))
      ordering.append(WWSMenuItem("masterData.ordering.selfservicestockorders.main_menu", classOf[SelfServiceStockOrderScreen], popupPageParams))
    }
  if (checkForAnyAllowedRole(userRoles.toList, RootWebpage.COMMON_SC))  lang.append(WWSMenuItem("menu_send_message",classOf[SendMessageScreen]))
    if (checkForAnyAllowedRole(userRoles.toList, RootWebpage.READ_SC)) {

      ufmMasterData.append(WWSMenuItem("mainmenu_orderscheme_main", classOf[OSGroupScreen]))
      ufmMasterData.append(WWSMenuItem("mainmenu_orderscheme", classOf[OSDetailsScreen]))
      ufmMasterData.append(WWSMenuItem("mainmenu_store_groups", classOf[OSStoreScreenMaintenance]))

      //priceMaintenance.append(WWSMenuItem("mainmenu_buyingpricemaintenance", Option(new PageParameters())))

      priceMaintenance.append(WWSMenuItem("mainmenu_buyingpricemaintenance", classOf[PMScreen]))
      priceMaintenance.append(WWSMenuItem("mainmenu_sellingpricemaintenance", classOf[VKPMScreen]))
      priceMaintenance.append(WWSMenuItem("mainmenu_storegroup", classOf[STGScreen]))
      priceMaintenance.append(WWSMenuItem("mainmenu_palfactormaintenance", classOf[PalFactorScreen]))
      priceMaintenance.append(WWSMenuItem("mainmenu_supplierAssign", classOf[MultiSupplierAssignScreen]))
      priceMaintenance.append(WWSMenuItem("mainmenu_storeDistribution", classOf[STDScreen]))
      priceMaintenance.append(WWSMenuItem("mainmenu_storetourmaintenance", classOf[STMScreen]))
      if(rootSession.isAdminUser)  { priceMaintenance.append(WWSMenuItem("mainmenu_storeexclusion", classOf[StoreExclusionScreen])) }
      //      priceMaintenance.append(WWSMenuItem("mainmenu_salespricemaintenance", Option(new PageParameters())))
      sortiment.append(WWSMenuItem("mainmenu_projectoverview", classOf[ProjectScreen]))
      //sortiment.append(WWSMenuItem("mainmenu_projectoverview",  Option(new PageParameters())))
      // sortiment.append(WWSMenuItem("mainmenu_projectarticlexd", Option(new PageParameters())))
      sortiment.append(WWSMenuItem("mainmenu_projectarticlexd", classOf[ProjectArtScreen]))

      if (checkForAnyAllowedRole(userRoles.toList, RootWebpage.READ_SC_DC)) {
        // if (RootApp.isNewSA.equalsIgnoreCase("J")) {
        ordering.append(WWSMenuItem("mainmenu_supplierassignment", classOf[SAScreen]))
		preOrdering.append(WWSMenuItem("mainmenu_shedule", classOf[PreOrderingScreen], popupPageParams))
	    preOrdering.append(WWSMenuItem("mainmenu_preorder_dist", classOf[PreOrderingDistScreen], popupPageParams))
        // } else
        //  ordering.append(WWSMenuItem("mainmenu_supplierassignment", Option(new PageParameters())))
        //hwe ordering.append(WWSMenuItem("mainmenu_supplierassignment_new", classOf[SupplierAssignmentScreen]))

        /* The parameters for the Stock Order screen is from the popupPageParams defined above which passes the user id , puar and locale to the StOS*/

        /*
	      * US1440
	      * Roles zb 6 and 9 are not allowed to open screen 
	     */
        if (checkForAnyAllowedRole(userRoles.toList, RootWebpage.READ_SC_DC)) {
          ordering.append(WWSMenuItem("mainmenu_stock_order", classOf[StockOrderScreen], popupPageParams))
        }

        /*
	      * Roles zb 6 and 9 are not allowed to open screen 
	     */
        if (checkForAnyAllowedRole(userRoles.toList, RootWebpage.READ_SC_DC)) {
          ordering.append(WWSMenuItem("mainmenu_stock_order_corr", classOf[StockOrderCorrScreen], popupPageParams))
        }

      }

      // We simulate the user call from Legacy System by hard coding   
      var stockAssignPageParam = new PageParameters()
      //        stockAssignPageParam.add("pid", "1000000093")
      //        stockAssignPageParam.add("asrt", "Grillartikel")
      //        stockAssignPageParam.add("puar", "151")
      //        stockAssignPageParam.add("userid", "4711")
      //        stockAssignPageParam.add("locale", "en_EN")
      ordering.append(WWSMenuItem("mainmenu_stock_assignment", classOf[StockAssignmentScreen], stockAssignPageParam))
      /* 1EGT139129 - OMXD Demand released, So the Flexible Order is disabled on dated 08/07/2013.
        ordering.append(WWSMenuItem("flexible_order_menue_entry", Option(new PageParameters()))) 
        */

      /* Roles zb 6 and 9 are not allowed to open screen*/
      if (checkForAnyAllowedRole(userRoles.toList, RootWebpage.READ_SC_DC)) {
        ordering.append(WWSMenuItem("mainmenu_order_maintenance", classOf[OMScreen]))
      }

      /* Roles zb 4 and 8 are only allowed to open screen*/
      if (checkForAnyAllowedRole(userRoles.toList, RootWebpage.COMMON)) {
        ordering.append(WWSMenuItem("mainmenu_order_import", classOf[OIScreen]))
      }

      //reports.append(WWSMenuItem("mainmenu_exportsp_box", Option(new PageParameters())))
      reports.append(WWSMenuItem("mainmenu_Reports_box", classOf[ReportBoxScreen], popupPageParams, Option(("_rb", 150, 650))))
      //reports.append(WWSMenuItem("mainmenu_Reports_box"))
      /**From release 132400 the Order Status menu is moved from Search menu to Reports Menu */
      orderstatus.append(WWSMenuItem("menu_order_status_notified"))
      orderstatus.append(WWSMenuItem("menu_order_status_ordered"))
      orderstatus.append(WWSMenuItem("menu_order_status_open"))
      /**Suggested by CB, to add order status in report menu and remove at search menu*/
      reports.append(WWSMenuItem(getI18n("menu_order_status"), orderstatus.toList)) //Sub Menu ############
      /*reports.append(WWSMenuItem("menu_report_deviation_list", Option(new PageParameters())))
      reports.append(WWSMenuItem("menu_report_paxd", Option(new PageParameters())))
      reports.append(WWSMenuItem("menu_report_soq", Option(new PageParameters())))*/
      /**
       * From release 132400 the menu items menu_report_deviation_list,menu_report_paxd,menu_report_soq are merged into single Menu Item
       * i.e menu_report_generate
       *   in Reports menu
       */
      reports.append(WWSMenuItem("menu_report_generate", classOf[ReportsScreen], new PageParameters()))
      if (checkForAnyAllowedRole(userRoles.toList, RootWebpage.READ_SC)) {
        reports.append(WWSMenuItem("menu_job_control", classOf[JobControlScreen]))
      }

      search.append(WWSMenuItem("menu_article_orderscheme_project_info", classOf[AOSPInfoScreen], popupPageParams, Option(("_aosp", 600, 1400))))

      search.append(WWSMenuItem("menu_store_order_transfer", classOf[StOrdTransferScreen], popupPageParams, Option(("_sot", 650, 950))))
      //TOA should open in new window to do that specify Option(windowName, height, width)
      // We simulate the user call from Legacy System by hard coding some eksg and userID  
      //      var totalOrderAmountPageParam = new PageParameters()
      //      totalOrderAmountPageParam.add("eksg", "")
      //      totalOrderAmountPageParam.add("userid", "EM1CM119_PT_MCC1_IT")
      //      totalOrderAmountPageParam.add("locale", "en_EN")
      search.append(WWSMenuItem("menu_total_order_amount",
        classOf[TotalOrderAmount], popupPageParams, Option(("_toa", 600, 800))))
      if (RootApp.isLocal) search.append(WWSMenuItem("menu_template_screen", classOf[TemplateScreen]))
      search.append(WWSMenuItem("menu_stock_movement", classOf[StockMovementScreen]))
    }
 search.append(WWSMenuItem("order_info", classOf[OrderInfoScreen], popupPageParams, Option(("_oi", 600, 1400)))) 
    /*  The diff method  gives difference between the list.
   *  Ex: val a = List("a", "c", "g") val b = List("c") val c = List("a", "z")
   *  b.diff(a) gives List() and c.diff(a) gives List("z")
   *  as we need to check any of the roles available used size to determine.
   */
    def checkForAnyAllowedRole(userRoles: List[Int], allowedRoles: List[Int]) = {
      userRoles.diff(allowedRoles).size < userRoles.size
    }

    val menuHeadline = ListBuffer[WWSMenuItem]()
    menuHeadline.append(WWSMenuItem(getI18n("mainmenu_masterdata"), ufmStart))
    if (checkForAnyAllowedRole(userRoles.toList, RootWebpage.READ_SC_STORE_STORE2)) {
      if (ufmMasterData.size > 0) menuHeadline.append(WWSMenuItem(getI18n("menu_masterdata"), ufmMasterData.toList))
      if (priceMaintenance.size > 0) menuHeadline.append(WWSMenuItem(getI18n("mainmenu_priceassignment"), priceMaintenance.toList))
      if (sortiment.size > 0) menuHeadline.append(WWSMenuItem(getI18n("menu_project"), sortiment.toList))
      //no check needed as it contains all the available roles
      if(preOrdering.size > 0)menuHeadline.append(WWSMenuItem(getI18n("mainmenu_preordering"), preOrdering.toList))
      if (ordering.size > 0) menuHeadline.append(WWSMenuItem(getI18n("mainmenu_ordering"), ordering.toList))
      if (lang.size > 0) {menuHeadline.append(WWSMenuItem(getI18n("mainmenu_options"), lang.toList)) }
      if (reports.size > 0) menuHeadline.append(WWSMenuItem(getI18n("mainmenu_Reports"), reports.toList))
      if (search.size > 0) menuHeadline.append(WWSMenuItem(getI18n("menu_search"), search.toList))
//menuHeadline.append(WWSMenuItem(getI18n("mainmenu_options"), sendMessage))
    }
    if (RootApp.isLocal)
      menuHeadline.append(WWSMenuItem(getI18n("menu_user"), user))

    menuHeadline.toList
  }
  // This method is used to return the i18n value from properties files. 
  def getI18n(key: String): String = {
    (new ResourceModel(key).getObject()).trim()
  }

  /**
   * To show the message in feedback panel
   */
  private[this] def showMsg(key: String, target: AjaxRequestTarget, params: Option[HashMap[String, String]],
    msgType: String, isDirectMsg: Boolean = false): Unit = {
    isDirectMsg match {
      case true => {
        msgType match {
          case "info" => info(key)
          case "error" => error(key)
          case _ => "Not supported type"
        } //end of match
      }

      case false => {
        msgType match {
          case "info" => { if (params == None) info(getKeyVal(key)) else info(getKeyValue(key, params.get)) }
          case "error" => { if (params == None) error(getKeyVal(key)) else error(getKeyValue(key, params.get)) }
          case _ => "Not supported type"
        } //end of match
      }
    }

    target.add(feedbackPanel)
  } //end of showMsg

  /**
   * To get the value of a key from property files.
   * To send the parameters for a property value, we are using a HashMap
   */
  private[this] def getI18nValue(key: String, params: HashMap[String, String] = null): String = {
    var result = ""
    try {
      if (params != null) result = getString(key, Model.ofMap(params))
      else result = getString(key, null)
    } catch { case e: Throwable => log.error("I18n, finding a value of a key is failed: key:" + key) }
    result
  } //end of getI18nValue

  /** Get values based on key and params */
  val getKeyVal = (key: String) => getI18nValue(key, params = null)
  val getKeyValue = (key: String, params: HashMap[String, String]) => getI18nValue(key, params)

  /** For feedback panel messages, the first parameter is the key */
  def showInfo = showMsg(_: String, _: AjaxRequestTarget, params = None, msgType = "info")
  def showError = showMsg(_: String, _: AjaxRequestTarget, params = None, msgType = "error")

  /** For feedback panel messages, the first parameter is the direct msg which will be shown to the user */
  def showInfoMsg = showMsg(_: String, _: AjaxRequestTarget, params = None, msgType = "info", true)
  def showErrorMsg = showMsg(_: String, _: AjaxRequestTarget, params = None, msgType = "error", true)

  /** To remove the existing msg if any */
  def removeMsg(target: AjaxRequestTarget): Unit = {
    target.add(feedbackPanel)
  } //end of removeMsg

  /**
   * To get the logged in user id.
   */
  def getLoggedInUserID(): String = {
    var userID = ""
    try {
      userID = rootSession.userId.trim()
      /* Some of the table column lengths are restricted to 12, so it will not 
			 * allow the user id like UFMADMIN_PT_MCC_EW_121, it should be like UFMADMIN_PT */
      if (userID != null && userID.length() > 12) userID = userID.substring(0, 11)
    } catch {
      case e: Throwable => log.error("Unable to fetch logged in user:" ,e)
    } finally {
      log.debug("Logged in user:" + userID)
    } //end of try		

    userID
  } //end of getLoggedInUserID

  /**
   * checks if the selected puar has assortments in it or not and responds accordingly
   */
  def checkEksg(sesEksg: Int, puarWithoutAsst: Boolean = false) = {
    puarWithoutAsst match {
      case true => sesEksg
      case false => {
        (rootSession.userAssortments.filter(assrtEnty => assrtEnty.puar == sesEksg).size > 0) match {
          case true => sesEksg
          case false => {
            if (rootSession.userAssortments != null && rootSession.userAssortments.size > 0)
              rootSession.userAssortments.head.puar
            else
              0
          }
        }
      }
    }
  }

  /**
   * checks if the session assrt belongs to the given puar or not and acts accordingly
   */
  def getPuarAssortment(puar: Int, assrtdbList: List[AssortmentEntity], sessionAssort: String = ""): String = {
    var result = ""
    if (!sessionAssort.trim().equals("")) {
      val assortList = assrtdbList.filter(elePuar => elePuar.puar == puar).sortBy(_.projektID).map(_.assrtName)
      assortList.nonEmpty match {
        case true => {
          if (sessionAssort.nonEmpty && assortList.contains(sessionAssort)) result = sessionAssort
          else result = assortList.head
        }
        case false => /* Do nothing */
      }
    }
    result
  }

  /** These methods are used for article search functionality -- Start--*/
  def setSelectedArticle(artSel: List[ArtResultEntity], target: AjaxRequestTarget) = {}
  def getArtSearchSpecificParams: ArtSearchParentParamEntity = ArtSearchParentParamEntity("RootWebpage", 0)
  def getArtSearchDymamicParams: Option[ArtSearchParentParamEntity] = None
  /** These methods are used for article search functionality -- end --*/

  def showMsgWithOutTarget(msg: String, msgType: String): Unit = {
    msgType match {
      case "info"  => info(msg)
      case "error" => error(msg)
      case _       => "Not supported type"
    } //end of match
    add(feedbackPanel)
  } //end of showMsg 
  
  //To get the allowed puar's per the screen based on the user role access configuration
  val screenPuarList = UserRoleAccessUtil.getscreenPuarMap(userRoles.toList,userAccess)

val userRole4Notification = {
    if (rootSession.isAdminUser) RootAppConstants.ADMIN_USER // ADMIN
    else if (!rootSession.isAdminUser && rootSession.isCmUser) RootAppConstants.ONLY_CB_USER  // Only CB
    else if (!rootSession.isAdminUser && !rootSession.isCmUser && rootSession.isStroreUser) RootAppConstants.ONLY_STORE_USER  // Only Store user
    else 0
  }
  
  val messageWC = new WebMarkupContainer("messageWC")
  messageWC.setOutputMarkupId(true)
  messageWC.setVisibilityAllowed((userRole4Notification==RootAppConstants.ONLY_CB_USER || userRole4Notification==RootAppConstants.ONLY_STORE_USER))
  this.add(messageWC)
/*
  def listStory: List[RecieveMessageEntity] = {
    var stories: ListBuffer[RecieveMessageEntity] = new ListBuffer[RecieveMessageEntity]()
    var stores = new ListBuffer[RecieveMessageEntity]()
    stories.toList
  }
*/
 
  var highPrioMesgCount = 0
  var mediumPrioMesgCount = 0
  var lowPrioMesgCount = 0
  var highPrioFlag=false
  var mediumPrioFlag=false
  var lowPrioFlag=false
  //val isStroreUser = userRoles.contains(STORE) || userRoles.contains(STORE2)
  
  // load the message count from the  DB
  reloadMessageCount
  //changes for UFM-854
  def showSaveFilterModalForhighPrio(target: AjaxRequestTarget, modal: ModalWindow, sqsEntity: List[RecieveMessageEntity]) {
    target.appendJavaScript("Wicket.Window.unloadConfirmation = false;");
    val sdrt = new RootModalWindowForhighPrio(modal.getContentId, this)
    modal.setContent(sdrt)
    modal.setInitialWidth(900)
    modal.setInitialHeight(900)
    modal.setMinimalHeight(900)
    modal.setMinimalWidth(900)
    modal.setTitle("MessageContent:High")
    modal.setAutoSize(true)
    modal.show(target)
  } //end of showPromotionModal
  
  def showSaveFilterModalFormediumPrio(target: AjaxRequestTarget, modal: ModalWindow, sqsEntity: List[RecieveMessageEntity]) {
    target.appendJavaScript("Wicket.Window.unloadConfirmation = false;");
    val sdrt = new RootModalWindowFormidPrio(modal.getContentId, this)
    modal.setContent(sdrt)
    modal.setInitialWidth(900)
    modal.setInitialHeight(900)
    modal.setMinimalHeight(900)
    modal.setMinimalWidth(900)
    modal.setTitle("MessageContent:Medium")
    modal.setAutoSize(true)
    modal.show(target)
  }
  
  def showSaveFilterModalForlowPrio(target: AjaxRequestTarget, modal: ModalWindow, sqsEntity: List[RecieveMessageEntity]) {
    target.appendJavaScript("Wicket.Window.unloadConfirmation = false;");
    val sdrt = new RootModalWindowForlowPrio(modal.getContentId, this)
    modal.setContent(sdrt)
    modal.setInitialWidth(900)
    modal.setInitialHeight(900)
    modal.setMinimalHeight(900)
    modal.setMinimalWidth(900)
    modal.setTitle("MessageContent:Low")
    modal.setAutoSize(true)
    modal.show(target)
  }
  
  val highPrioLink = MSAjaxLink("highPrio", (target: AjaxRequestTarget) => {
    showSaveFilterModalForhighPrio(target, modals, List[RecieveMessageEntity]())
  }, messageWC)
  val mediumPrioLink = MSAjaxLink("mediumPrio", (target: AjaxRequestTarget) => {
    showSaveFilterModalFormediumPrio(target, modals, List[RecieveMessageEntity]())
  }, messageWC)
  val lowPrioLink = MSAjaxLink("lowPrio", (target: AjaxRequestTarget) => {
    showSaveFilterModalForlowPrio(target, modals, List[RecieveMessageEntity]())
  }, messageWC)      
        
  val highCheckMSCSettings = (MSCompSettings(() => highPrioFlag, () => true))
  val highPrioCount = MSLabel("highPrioCount", VarModel(highPrioMesgCount))(highCheckMSCSettings)
  
   val mediumCheckMSCSettings = (MSCompSettings(() => mediumPrioFlag, () => true))
  val mediumPrioCount = MSLabel("mediumPrioCount", VarModel(mediumPrioMesgCount))(mediumCheckMSCSettings)
  val lowCheckMSCSettings = (MSCompSettings(() => lowPrioFlag, () => true))
  val lowPrioCount = MSLabel("lowPrioCount", VarModel(lowPrioMesgCount))(lowCheckMSCSettings)
   highPrioLink.add(highPrioCount)
   mediumPrioLink.add(mediumPrioCount)
   lowPrioLink.add(lowPrioCount)
   highPrioCount.setOutputMarkupId(true)
   mediumPrioCount.setOutputMarkupId(true)
   lowPrioCount.setOutputMarkupId(true)
   highPrioLink.setOutputMarkupId(true)
   mediumPrioLink.setOutputMarkupId(true)
   lowPrioLink.setOutputMarkupId(true)
  messageWC.add(
    /**Automatic update in every 59 seconds*/
    new AjaxSelfUpdatingTimerBehavior(Duration.seconds(120)) {
      override def onPostProcessTarget(target: AjaxRequestTarget) = {
        reloadMessageCount
        log.debug("message component reloaded.")
        target add highPrioCount
        target add mediumPrioCount
        target add lowPrioCount
        target add messageWC
      }
    })

  def reloadMessageCount = {
    if ( userRole4Notification == RootAppConstants.ONLY_CB_USER) {
      highPrioMesgCount = RootApp.notificationMesgPuarCountMap.get(3).getOrElse(Map.empty).filter(ele => puarList.contains(ele._1)).values.foldLeft(0)(math.max(_ , _))
      if(highPrioMesgCount!=0)highPrioFlag=true else highPrioFlag=false
      mediumPrioMesgCount = RootApp.notificationMesgPuarCountMap.get(2).getOrElse(Map.empty).filter(ele => puarList.contains(ele._1)).values.foldLeft(0)(math.max(_ , _))
      if(mediumPrioMesgCount!=0)mediumPrioFlag=true else mediumPrioFlag=false
      lowPrioMesgCount = RootApp.notificationMesgPuarCountMap.get(1).getOrElse(Map.empty).filter(ele => puarList.contains(ele._1)).values.foldLeft(0)(math.max(_ , _))
      if(lowPrioMesgCount!=0)lowPrioFlag=true else lowPrioFlag=false
    } else if ( userRole4Notification == RootAppConstants.ONLY_STORE_USER) {
      highPrioMesgCount = RootApp.notificationMesgStCountMap.get(3).getOrElse(Map.empty).filter(ele =>userSidList.contains(ele._1)).values.foldLeft(0)(math.max(_ , _))
      if(highPrioMesgCount!=0)highPrioFlag=true  else highPrioFlag=false
      mediumPrioMesgCount = RootApp.notificationMesgStCountMap.get(2).getOrElse(Map.empty).filter(ele => userSidList.contains(ele._1)).values.foldLeft(0)(math.max(_ , _))
      if(mediumPrioMesgCount!=0)mediumPrioFlag=true  else mediumPrioFlag=false
      lowPrioMesgCount = RootApp.notificationMesgStCountMap.get(1).getOrElse(Map.empty).filter(ele => userSidList.contains(ele._1)).values.foldLeft(0)(math.max(_ , _))
      if(lowPrioMesgCount!=0)lowPrioFlag=true else lowPrioFlag=false
    }else {
      highPrioMesgCount = 0
      mediumPrioMesgCount = 0
      lowPrioMesgCount = 0
      highPrioFlag=false
      mediumPrioFlag=false
      lowPrioFlag=false
    }
  }  
  
}