package net.metrosystems.ufm.changepassword.comp

import net.metrosystems.ufm.changepassword.ChangePwdScreen
import org.apache.wicket.markup.html.panel.Panel
import net.metrosystems.ufm.common.masterdata.AssortmentEntity
import net.metrosystems.base.web.component.textfield.MSRichDateTextField
import net.metrosystems.base.web.component.dropdown.MSDropDownChoice
import org.apache.wicket.markup.html.WebMarkupContainer
import net.metrosystems.ufm.reportsUI.entity.ReportsSelectedEntity
import org.apache.wicket.markup.html.form.DropDownChoice
import org.apache.wicket.model.IModel
import net.metrosystems.base.web.component.util.MSCompSettings
import scala.collection.mutable.ListBuffer
import net.metrosystems.base.web.component.textfield.MSRichGenTextField
import net.metrosystems.base.web.component.checkbox.MSAjaxCheckBox
import org.apache.wicket.markup.html.form.Form
import net.metrosystems.base.web.model.VarModel
import org.apache.wicket.ajax.form.AjaxFormComponentUpdatingBehavior
import org.apache.wicket.ajax.AjaxRequestTarget
import net.metrosystems.base.web.RootApp
import net.metrosystems.base.util.DateUtil
import net.metrosystems.base.web.component.dropdown.MSDropDownChoice
import java.util.Date
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.component.wmc.RowWMC
import org.apache.wicket.markup.repeater.data.DataView
import org.apache.wicket.markup.repeater.data.ListDataProvider
import org.apache.wicket.markup.repeater.Item
import scala.collection.JavaConversions.bufferAsJavaList
import net.metrosystems.base.web.component.label.MSLabel
import net.metrosystems.ufm.changepassword.entity.ChangePwdEntity
import scala.collection.mutable.ListMap
import scala.collection.mutable.LinkedHashMap
import org.apache.wicket.ajax.markup.html.AjaxLink
import net.metrosystems.base.web.component.link.MSIndicatingAjaxLink
import net.metrosystems.base.web.component.MSPagingNavigatorWithSizeControl
import net.metrosystems.ufm.changepassword.entity.UserResDataEntity
import net.metrosystems.base.web.behavior.{ TableClickSelectionBehavior, TableHighlightBehavior, setTabFocusOnLoad }
import org.apache.wicket.markup.html.form.{ Button, PasswordTextField }
import net.metrosystems.base.web.session.RootSession
import net.metrosystems.base.web.component.link.MSAjaxLink
import net.metrosystems.ufm.common.reports.ResourceLoader
import org.apache.wicket.markup.html.basic.Label
import java.util.Locale
import net.metrosystems.ufm.generalparameter.entity.StoresEntity
import org.apache.wicket.request.mapper.parameter.PageParameters
import net.metrosystems.base.web.welcome.Welcome


class ChangePwdPanel(id: String, selUserEnty: ChangePwdEntity, ms: ChangePwdScreen) extends Panel(id) {

  /**variables to hold contents of drop down lists followed by their data filling*/
  var pageSize = 300

  var _userEntyList = ListBuffer[UserResDataEntity]()
  val puarList = ListBuffer[String]()

  val stores = ListBuffer[StoresEntity]()
  val slList = ListBuffer[String]()

  val ufmUserEnty = ms.ufmUserEnty
  if (ufmUserEnty != null) {
    ufmUserEnty.responsibleSLs.foreach(sl => slList.+=(sl.id.toString()))
    ufmUserEnty.responsiblePUARs.foreach(puar => puarList.+=(puar.puar.toString()))
    stores.++=(ufmUserEnty.responsibleStores.sortBy(_.storeNr))
  }

  /* ms.storeInfo.toList.map(a => stores.+=(a._1 + " " + a._2))
  ms.rootSession.preferredPuars.foreach(a => puarList.+=(a.eksg.toString))
*/
  var SelEnty: UserResDataEntity = null

  def findLargestListSize() = {
    var resList:Int = 0
    resList = if (slList.size > puarList.size) slList.size else puarList.size
    resList = if (resList < stores.size) stores.size else resList
    resList
  }

  /**Prepare UserResEntity based on user Responsible SL,PUAR,Stores List*/
  def buildUserResEntites(size: Int) = {
    var userResDateList = ListBuffer[UserResDataEntity]()
    for (i <- 0 to size - 1) {
      val userEnty = UserResDataEntity()

      if (slList.size > i) userEnty.SL_=(slList(i))
      if (puarList.size > i) userEnty.puar_=(puarList(i))
      if (stores.size > i){ userEnty.SID_=(stores(i).storeNr);userEnty.strName_=(stores(i).storeName)}
      userResDateList.+=(userEnty)
    }
    userResDateList
  }
  /**
   * Create Form component and all other components
   * to the form
   */
  val form = new Form("form")
  form.setOutputMarkupId(true)
  add(form)

  /** WMC to hold change password panel */
  val chngPwdPanelWmc = new WebMarkupContainer("chngPwdPanelWmc")
  chngPwdPanelWmc.setOutputMarkupId(true)
  chngPwdPanelWmc.setOutputMarkupPlaceholderTag(true)
  form.add(chngPwdPanelWmc)

  val userEntyList = buildUserResEntites(findLargestListSize)
  _userEntyList.++=(userEntyList)

  val oldPwdMSCSettings = MSCompSettings(() => true, () => true)
  ///val oldPassword = textBox("oldPwd", VarModel(selUserEnty.oldPassWord, selUserEnty.oldPassWord_=), chngPwdPanelWmc, oldPwdMSCSettings)
  val oldPassword = new PasswordTextField("oldPwd", VarModel(selUserEnty.oldPassWord, selUserEnty.oldPassWord_=))
  oldPassword.setOutputMarkupId(true)

  oldPassword.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    override def onUpdate(target: AjaxRequestTarget) {
      target.appendJavaScript("document.getElementById('oldPassword').autocomplete = 'off';")
      ms.removeMsg(target)
    }
  })

  val newPwdMSCSettings = MSCompSettings(() => true, () => true)
  //val newPassword = textBox("newPwd", VarModel(selUserEnty.newPassWord, selUserEnty.newPassWord_=), chngPwdPanelWmc, newPwdMSCSettings)
  val newPassword = new PasswordTextField("newPwd", VarModel(selUserEnty.newPassWord, selUserEnty.newPassWord_=))
  newPassword.setOutputMarkupId(true)

  newPassword.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    override def onUpdate(target: AjaxRequestTarget) {
      target.appendJavaScript("document.getElementById('newPassword').autocomplete = 'off';")
      ms.removeMsg(target)
    }
  })
  val cnfmPwdMSCSettings = MSCompSettings(() => true, () => true)
  val cnfmPassword = new PasswordTextField("confmPwd", VarModel(selUserEnty.repeatPassword, selUserEnty.repeatPassword_=))
  //val cnfmPassword = textBox("confmPwd", VarModel(selUserEnty.repeatPassword, selUserEnty.repeatPassword_=), chngPwdPanelWmc, cnfmPwdMSCSettings)
  cnfmPassword.setOutputMarkupId(true)

  cnfmPassword.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    override def onUpdate(target: AjaxRequestTarget) {
      target.appendJavaScript("document.getElementById('confirmPassword').autocomplete = 'off';")
      ms.removeMsg(target)
    }
  })
  chngPwdPanelWmc add oldPassword
  chngPwdPanelWmc add newPassword
  chngPwdPanelWmc add cnfmPassword
  
   val doRefreshFunc = (target: AjaxRequestTarget) => {
    log.debug("Cancel triggered")
    //ms.doRefresh(target)
    doRefresh(target)
  }

  val dochngPwdFunc = (target: AjaxRequestTarget) => {
    log.debug("Change password button triggered")
    /**defect id: 32990
     *  The below function "ms.doChangePwd(target)" call is commented to fix the defect. 
     *  And moved the function "doChangePwd(target)" definition to this screen.
     */
    //ms.doChangePwd(target)
    doChangePwd(target)
  }

  val doDisableFunc = (target: AjaxRequestTarget) => { log.debug("This link is disabled") }
  val doErrorFunc = (target: AjaxRequestTarget) => { log.debug("********Error occurred***********") }

 
  val chngPwdReport = MSAjaxLink("chngPwd", dochngPwdFunc, doErrorFunc, chngPwdPanelWmc)(MSCompSettings(() => true, () => true))
  val cancel = MSAjaxLink("cancel", doRefreshFunc, doErrorFunc, chngPwdPanelWmc)(MSCompSettings(() => !selUserEnty.isFromLogin, () => !selUserEnty.isFromLogin))
  val cancelDisable = MSAjaxLink("cancelDisable", doDisableFunc, doErrorFunc, chngPwdPanelWmc)(MSCompSettings(() => selUserEnty.isFromLogin, () => false))

  var linkMap = LinkedHashMap[String, AjaxLink[String] with java.io.Serializable]();
  chngPwdPanelWmc add createIndicatingAjaxLink("resSLLnk", linkMap)
  chngPwdPanelWmc add createIndicatingAjaxLink("resPuarLnk", linkMap)
  chngPwdPanelWmc add createIndicatingAjaxLink("resStoreLnk", linkMap)

  def createIndicatingAjaxLink(id: String, linkMap: LinkedHashMap[String, AjaxLink[String] with java.io.Serializable]) = {
    /**
     * The ascendingSort variable stores the sorting order and switches to the other value after a
     * sorting has been done.
     */
    var ascendingSort = true

    /** A new Link is being created with the sorting mechanism inside the onClick method */
    val msiAjaxLink = new MSIndicatingAjaxLink[String](id) with java.io.Serializable {
      def onClick(target: AjaxRequestTarget) {

        /** Clear the master list */
        _userEntyList.clear(); _userEntyList.++=(userEntyList)
        userEntyList.clear()
        var sortingAlg = this.getId() match {
          case ("resSLLnk") if ascendingSort => (a1: UserResDataEntity, a2: UserResDataEntity) =>
            if (a1.SL == null) false else if (a2.SL == null) true else if (a1.SL < a2.SL) true else false
          case ("resSLLnk") => (a1: UserResDataEntity, a2: UserResDataEntity) =>
            if (a1.SL == null) true else if (a2.SL == null) false else if (a1.SL > a2.SL) true else false

          case ("resPuarLnk") if ascendingSort => (a1: UserResDataEntity, a2: UserResDataEntity) => if (a1.puar == null) false else if (a2.puar == null) true else if (a1.puar < a2.puar) true else false
          case ("resPuarLnk") => (a1: UserResDataEntity, a2: UserResDataEntity) => if (a1.puar == null) true else if (a2.puar == null) false else if (a1.puar > a2.puar) true else false

          case ("resStoreLnk") if ascendingSort => (a1: UserResDataEntity, a2: UserResDataEntity) =>
            if (a1.SID == null) false else if (a2.SID == null) true else if (a1.SID < a2.SID) true else false

          case ("resStoreLnk") => (a1: UserResDataEntity, a2: UserResDataEntity) =>
            if (a1.SID == null) true else if (a2.SID == null) false else if (a1.SID > a2.SID) true else false

          case _ => (a1: UserResDataEntity, a2: UserResDataEntity) => true
        } //end of match

        /** switch sorting order so that next time sorting will be done the other way round */
        ascendingSort = !ascendingSort
        userEntyList.appendAll(_userEntyList.sortWith(sortingAlg))

        /** now add/replace the data view anew and by doing this the newly created sorted list will be taken. */
        chngPwdPanelWmc.addOrReplace(resUserDataView)

        /** tell the AJAX request target to render the container anew */
        target.add(chngPwdPanelWmc)
        target.appendJavaScript("$('input[tabindex=1]').select();")
      } //end of onClick
    } //end of MSIndicatingAjaxLink

    //to set the user preferred column in panel 
    ms.rootSession.setUserPreferedColInPanel(msiAjaxLink,id, this)
   
    msiAjaxLink.setOutputMarkupId(true)
    linkMap += (id -> msiAjaxLink)
    msiAjaxLink
  } //end of createIndicatingAjaxLink

  /** To create the user enity list data view */
  var ldv = new ListDataProvider[UserResDataEntity](userEntyList)

  var resUserDataView = new DataView[UserResDataEntity]("resUserDataView", ldv) {
    val serialVersionUID = 1L
    add(new setTabFocusOnLoad())
    /** This method populates each record if data is available for the specified criteria in filter panel*/
    @Override
    def populateItem(item: Item[UserResDataEntity]) {
      /** Reassign the page size, if user changes the page size */
      var isPageChanged = false
      var itemsPerPage = getItemsPerPage
      if (pageSize != itemsPerPage) {
        isPageChanged = true
        pageSize = itemsPerPage.toInt
      } //end of page size change check.
      val wmc = new RowWMC("wmc", item)
      wmc.setOutputMarkupId(true)
      item add wmc
      val userEnty = item.getModelObject()
      wmc.add(new MSLabel("SL", VarModel(userEnty.SL)).setVisible(linkMap.get("resSLLnk").get.isVisible))
      wmc.add(new MSLabel("puar", VarModel(userEnty.puar)).setVisible(linkMap.get("resPuarLnk").get.isVisible))
      val storeId = if(userEnty.SID != 0) userEnty.SID else "" 
      val storeName = if(userEnty.strName != null) userEnty.strName else ""
      wmc.add(new MSLabel("store", VarModel(storeId+" "+storeName)).setVisible(linkMap.get("resStoreLnk").get.isVisible))
      item add wmc
    } //end of populateItem
  } //end of resUserDataView object
	/*UFM-524 Usability - Ease up screen handling by saving number of lines user-screen individual*/
  val userPreferedRows=ms.rootSession.getUserPreferedRowsInDB(this.getClass.getSimpleName)
  if(userPreferedRows!=0)pageSize=userPreferedRows
  resUserDataView.setItemsPerPage(pageSize)

  chngPwdPanelWmc.add(resUserDataView)
//#W6_S  
  //chngPwdPanelWmc.add(new TableClickSelectionBehavior("#pageList", "", "$(this).select();"))
  chngPwdPanelWmc.add(new TableClickSelectionBehavior("#pageList"))
//#W6_E  
  chngPwdPanelWmc.add(new TableHighlightBehavior("#pageList"))
  /** Adding the sot list pager */
  var userResDataListPager = new MSPagingNavigatorWithSizeControl("pager", resUserDataView, linkMap.values.toList, false,
    (c: AjaxLink[String] with java.io.Serializable) => c.getId(),
    (c: AjaxLink[String]) => c.isVisible(), (c: AjaxLink[String], s: Boolean) => {
         /* When the user changes his preferences in the column selector then capture his preferences and store in map.  
        To re render the screen with same columns when user launches the screen next time. */ 
     ms.rootSession.captureAndSetUserPreferenceinMap(c,s,this)
     c.setVisible(s)
    },this.getClass.getSimpleName) {

    override protected def onAjaxEvent(target: AjaxRequestTarget): Unit = {
      super.onAjaxEvent(target)
      doInitialize
      target.add(chngPwdPanelWmc)
      // First record in the current page is treated as selected parent
      // this is necessary to jump to first Row after changing to a new page
      target.appendJavaScript("$('input[tabindex=1]').select();")
    } //end of onAjaxEvent 
  }
  chngPwdPanelWmc.add(userResDataListPager)

  /**
   * This method creates ajax enabled text box
   */
  def textBox[T](markupId: String, model: IModel[T], container: WebMarkupContainer, settings: MSCompSettings): MSRichGenTextField[T] = {
    val txtBox = MSRichGenTextField(markupId, model, container)(settings)
    txtBox
  }

  def doInitialize = {
    if (userEntyList.size > 0) {
      SelEnty = userEntyList.head
    } //end of size check.
  } //end of doInitialize
  
  /*ResourceLoader.locale_=(setUserLocale)
  add(new Label("version", ResourceLoader.getKeyVal("app_version") + " : " + RootApp.pVersion))
  
  def setUserLocale() = {
    val defaultLocale = RootApp.defaultLocale
    val defaultNumbLocaleString =
      if (RootApp.getDBLocale4Number.toString() == null || RootApp.getDBLocale4Number.toString().trim().length() < 4)
        Locale.GERMAN.toString() else ""
    val (lang, cntry) = if (defaultLocale != null && defaultLocale.trim().length() > 0) {
      defaultLocale match {
        case "en_US" => ("en", "US")
        case "de_DE" => ("de", "DE")
        case _ => {
          val langAndCntry = defaultLocale.split("_")
          (langAndCntry(0), langAndCntry(1))
        }
      }
    } else ("de", "DE")
    new Locale(lang, cntry)
  }*/

  /**  defect id: 32990
    *  The below function"doChangePwd(target)" definition is moved from the main screen 'ChangePwdScreen'.
   */
  /** To change password when user click on change password button*/
  def doChangePwd(target: AjaxRequestTarget): Unit = {
    log.info("Change password method calling with user :" + selUserEnty.userId )
    try {
      val res = ms.validateBe4Change
      if (res == null) {
        val result = ms.getChngPwGlue.changePassword
        result._1 match {
          case true => {
            val submitParameters:PageParameters  =new PageParameters
            submitParameters.set("chngPwdmsg", ms.getKeyVal("passwordChanged"))
            ms.rootSession.capture.put(ms.rootSession.user_pwd, selUserEnty.newPassWord)
            setResponsePage(classOf[Welcome], submitParameters)
}
           case false => {
           result._2 match {
              case "chngPwdUnknowError" => {ms.showErrorMsg(ms.getKeyValue(result._2, result._3), target) }
              case _ =>ms.showErrorMsg(ms.getKeyVal(result._2), target)

            }
            selUserEnty.oldPassWord_=(""); selUserEnty.newPassWord_=(""); selUserEnty.repeatPassword_=("")
            target.add(chngPwdPanelWmc)
          }
        }
      } else {
        selUserEnty.oldPassWord_=(""); selUserEnty.newPassWord_=(""); selUserEnty.repeatPassword_=("")
        target.add(chngPwdPanelWmc)
        ms.showErrorMsg(res.toString(), target)
      }
    } catch {
      case e: Exception => {
        log.error("doChangePwd  failed " ,e)
        ms.showErrorMsg("Password Change failed.. ", target)
      }
    }
  } //end of doChangePwd 

    /** To respond to cancel button */
  def doRefresh(target: AjaxRequestTarget) = {
     log.debug("Refresh method calling in change password Panel ..")
    setResponsePage(classOf[Welcome])
  }
}
