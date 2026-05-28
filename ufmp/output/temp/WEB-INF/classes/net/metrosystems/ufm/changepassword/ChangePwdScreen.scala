package net.metrosystems.ufm.changepassword

import org.apache.wicket.request.mapper.parameter.PageParameters
import net.metrosystems.base.web.RootWebpage
import org.apache.wicket.markup.html.WebMarkupContainer
import scala.collection.mutable.ListBuffer
import net.metrosystems.base.web.component.EmptyPanel
import org.apache.wicket.markup.html.image.Image
import org.apache.wicket.request.resource.ContextRelativeResource
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.ufm.changepassword.comp.ChangePwdPanel
import scala.collection.mutable.ListMap
import net.metrosystems.ufm.changepassword.entity.ChangePwdEntity
import org.apache.wicket.ajax.AjaxRequestTarget
import net.metrosystems.ufm.changepassword.entity.ChangePwdGlue
import net.metrosystems.base.web.welcome.Welcome
import net.metrosystems.base.web.session.RootSession
import net.metrosystems.base.web.ufmlogin.entity.UFMUserEntity

class ChangePwdScreen(val pageParameters: PageParameters = new PageParameters()) extends RootWebpage(pageParameters) {
  def pageCaption(): String = getKeyVal("mainmenu_changepassword")
  def content(): String = { "Change password Screen" }

  /** To decide whether the search results need to be shown or not */
  var showData = false;
  /** Yellow Panel --Button Panel and Empty image */
  var yelPanel: EmptyPanel = null
  def yellowPanel = getYellowPanel
  def getYellowPanel(): EmptyPanel = {
    if (yelPanel == null) { yelPanel = new EmptyPanel("yellowPanel") }
    yelPanel
  } //end getYellowpanel
 
  var buttonPanel = new EmptyPanel("buttonPanel")

  val ufmUserEnty: UFMUserEntity = UFMUserEntity()

  /**Get the store information in the form Hash map ,store id and store name*/
  var storeInfo = ListMap(rootSession.userStoresInfo.toSeq.sortBy(_._1).reverse: _*)
  var chngPwGlue: ChangePwdGlue = null

  val chngPwdWmc = new WebMarkupContainer("chngPwdWmc") {
    override protected def onConfigure() = {
      //always shows the WMC
      setVisibilityAllowed(true)
    }
  }

  chngPwdWmc.setOutputMarkupId(true)
  chngPwdWmc.setOutputMarkupPlaceholderTag(true)
  this.add(chngPwdWmc)

  /**
   * To get the filter entity
   */
  def getUserEntity(): ChangePwdEntity = {
    var entity: ChangePwdEntity = null
    log.info("ChangePassword Requested fro user Id:" + rootSession.userId())
    if (rootSession.userId() != null && !rootSession.userId().trim().equals("")) {
    val isFromLogin =  if (!pageParameters.get("isFromLogIn").isNull() && !pageParameters.get("isFromLogIn").equals("") ) true else false
      entity = ChangePwdEntity(rootSession.userId())
      entity.isFromLogin_=(isFromLogin)
    }
    entity
  } //end of getUserEntity

  val selUserEnty = getUserEntity

  /** getting user Responsible SL/Puar/Stores information */
  getUserData()

  var chngPwdPanel: ChangePwdPanel = getReportsPanel
  def getReportsPanel: ChangePwdPanel = {
    chngPwdPanel = new ChangePwdPanel("chngPwdPanel", selUserEnty, this)
    chngPwdWmc add chngPwdPanel
    chngPwdPanel
  } //end of getchngPwdPanel
  chngPwdPanel.setOutputMarkupId(true)

  /**create Glue object with selected filter entity*/
  def getChngPwGlue = {
    if (chngPwGlue == null) chngPwGlue = new ChangePwdGlue(selUserEnty)
    chngPwGlue
  } //end of getChngPwGlue

  /** getting user Responsible SL/Puar/Stores information */
  def getUserData() {
    val optUsrEnty = getSession().asInstanceOf[RootSession].userRoles
    optUsrEnty.foreach(ue => ufmUserEnty.addRole(ue.funcID.toString))
    try {
      getChngPwGlue.getUserResData(ufmUserEnty)
    } catch {
      case e: Exception => log.error("Loading initial inforamtion failed for password screen" ,e)
    }
  }

  /** To change password when user click on change password button*/
  def doChangePwd(target: AjaxRequestTarget): Unit = {
    log.info("Change password method calling with user :" + selUserEnty.userId )
    try {
      val res = validateBe4Change
      if (res == null) {
        val result = getChngPwGlue.changePassword
        result._1 match {
          case true => {
            val submitParameters: PageParameters = new PageParameters
            submitParameters.set("chngPwdmsg", getKeyVal("passwordChanged"))
            rootSession.capture.put(rootSession.user_pwd, selUserEnty.newPassWord)
            setResponsePage(classOf[Welcome], submitParameters)
          }
          case false => {
            result._2 match {
              case "chngPwdUnknowError" => { showErrorMsg(getKeyValue(result._2, result._3), target) }
              case _ => showErrorMsg(getKeyVal(result._2), target)

            }
            selUserEnty.oldPassWord_=(""); selUserEnty.newPassWord_=(""); selUserEnty.repeatPassword_=("")
            target add chngPwdPanel
          }
        }
      } else {
        selUserEnty.oldPassWord_=(""); selUserEnty.newPassWord_=(""); selUserEnty.repeatPassword_=("")
        target add chngPwdPanel
        showErrorMsg(res.toString(), target)
      }
    } catch {
      case e: Exception => {
        log.error("doChangePwd  failed " ,e)
        showErrorMsg("Password Change failed.. ", target)
      }
    }
  } //end of doChangePwd 

  /** To validate given passwords*/
  def validateBe4Change(): StringBuffer = {
    val logonPwd = if (rootSession.capture.get(rootSession.user_pwd).isDefined) rootSession.capture.get(rootSession.user_pwd).get+""
    else {log.info("user password did not found in Root session");""}//getChngPwGlue.getUserPassword
    var sb: StringBuffer = null
    val passWrdAsCharArry = selUserEnty.newPassWord.toCharArray()
    var countNums = 0
    for (i <- passWrdAsCharArry) if (i.isDigit) countNums = countNums + 1
    if (!selUserEnty.oldPassWord.equalsIgnoreCase(logonPwd)) {
      sb = new StringBuffer(getKeyVal("logonPwdAndOldPwdNotSame"))
    } else if (selUserEnty.newPassWord == null || selUserEnty.newPassWord.equalsIgnoreCase("")) {
      sb = new StringBuffer(getKeyVal("NewPwdMissing"))
    } else if (selUserEnty.repeatPassword == null || selUserEnty.repeatPassword.equalsIgnoreCase("")) {
      sb = new StringBuffer(getKeyVal("RepeatPwdMissing"))
    } else if (selUserEnty.newPassWord.equalsIgnoreCase(logonPwd)) {
      sb = new StringBuffer(getKeyVal("oldNewPwNotIdentical"))
    } else if (!selUserEnty.newPassWord.equalsIgnoreCase(selUserEnty.repeatPassword)) {
      sb = new StringBuffer(getKeyVal("logonRepeatNewNotIdentical"))
    } else if (countNums < 2 || selUserEnty.newPassWord.size < 8) {
      sb = new StringBuffer(getKeyVal("logonNotValid"))
    }
    sb
  }

  /** To respond to cancel button */
  def doRefresh(target: AjaxRequestTarget) = {
     log.info("Refresh method calling in change password screen ..")
    setResponsePage(classOf[Welcome])
  }

  override def onInitialize() {
    super.onInitialize()
    this.add(chngPwdWmc)
    this.menulv.setVisibilityAllowed(false)
  }
}