package net.metrosystems.base.web.ufmlogin

import java.util.Date
import java.util.Locale
import scala.annotation.serializable
import scala.collection.mutable.ListBuffer
import org.apache.wicket.Session
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.ajax.markup.html.form.AjaxButton
import org.apache.wicket.markup.head.IHeaderResponse
import org.apache.wicket.markup.html.WebPage
import org.apache.wicket.markup.html.basic.Label
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.markup.html.form.PasswordTextField
import org.apache.wicket.markup.html.form.StatelessForm
import org.apache.wicket.markup.html.panel.FeedbackPanel
import org.apache.wicket.protocol.http.servlet.ServletWebRequest
import org.apache.wicket.request.resource.PackageResourceReference
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.RootApp
import net.metrosystems.base.web.component.textfield.MSRichGenTextField
import net.metrosystems.base.web.model.VarModel
import net.metrosystems.base.web.session.RootSession
import net.metrosystems.base.web.ufmlogin.entity.LogonEntity
import net.metrosystems.base.web.ufmlogin.entity.UFMLoginGlue
import net.metrosystems.base.web.welcome.Welcome
import net.metrosystems.ufm.changepassword.ChangePwdScreen
import net.metrosystems.ufm.common.reports.ResourceLoader
import net.metrosystems.base.web.component.wmc.MSWebMarkupContainer
import org.apache.wicket.markup.head.CssHeaderItem
import org.apache.wicket.request.resource.CssResourceReference
import org.apache.wicket.markup.head.OnLoadHeaderItem
import net.metrosystems.base.web.ufmlogin.entity.LogonEntity
import net.metrosystems.base.web.ufmlogin.entity.LogonEntity
import net.metrosystems.base.web.RootAppConstants
import org.apache.wicket.request.mapper.parameter.PageParameters
import org.apache.wicket.ajax.attributes.AjaxRequestAttributes
import net.metrosystems.base.web.behavior.BlockingAjaxCallListener
import net.metrosystems.base.web.behavior.JQueryBehavior
import org.apache.wicket.Component
import net.metrosystems.base.web.component.label.MSLabel
import net.metrosystems.base.web.component.util.MSCompSettings
import net.metrosystems.ufm.suppliercommunication.SCScreen
import scala.concurrent.duration.Duration
import java.util.concurrent.TimeUnit
import org.apache.wicket.Application
import org.apache.wicket.ThreadContext
import org.apache.wicket.request.cycle.RequestCycle
import net.metrosystems.base.util.DateUtil
import net.metrosystems.ufm.supplierassignment.entity.SASelFilterEntity
import net.metrosystems.ufm.supplierassignment.entity.SACUDGlue
import scala.concurrent._
import ExecutionContext.Implicits.global
import scala.util.Success
import scala.util.Failure
import net.metrosystems.ufm.autoexport.AutoExport
import akka.actor.Props
import net.metrosystems.ufm.autoexport.ExportActor
import net.metrosystems.ufm.autoexport.StartAutoExp
import org.slf4j.MDC



class UFMLoginPage extends WebPage {
  this add (new JQueryBehavior())
  this.setOutputMarkupId(true)
  val rootSession = getSession().asInstanceOf[RootSession]
  var loginGlue: UFMLoginGlue = null
  val feedbackMsgs = ListBuffer[String]()
  val isStartUpError=(RootApp.vl_id == -1||RootApp.dbName.equals(""))

  ResourceLoader.locale_=(setUserLocale)
  val loginWmc = MSWebMarkupContainer("loginWmc")
  loginWmc.setOutputMarkupId(true)
  this add loginWmc

  loginWmc add (new Label("logon", ResourceLoader.getKeyVal("logon")))

  val logonEnty = LogonEntity("", "")
  val form = new StatelessForm("loginForm")
  loginWmc add form

  form add (new Label("username", ResourceLoader.getKeyVal("username")))

  val userName = MSRichGenTextField("userName", VarModel(logonEnty.logonName, logonEnty.logonName_=)).setRequired(true)
  userName.setOutputMarkupId(true)
  form add userName

  form add (new Label("pwd", ResourceLoader.getKeyVal("password")))

  val password = new PasswordTextField("password", VarModel(logonEnty.logonPwd, logonEnty.logonPwd_=)).setRequired(true)
  password.setOutputMarkupId(true)
  form add password
  var login_disabe= this.createLoginDisableUI()
  
  form add login_disabe
  var login = this.createLoginUI()
  form add login
  var cancel = this.createCancelUI()
  form add cancel  

  var cancel_disable = this.createCancelDisableUI()
  form add cancel_disable
  
  /*password.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    override def onUpdate(target: AjaxRequestTarget) {
      if (userName.getModelObject().trim().equals("")){
        feedbackPanel.info("Please give username first")
      }
      target.add(feedbackPanel)
    }
  })*/

  val feedbackPanel = new FeedbackPanel("feedback")
  feedbackPanel.setOutputMarkupId(true)
  this add feedbackPanel
  this.messageStatus()
  /**Version setting at login page*/
  //ResourceLoader.locale_=(setUserLocale)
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
  }
  def messageStatus() ={
    form.setEnabled(!isStartUpError)
    this.setVizibility(!isStartUpError)
    add(new Label("version", ResourceLoader.getKeyVal("app_version") + " : " + RootApp.pVersion))
    add( MSLabel("dbConnectionError", VarModel(getString("metro.login.dbconnection.error") ))(MSCompSettings(() => (RootApp.dbName.equals("") ))))
    add( MSLabel("saleLineError", VarModel(getString("metro.login.sl.error") ))(MSCompSettings(() => ( RootApp.vl_id == -1 && !RootApp.dbName.equals("")))))
  }
  def setVizibility(isOkVisible: Boolean)={
    cancel.setVisible(isOkVisible)
    login.setVisible(isOkVisible)
    login_disabe.setVisible(!isOkVisible)
    cancel_disable.setVisible(!isOkVisible)
  }
  def createLoginDisableUI(): AjaxButton ={
    new AjaxButton("login_disabe", form) {
      override def onSubmit(target: AjaxRequestTarget, form: Form[_]) {}
      override def onError(target: AjaxRequestTarget, form: Form[_]) {}
      override def updateAjaxAttributes(attributes: AjaxRequestAttributes) = { }
    }
  }
  def createLoginUI(): AjaxButton ={
    new AjaxButton("login", form) {
      override def onSubmit(target: AjaxRequestTarget, form: Form[_]) {
      super.onSubmit()
      feedbackMsgs.clear
      val ufmUserEnty = getLoginGlue.validateUser(userName.getModelObject(), password.getModelObject(), feedbackMsgs)
      MDC.put("userid", ufmUserEnty.userId)
      getRequest.asInstanceOf[ServletWebRequest].getContainerRequest().setAttribute("ufmUserEnty", ufmUserEnty)
      rootSession.signIn(userName.getModelObject(), password.getModelObject()) match {
          case true => {
            continueToOriginalDestination()
//          if (!continueToOriginalDestination()) {
            val newSession = getApplication().newSession(getRequest(), getResponse()).asInstanceOf[RootSession]
            newSession.setLocale(setUserLocale())
            val sessStore = getApplication().getSessionStore()
            newSession.capture.put(rootSession.user_pwd, password.getModelObject())
            sessStore.removeAttribute(getRequest(), Session.SESSION_ATTRIBUTE_NAME)
            sessStore.setAttribute(getRequest(), Session.SESSION_ATTRIBUTE_NAME, newSession)
            /***Start the Report Scheduler */
            newSession.initializeReportSchedule()
            log.info("User " + newSession.userName + " has been logged in at:" + new Date())
            (getRequest.asInstanceOf[ServletWebRequest].getContainerRequest().getAttribute("chngPwd") != null && getRequest.asInstanceOf[ServletWebRequest].getContainerRequest().getAttribute("chngPwd").asInstanceOf[Boolean]) match {
              case true => {
                var submitParameters: PageParameters = new PageParameters
                submitParameters.set("isFromLogIn", "true")
                setResponsePage(classOf[ChangePwdScreen], submitParameters)
                log.info("Redirecting to ChangePassword")
              }
              case false => setResponsePage(classOf[Welcome]);log.info(s"${RootAppConstants.TRANS_END} Redirecting to Welcome screen")
            }
          }
//          }
//        }
          case false => {
            if (feedbackMsgs.size > 0)
            feedbackMsgs.foreach(msg => feedbackPanel.info((getString(msg)) + " "  + (if(ufmUserEnty != null) (ufmUserEnty.errorMsg) else"") ) ) //feedbackPanel.info(msg))
            if(ufmUserEnty != null && ufmUserEnty.logonRslt.equals(RootAppConstants.LOGON_STATUS_WRONGPWD)){
              logonEnty.logonPwd_=("")
              target.add(password)
            }else if(feedbackMsgs.contains(RootAppConstants.USER_NOT_FOUND)){
              logonEnty.logonName_=("");logonEnty.logonPwd_=(""); target.add(userName); target.add(password)
            }
            target.add(feedbackPanel)
          }
        }
      }
      override def onError(target: AjaxRequestTarget, form: Form[_]) {
        target.add(feedbackPanel)
      }
      override def updateAjaxAttributes(attributes: AjaxRequestAttributes) = {
        super.updateAjaxAttributes(attributes)
        attributes.getAjaxCallListeners().add(new BlockingAjaxCallListener() {
        override def getBeforeSendHandler(comp: Component): CharSequence = {
          "{$.blockUI({message: '<h1>&nbsp;&nbsp;<img src=\"./img/throbber-slow.gif\" />&nbsp;&nbsp;&nbsp;</h1>'});}"
        }
        })
      }
    }
  }
  def createCancelUI(): AjaxButton ={
    new AjaxButton("cancel", form) {
      override def onSubmit(target: AjaxRequestTarget, form: Form[_]) {
      //to be done
       logonEnty.logonPwd_=("")
      target.add(loginWmc)
      target.add(feedbackPanel)
      }
    override def onError(target: AjaxRequestTarget, form: Form[_]) {}
    override def updateAjaxAttributes(attributes: AjaxRequestAttributes) = {
      super.updateAjaxAttributes(attributes)
      attributes.getAjaxCallListeners().add(new BlockingAjaxCallListener() {
        override def getBeforeSendHandler(comp: Component): CharSequence = {
          "{$.blockUI({message: '<h1>&nbsp;&nbsp;<img src=\"./img/throbber-slow.gif\" />&nbsp;&nbsp;&nbsp;</h1>'});}"
        }
      })
      }
    }
  }
  def createCancelDisableUI(): AjaxButton ={
    new AjaxButton("cancel_disable", form) {
      override def onSubmit(target: AjaxRequestTarget, form: Form[_]) { }
      override def onError(target: AjaxRequestTarget, form: Form[_]) {}
    }
  }
  /*def getSessionRoleResolver(urmUsrEnty: UFMUserEntity) = {
    val logicalRoleNames = HashSet[String]()
    urmUsrEnty.getRoles.foreach(role => {
      val logicalRoleName = if (logonEnty.roleMapping.get(role) != None) logonEnty.roleMapping.get(role).get else ""
      if (logicalRoleName != null) logicalRoleNames.+=(logicalRoleName)
    })
    logicalRoleNames
  }*/

  def setLogonError() {
    feedbackMsgs.+=(getString("logon_error_long"))
    logonEnty.logonName_=("")
    logonEnty.logonPwd_=("")
  }
  override def renderHead(response: IHeaderResponse) {
//    response.renderCSSReference(new PackageResourceReference(classOf[RootApp], "ufmplus.css"))
    response.render(CssHeaderItem.forReference(new CssResourceReference(classOf[RootApp], "ufmplus.css")))
//    response.renderOnLoadJavaScript("document.getElementById('loginame').focus();")
     response.render(OnLoadHeaderItem.forScript("document.getElementById('loginame').focus();"))
  }

  /**create Glue object with selected filter entity*/
  def getLoginGlue = {
    if (loginGlue == null) loginGlue = new UFMLoginGlue()
    loginGlue
  } //end of getLogonGlue
  /*
  /*
 *  PROCESS FOR AUTO EXPORT OF BBXD  
*/
/*val application=Application.get
val sess=Session.get
val cycle=RequestCycle.get*/
val scheduler = RootApp.system.scheduler
//val executor = RootApp.system.dispatcher
val startdelayMillis=10000 // 10 sec
val intervalDurationMillis=300000 // 5 mins

val exportActor = RootApp.system.actorOf( Props[ExportActor])

/*val task =  new Runnable { 
  def run() { log.debug("New Thread need to maintain the context of  same request state of the APLICATION,SESSION and REQUEST CYCLE")
    if (!Application.exists()) { 
      ThreadContext.setApplication(application)
      ThreadContext.setSession(sess)
      ThreadContext.setRequestCycle(cycle)
      }
  }
 }*/




//if(!getLoginGlue.isAutoExportJobStarted && !RootApp.isAutoExpStarted ) {
  if(!RootApp.isAutoExpStarted ) {
  try{
  RootApp.isAutoExpStarted=true
 scheduler.schedule( Duration.create(startdelayMillis, TimeUnit.MILLISECONDS),Duration.create(intervalDurationMillis, TimeUnit.MILLISECONDS), exportActor,new StartAutoExp(rootSession))
 getLoginGlue.updateAutoExpFlag(0)
  }catch {
    case e:Exception => log.error("Auto export job sheduler is failed", e)
    RootApp.isAutoExpStarted=false
    getLoginGlue.updateAutoExpFlag(0)
    
  }
}else if(RootApp.isAutoExpStarted) log.info("Auto export job alredy started in other ")
//else if(getLoginGlue.isAutoExportJobStarted && RootApp.isAutoExpStarted) log.info("Auto export job alredy started in other ")

 */
  

  /*
 * END OF AUTO EXPORT IN BBXD  
*/



}