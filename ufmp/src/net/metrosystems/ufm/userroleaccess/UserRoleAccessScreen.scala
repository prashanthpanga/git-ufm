package net.metrosystems.ufm.userroleaccess

import scala.collection.mutable.ListBuffer

import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.extensions.markup.html.tabs.AbstractTab
import org.apache.wicket.extensions.markup.html.tabs.ITab
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.markup.html.panel.Panel
import org.apache.wicket.model.Model
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.RootApp
import net.metrosystems.base.web.RootWebpage
import net.metrosystems.base.web.component.panel.EmptyPanel
import net.metrosystems.base.web.component.panel.MSAjaxTabbedPanel
import net.metrosystems.base.web.session.RootSession
import net.metrosystems.ufm.common.user.UserRole
import net.metrosystems.ufm.generalparameter.GeneralParameter
import net.metrosystems.ufm.generalparameter.GeneralParameter
import net.metrosystems.ufm.generalparameter.comp.GenParamButtonPanel
import net.metrosystems.ufm.userroleaccess.comp.UserRoleAccessButtonPanel
import net.metrosystems.ufm.userroleaccess.comp.UserRoleAccessPanel

class UserRoleAccessScreen extends RootWebpage {
  def yellowPanel = new EmptyPanel("yellowPanel")
  def pageCaption: String = { getKeyVal("mainmenu_UserRoles") };
  def content(): String = { "UserRoles" };
  val rtSession = getSession().asInstanceOf[RootSession]
  /*To convert dbEntities to DisplayEntities*/
  val entityList = UserRoleAccessUtil.getDisplayListValues(rtSession.userAccessSelMap)
 
  //val userRoleList = List[Int](UserRole.CM, UserRole.READ, UserRole.SC, UserRole.STORE, UserRole.STORE2)
  val userRoleList=RootApp.userRole.split(',').toList.map(_.toInt).filterNot(_==4)
  var btnPanel: UserRoleAccessButtonPanel = null
  def buttonPanel = getButtonPanel
  var tab1: AbstractTab = null

  /* To make the button panel call singleton */
  def getButtonPanel(): UserRoleAccessButtonPanel = {
    if (btnPanel == null) { btnPanel = new UserRoleAccessButtonPanel("buttonPanel", this) }
    btnPanel
  }
  var selectedPanel: Panel = null
  var Form = new Form("form") {
    override protected def onSubmit(): Unit = {
      log.debug("Onsubmit is called")
    }
  } // end of form

  var tabbedPane = new MSAjaxTabbedPanel("urtabs", getTabs, getButtonPanel().btnSave.getMarkupId(),
    Form, feedbackPanel, getKeyVal("tabChangeWithoutSaveMsg")) {
    override def onAjaxUpdate(target: AjaxRequestTarget): Unit = {
	 onCancelClick(target)
      removeMsg(target)
    }
  };
  Form.add(tabbedPane)

  val isAdminUser = rtSession.isAdminUser
  /**
   * To get the GeneralParameter page object.
   */
  def getUserRoles = this

  /**
   * To get the list of tabs for TabbedPane
   */

  def getTabs(): List[ITab] = {
    var tabList: ListBuffer[ITab] = ListBuffer[ITab]()
    try {
      userRoleList.foreach { ele =>
        {
          var name = ele match {
            case UserRole.CM     => "CM"
            case UserRole.READ   => "READ"
            case UserRole.SC     => "SC"
            case UserRole.STORE  => "STORE"
            case UserRole.STORE2 => "STORE2"
            case UserRole.ADMIN => "ADMIN"
            case _              => ele.toString
          }
          tab1 = (new AbstractTab(new Model(name)) {
            override def getPanel(panelId: String) = {
              selectedPanel = UserRoleAccessPanel(panelId, getLoggedInUserID, getDisplayEntites(ele), isAdminUser, getUserRoles, ele.toString);

              selectedPanel
            }
          })
          tabList.+=(tab1)
        }
      }
    } catch {
      case e: Throwable => log.error("user role tab panel loading is failed", e)
    }
    tabList.toList
  }

  /*To get DisplayEntites*/
  def getDisplayEntites(role: Int) = {
    entityList.get(role.toString()).isDefined match {
      case true => entityList.get(role.toString()).get
      case _    => List.empty
    }
  }
  /**
   * To respond on button panel save button
   */
  def onSaveClick(target: AjaxRequestTarget) {
    if (selectedPanel.isInstanceOf[UserRoleAccessPanel]) {
      var orgPanel = selectedPanel.asInstanceOf[UserRoleAccessPanel]
      orgPanel.onSaveClick(target)
    }
  }

  /**
   * To respond on button panel refresh button
   */
  def onCancelClick(target: AjaxRequestTarget) {
    if (selectedPanel.isInstanceOf[UserRoleAccessPanel]) {
      var orgPanel = selectedPanel.asInstanceOf[UserRoleAccessPanel]
      orgPanel.onCancelClick(target)
    }
  }
  /**
   * To do the initial operations of a page
   */
  override def onInitialize() {
    log.trace("entering onInitialize()")
    super.onInitialize()
    this add Form
    log.trace("leaving onInitialize()")
  } // end of onInitialize 
}
