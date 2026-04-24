package net.metrosystems.ufm.userroleaccess.comp

import org.apache.wicket.markup.html.panel.Panel
import net.metrosystems.ufm.generalparameter.comp.ButtonAction
import net.metrosystems.ufm.userroleaccess.UserRoleAccessScreen
import org.apache.wicket.markup.html.WebMarkupContainer
import net.metrosystems.base.web.component.MSModalWindow
import org.apache.wicket.markup.html.form.Form
import scala.collection.mutable.LinkedHashMap
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.markup.html.list.ListItem
import net.metrosystems.base.web.model.VarModel
import org.apache.wicket.ajax.AjaxEventBehavior
import org.apache.wicket.markup.repeater.data.ListDataProvider
import net.metrosystems.base.web.component.MSPagingNavigatorWithSizeControl
import org.apache.wicket.markup.repeater.Item
import org.apache.wicket.markup.repeater.data.DataView
import net.metrosystems.base.web.component.wmc.RowWMC
import net.metrosystems.base.web.component.label.MSLabel
import net.metrosystems.base.web.component.link.MSIndicatingAjaxLink
import net.metrosystems.base.web.component.checkbox.MSAjaxCheckBox
import scala.collection.immutable.List
import scala.collection.JavaConverters._
import scala.collection.mutable.ListBuffer
import scala.collection.JavaConversions._
import net.metrosystems.base.web.session._
import net.metrosystems.ufm.userroleaccess.UserRoleAccessUtil
import net.metrosystems.ufm.userroleaccess.entity.UserRoleAccessEntity
import net.metrosystems.ufm.userroleaccess.entity.PuarHeadEntity
import net.metrosystems.base.util.UFMLogger.log
import org.apache.wicket.ajax.markup.html.AjaxLink
import org.apache.wicket.markup.html.list.ListView

object UserRoleAccessPanel {
  def apply(id: String, loggedInUserId: String, masterList: List[UserRoleAccessEntity], isAdmin: Boolean, parent: UserRoleAccessScreen, role: String) = {
    new UserRoleAccessPanel(id, loggedInUserId, masterList, isAdmin, parent, role)
  }
}
class UserRoleAccessPanel(id: String, loggedInUserId: String, var masterList: List[UserRoleAccessEntity], isAdmin: Boolean, parent: UserRoleAccessScreen, role: String) extends Panel(id) with ButtonAction {
  var _masterList1: ListBuffer[UserRoleAccessEntity] = new ListBuffer()
  _masterList1 ++= masterList
  var pageSize = 10
  var index = 1
  var tabIndex = 1
  val UserRoleTabForm = new Form("UserRoleTapPanelForm")
  this add (UserRoleTabForm)
  UserRoleTabForm.setOutputMarkupId(true)
  //webmarkup container
  val mainwmc = new WebMarkupContainer("mainwmc")
  mainwmc.setOutputMarkupId(true)
  mainwmc.setOutputMarkupPlaceholderTag(true)
  this.add(mainwmc)
  UserRoleTabForm.add(mainwmc)
  /* Add the model window */
  val modal: MSModalWindow = new MSModalWindow("modal")
  UserRoleTabForm add modal
  var linkMap = LinkedHashMap[String, AjaxLink[String] with java.io.Serializable]()
  mainwmc add createIndicatingAjaxLink("ScreenNameLnk", linkMap)
  def createIndicatingAjaxLink(id: String, linkMap: LinkedHashMap[String, AjaxLink[String] with java.io.Serializable]) = {
    /*The ascendingSort variable stores the sorting order and switches to the other value after a 
      sorting has been done. */
    var ascendingSort = true
    /*A new Link is being created with the sorting mechanism inside the onClick method */
    val msiAjaxLink = new MSIndicatingAjaxLink[String](id) with java.io.Serializable {
      def onClick(target: AjaxRequestTarget) {
        /*  Clear the master list */
        _masterList1.clear();
        _masterList1.++=(_masterList1.toList);
        var sortingAlg = this.getId() match {
          
          case ("ScreenNameLnk") if ascendingSort => (a1: UserRoleAccessEntity, a2: UserRoleAccessEntity) => {
              if (a1.screenName == null) true else if (a2.screenName == null) false else if (a1.screenName < a2.screenName) true else false
            }
            case ("ScreenNameLnk") => (a1: UserRoleAccessEntity, a2: UserRoleAccessEntity) => {
              if (a1.screenName == null) false else if (a2.screenName == null) true else if (a1.screenName > a2.screenName) true else false
            }
         
        }
        /*  switch sorting order so that next time sorting will be done the other way round */
        ascendingSort = !ascendingSort
        /* now add/replace the data view anew and by doing this the newly created sorted list will be taken. */
        _masterList1.appendAll(masterList.sortWith(sortingAlg))
        mainwmc.addOrReplace(puarDataView)
        /*tell the AJAX request target to render the container anew */
        target.add(mainwmc)
        //target.appendJavaScript("$('input[tabindex=1]').select();")
        target.appendJavaScript("$('input:text:visible:enabled:first').select();")
      } //end of onClick
    } //end of MSIndicatingAjaxLink
    parent.rootSession.setUserPreferedColInPanel(msiAjaxLink, id, this)
    msiAjaxLink.setOutputMarkupId(true)
    linkMap += (id -> msiAjaxLink)
    msiAjaxLink
  }
  /* this headEntityList is used to create header check based on the available puarchase area List*/
  val headerEntityList = UserRoleAccessUtil.availablePuarList.map(ele => PuarHeadEntity(ele, false)).sortBy(_.puar.toInt)
  var puarhrv = new ListView("suphrv", headerEntityList.asJava) {
    def populateItem(item: ListItem[PuarHeadEntity]) {
      val enty = item.getModelObject()
      item.add(new MSLabel("PuarCheck", VarModel(enty.puar)))
      var headCheck = MSAjaxCheckBox("stgcheckbox", VarModel(enty.isSelected, (bool: Boolean) =>
        {
          enty.isSelected = (bool);
          _masterList1.foreach { ele1 =>
            ele1.puarList.foreach { ele =>
              if (ele.puar == enty.puar) {
                ele.isSelected = enty.isSelected
              }
            }
          }
        }), (target: AjaxRequestTarget) => {
        parent.btnPanel.setBtnEnabled(true, target)
        target add mainwmc
      }, mainwmc)

      item.add((headCheck).add(new AjaxEventBehavior("onChange") {
        def onEvent(target: AjaxRequestTarget): Unit = {
        log.info("head check is changed")
          parent.btnPanel.setBtnEnabled(true, target)
        }
      }))
    }
  }
  puarhrv.setOutputMarkupId(true)
  mainwmc.add(puarhrv)
  var ldv = new ListDataProvider[UserRoleAccessEntity](_masterList1)
  var puarDataView = preparePUARDataView(ldv)
  mainwmc.add(puarDataView)
  def preparePUARDataView(ldv: ListDataProvider[UserRoleAccessEntity]): DataView[UserRoleAccessEntity] = {
    var puarDataView = new DataView[UserRoleAccessEntity]("PUARTable", ldv) {
      val serialVersionUID = 1L
      @Override
      def populateItem(item: Item[UserRoleAccessEntity]) {
        /* Reassign the page size, if user changes the page size*/
        var isPageChanged = false
        var itemsPerPage = getItemsPerPage
        if (pageSize != itemsPerPage) {
          isPageChanged = true
          pageSize = itemsPerPage.toInt
        } //end of page size change check.
        val puarVO = item.getModelObject()
        //#W6S
        val wmc = new RowWMC("wmc", item)
        wmc.setOutputMarkupId(true)
        item add wmc
        /* Wicket binding and column binding value object */
        wmc.add(new MSLabel("screenName", VarModel(parent.getKeyVal(puarVO.screenName))).setVisible(linkMap.get("ScreenNameLnk").get.isVisible))
  var puarvrv = new ListView("puarvrv", puarVO.puarList.sortBy(_.puar.toInt).asJava) {
          def populateItem(item1: ListItem[PuarHeadEntity]) {
            val puarEnty = item1.getModelObject()
            var usercheck = MSAjaxCheckBox("usercheck", VarModel(puarEnty.isSelected, (bool: Boolean) =>
              {
                puarEnty.isSelected = (bool);
              }), (target: AjaxRequestTarget) => {}, mainwmc)
            item1.add((usercheck).add(new AjaxEventBehavior("onChange") {
              def onEvent(target: AjaxRequestTarget): Unit = {
                parent.btnPanel.setBtnEnabled(true, target)
              }
            }))
          }
        }
        puarvrv.setOutputMarkupId(true)
        wmc.add(puarvrv)
      }
    } //end of puardataview
    /*UFM-524 Usability - Ease up screen handling by saving number of lines user-screen individual*/
  val userPreferedRows=parent.rootSession.getUserPreferedRowsInDB(this.getClass.getSimpleName)
  if(userPreferedRows!=0)pageSize=userPreferedRows
    puarDataView setItemsPerPage (pageSize)
    puarDataView
  } //end of creating a DataView.
  
/**
   * Method to respond for button panel save.
   */
  override def onSaveClick(target: AjaxRequestTarget) {
    try {
      doOnExecute(target)
    } catch {
      case e: Throwable => {
        parent.showErrorMsg(parent.getKeyVal("saveUserRolesFailed") + ":" + e.getMessage(), target)
      }
    }
  } //end of save click

  def doOnExecute = (target: AjaxRequestTarget) => {
    log.trace("called onExecute")
    /** if F8 shall be limited to execute only when modal is shown ... */
     try {
      parent.entityList.+=(role -> _masterList1.toList)
      parent.rtSession.userAccessSelMap = UserRoleAccessUtil.transformToDBEntityFormat(parent.entityList)
      parent.rootSession.setUserAccessPreferencesInDB
      //to refresh the panel
      onCancelClick(target)
     parent.showInfo("saveUserRolesSuccess", target)
      parent.btnPanel.setBtnEnabled(false, target)
 } catch {
      case e: Throwable => {
        log.error("Reseting  UserRolePanel  failed, reason:" , e)
      }
    }
  } //end of doOnExecute

  /**
   * Method to respond for button panel refresh.
   */
  override  def onCancelClick(target: AjaxRequestTarget) {
    log.debug("Button click is triggered in UserRolePanel class")
    try {
      _masterList1.clear
      val entityList = UserRoleAccessUtil.getDisplayListValues(parent.rtSession.userAccessSelMap)
      _masterList1 ++= entityList.get(role).get
      headerEntityList.map(_.isSelected = false)
      target add mainwmc
      parent.showInfo("reloadUserRolesSuccess", target)
      parent.buttonPanel.setBtnEnabled(false, target)
    } catch {
      case e: Throwable => {
        log.error("Reseting  UserRolePanel  failed, reason:" , e)
      }
    }
  } //end of cancel click.

  /* Adding the article list pager */
  mainwmc.add(new MSPagingNavigatorWithSizeControl("pager", puarDataView, null, true, null, null, null,this.getClass.getSimpleName))

  /* */
  /**
   * For any initialization operations.
   */ /*
*/ def doInitialize = {
    (_masterList1.size > 0) match {
      case true => _masterList1.head
      case _    => /* Nothing to do */
    }
  } // end of doInitialize

}
 

