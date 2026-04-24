package net.metrosystems.base.web.welcome
import org.apache.wicket.request.mapper.parameter.PageParameters
import net.metrosystems.base.web.RootWebpage
import net.metrosystems.base.web.component.MSModalWindow
import net.metrosystems.base.web.component.label.MSLabel
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.extensions.ajax.markup.html.modal.ModalWindow
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.markup.html.panel.EmptyPanel
import org.apache.wicket.markup.html.panel.Panel
import net.metrosystems.base.web.welcome.entity.RecieveMessageEntity
import scala.collection.mutable.ListBuffer
import com.fasterxml.jackson.databind.ser.impl.PropertySerializerMap.Empty
import net.metrosystems.base.web.RootApp
import java.sql.PreparedStatement
import java.sql.ResultSet
import java.sql.Connection
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.ufm.common.util.UFMUtils
import net.metrosystems.ufm.sendmessage.entity.SendMessageGlue
import net.metrosystems.base.web.welcome.entity.UserPreferedData
import net.metrosystems.base.web.RootAppConstants
import net.metrosystems.base.web.welcome.entity.ToDoProjExpGlue
import net.metrosystems.base.web.welcome.entity.ToDoProjExpEntity
import org.apache.wicket.request.resource.ContextRelativeResource
import org.apache.wicket.markup.html.image.Image
//import net.metrosystems.base.web.welcome.RecieveMessageHomePanel



 class Welcome(val pageParameters: PageParameters = new PageParameters()) extends RootWebpage(pageParameters) {

   def pageCaption: String = { "Welcome to UFM Plus" }
   override def title = { "UFM Plus" }
  def yellowPanel = new EmptyPanel("yellowPanel")
   def buttonPanel: Panel=new EmptyPanel("buttonPanel")
  var sendMessageGlue= new SendMessageGlue(UserPreferedData(puarList,userSidList,userRole4Notification, rootSession.userId()))
  
    /** Empty Image*/
  val img = new Image("empty", new ContextRelativeResource("/img/emptySet.png"))
  img.setVisible(false)
  add(img)
  
  var allProjectList: ListBuffer[ToDoProjExpEntity]= ListBuffer[ToDoProjExpEntity]()
 
 val userMessageList=sendMessageGlue.getMessageEntities(isUnReadOnly = true)
 
   val unExpProjectList = ListBuffer[ToDoProjExpEntity]()
   val expProjectList = ListBuffer[ToDoProjExpEntity]()
   
   val toDoProjExpGlue = new ToDoProjExpGlue()
   unExpProjectList ++= toDoProjExpGlue.getUnExportedAssortmnets()
   expProjectList ++= toDoProjExpGlue.getExportedAssortments()
   
  val webmarkup = new WebMarkupContainer("RecieveMsgPanel") {
    override protected def onConfigure() = {
      setVisibilityAllowed(userRole4Notification != 0)
    }
  } //end of btnwmc  
  
    this add webmarkup
  webmarkup.setOutputMarkupId(true)
  webmarkup.setOutputMarkupPlaceholderTag(true)
    
  val panel=new RecieveMessageHomePanel("RecieveMessageHomePanel",userMessageList, this)
  webmarkup.add(panel)
  
  val dashboardWMC = new WebMarkupContainer("DashboardWMC") {
    override protected def onConfigure() = {
      if (allProjectList.size != 0) {
        img.setVisible(false)
        setVisibilityAllowed((userRole4Dashboard == 1 || userRole4Dashboard == 2))
      } else { img.setVisible(true); setVisibilityAllowed(false) }
    }
  }
  
  this add dashboardWMC
  dashboardWMC.setOutputMarkupId(true)
  dashboardWMC.setOutputMarkupPlaceholderTag(true)

  if (rootSession.isCmUser) {
    val saPUARList = screenPuarList.get("mainmenu_supplierassignment") match {
      case Some(x) => rootSession.userAssortments.map(assortment => assortment.puar).distinct.intersect(screenPuarList.get("mainmenu_supplierassignment").get.map(_.toInt))
      case None    => List[Int]()
    }
    val saProj = (unExpProjectList ++ expProjectList).filter(ele => saPUARList.distinct.contains(ele.puar) && ele.flowType == "BBxD")
    val stasPUARList = screenPuarList.get("mainmenu_stock_assignment") match {
      case Some(x) => rootSession.userAssortments.map(assortment => assortment.puar).distinct.intersect(screenPuarList.get("mainmenu_stock_assignment").get.map(_.toInt))
      case None    => List[Int]()
    }
    val stasProj = (unExpProjectList ++ expProjectList).filter(ele => stasPUARList.distinct.contains(ele.puar) && ele.flowType == "CS")
    allProjectList = (saProj ++ stasProj)
  }
 else if (rootSession.isAdminUser)  allProjectList = (unExpProjectList ++ expProjectList)
 else allProjectList

  val dashboardPanel = new ToDoExports("ToDoExports", allProjectList, this)
  dashboardWMC.add(dashboardPanel)

   val userRole4Dashboard = {
    if (rootSession.isAdminUser) RootAppConstants.ADMIN_USER // ADMIN
	else if (rootSession.isCmUser) RootAppConstants.ONLY_CB_USER // Only CB
    else if (!rootSession.isAdminUser && rootSession.isCmUser) RootAppConstants.ONLY_CB_USER  // Only CB
    else if (!rootSession.isAdminUser && !rootSession.isCmUser && rootSession.isStroreUser) RootAppConstants.ONLY_STORE_USER  // Only Store user
    else 0
  }

   override def onInitialize() {
    super.onInitialize()
    try {
     
      this add (MSLabel("message", pageParameters.get("msg").toString("")))
      if (!pageParameters.get("chngPwdmsg").isNull() && !pageParameters.get("chngPwdmsg").isEmpty()) { info(pageParameters.get("chngPwdmsg")); add(feedbackPanel) }
       this add webmarkup
    } catch {
      case e: Exception => info("Exception error" ,e)
   }
  }
   }
