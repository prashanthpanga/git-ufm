package net.metrosystems.ufm.common.reportbox
import net.metrosystems.base.web.{RootWebpage,RootApp}
import org.apache.wicket.ajax.{AbstractDefaultAjaxBehavior,AjaxRequestTarget}
import scala.collection.mutable.ListBuffer
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.markup.html.image.Image
import org.apache.wicket.request.mapper.parameter.PageParameters
import org.apache.wicket.request.resource.ContextRelativeResource
import net.metrosystems.base.web.component.panel.EmptyPanel
import net.metrosystems.ufm.common.reportbox.comp.ReportBoxPanel
import net.metrosystems.ufm.common.reports.entity.ReportDescription
import org.apache.wicket.markup.head.IHeaderResponse
import org.apache.wicket.Component
import net.metrosystems.base.web.RootAppConstants
import net.metrosystems.base.web.component.link.MSAjaxLink
import net.metrosystems.base.util.UFMLogger.log
import org.apache.wicket.request.http.handler.RedirectRequestHandler
import net.metrosystems.base.web.component.util.MSCompSettings
import net.metrosystems.base.web.session.RootSession
import net.metrosystems.ufm.common.reports.ReportProxy
import org.apache.wicket.ajax.AjaxSelfUpdatingTimerBehavior
import org.apache.wicket.util.time.Duration
import org.apache.wicket.markup.head.OnLoadHeaderItem

/**
 * Main screen for report box
 */

class ReportBoxScreen(val pageParameters: PageParameters = new PageParameters()) extends RootWebpage(pageParameters) {

  def pageCaption(): String = { "Reports Box" }

  /** Yellow Panel and Button Panel */
  var yellowPanel = new EmptyPanel("yellowPanel")

  def buttonPanel = new EmptyPanel("buttonPanel")

  var showData = false

  val rdsLb = ReportProxy.userReports

  /** Create an empty list and then re-assign the list with doInitialiye method*/

  val showDataWmc = new WebMarkupContainer("showDataWmc") {
    override protected def onConfigure() = {
      setVisibilityAllowed(true)
    }
  } //end of showDataWmc  def   
  showDataWmc.setOutputMarkupId(true)
  showDataWmc.setOutputMarkupPlaceholderTag(true)
  this.add(showDataWmc)

  var reportBoxPanel = getReportboxPanel

  /**Get the Report Box  Panel with Filtered Data*/
  def getReportboxPanel: ReportBoxPanel = {
    if (rdsLb != null && !rdsLb.isEmpty) {
      val rptsWithData = getFilterData(rdsLb)
      log.debug("Logged user's Reports :" + rptsWithData)
      reportBoxPanel = if (!rptsWithData.isEmpty) new ReportBoxPanel("reportsPanel", rptsWithData.toList, this)
      else new ReportBoxPanel("reportsPanel", List[ReportDescription](), this)
    } else {
      reportBoxPanel = new ReportBoxPanel("reportsPanel", List[ReportDescription](), this)
    }
    showDataWmc.add(reportBoxPanel)
    reportBoxPanel
  } //end of getReportboxPanel

  val doErrorFunc = (target: AjaxRequestTarget) => { log.debug("********Error occurred***********") }

  val refresh = MSAjaxLink("refresh", doRefreshFunc, doErrorFunc, this, toolTip = "Refresh")(MSCompSettings(() => true, () => true))
  refresh.setOutputMarkupId(true)

  def doRefreshFunc = (target: AjaxRequestTarget) => {
    log.debug("Refresh Report Box triggered")
    removeMsg(target)
    reportBoxPanel.rds = Nil
    log.debug("updated list, getting from report proxy " + ReportProxy.userReports)
    reportBoxPanel.rds.++=(getFilterData(ReportProxy.userReports))
    log.debug("Logged user's Reports :" + reportBoxPanel.rds)
    reportBoxPanel.prepareReportData()
    target.add(reportBoxPanel.mainWmc)
  }
  
   /**Automatic update in every 59 seconds*/
  add(new AjaxSelfUpdatingTimerBehavior(Duration.seconds(59)) {
   override def onPostProcessTarget(target :AjaxRequestTarget) = {
      doRefreshFunc(target)
    }
  }) 
  
  /** Get the filter data based on condition */
  def getFilterData(rdList: ListBuffer[ReportDescription]) = rdList.filter(rd => !rd.status.equals(RootAppConstants.STATUS_DOWNLOADED) && !rd.status.equals(RootAppConstants.STATUS_FAILED) && rd.user.equalsIgnoreCase(rootSession.userId))
  
  var jq = new AbstractDefaultAjaxBehavior {
    def respond(target: AjaxRequestTarget) {}
    override def renderHead(comp: Component, response: IHeaderResponse) {
      val str = """
			  	$('#allpage').css('background' , 'none');	  	
			  	$('#headercols,#buttonPanel').hide();
			  	$('#pagecontent').css('margin-top' , '0px')
    		    $('.middlecolumn').css('min-width','600px')	    
			  	"""
//      response.renderOnLoadJavaScript(str)
      response.render(OnLoadHeaderItem.forScript(str))
    }
  }

  /** Shows Message  types like info or error*/
  def showMsg(msg: String, msgType: String): Unit = {
    msgType match {
      case "info" => info(msg)
      case "error" => error(msg)
      case _ => "Not supported type"
    } //end of match
    add(feedbackPanel)
  } //end of showMsg  

  override def onInitialize() {
    super.onInitialize()
    this.add(showDataWmc)
    this.menulv.setVisibilityAllowed(false)
    this.add(jq)
  }
}