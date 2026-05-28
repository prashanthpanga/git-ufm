package net.metrosystems.ufm.template

import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.RootWebpage
import net.metrosystems.base.web.component.panel.EmptyPanel
import net.metrosystems.base.web.session.RootSession
import org.apache.wicket.markup.html.panel.Panel
import net.metrosystems.ufm.template.comp.TemplateButtonPanel
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.markup.html.WebMarkupContainer
import scala.collection.mutable.ListBuffer
import net.metrosystems.ufm.template.entity.TemplateTableEntity
import java.text.SimpleDateFormat
import net.metrosystems.ufm.template.comp.TableTemplatePanel

 
@serializable
class TemplateScreen extends RootWebpage{
	log.debug("====== Creating Screen ========")
	setOutputMarkupId(true)
  
	def yellowPanel = new EmptyPanel("yellowPanel")
	def pageCaption: String = { "Template Screen" };
	def content(): String = {"Template Screen" };
	def buttonPanel = getButtonPanel
	val rtSession = getSession().asInstanceOf[RootSession]
	var selectedPanel:Panel = null
	var btnPanel:TemplateButtonPanel = null
	
	
	// To know whether the logged in user is admin user or not.
	val isAdminUser = rtSession.isAdminUser
	
    // Variables which will be used in onConfigure 
	var isMainBlockVisible = true

	
	val mainForm = new Form("mainForm")
	this add (mainForm)
	mainForm.setOutputMarkupId(true)
	
    // creating the DIV Blocks
	val mainBlock = new WebMarkupContainer("mainBlock") {
		override protected def onConfigure() = {
			setVisibilityAllowed(isMainBlockVisible)
		}
	} //end of jobStatusBlock wmc def   
	mainBlock.setOutputMarkupId(true)
	mainBlock.setOutputMarkupPlaceholderTag(true)
	mainForm add mainBlock

	
	// TESTDATA!!! TESTDATA!!! TESTDATA!!! TESTDATA!!! TESTDATA!!!
	var lbResultMaster = new ListBuffer[TemplateTableEntity]()
	val dateFormat = new SimpleDateFormat("dd.MM.yyyy");
	val date = dateFormat.parse("01.01.2001");
	lbResultMaster.append(new TemplateTableEntity(1,"Test",true, date))
	var masterJobStatusList = lbResultMaster.toList
	
	/* Table */
	val tableTemplatePanel = new TableTemplatePanel("tableTemplatePanel", masterJobStatusList, this)
	mainBlock add tableTemplatePanel

	/**
	 *  To make the button panel call singleton 
	 */
	def getButtonPanel(): TemplateButtonPanel = {  
		if(btnPanel == null) { btnPanel = new TemplateButtonPanel("buttonPanel", this) } 
		btnPanel
	}

	/**
	 * To do the initial operations of a page
	 */
	override def onInitialize() {
	    log.trace("entering onInitialize()")
	    super.onInitialize()
	    this add mainForm
	    log.trace("leaving onInitialize()")    
	} //end of onInitialize	
	
}