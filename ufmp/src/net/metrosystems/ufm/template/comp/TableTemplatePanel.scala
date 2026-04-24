package net.metrosystems.ufm.template.comp

import net.metrosystems.ufm.jobcontrol.JobControlScreen
import org.apache.wicket.markup.html.panel.Panel
import net.metrosystems.ufm.template.entity.TemplateTableEntity
import scala.collection.mutable.ListBuffer
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.ajax.markup.html.AjaxLink
import net.metrosystems.base.web.component.link.MSIndicatingAjaxLink
import org.apache.wicket.ajax.AjaxRequestTarget
import scala.collection.mutable.ListMap
import scala.collection.mutable.LinkedHashMap
import org.apache.wicket.markup.repeater.data.ListDataProvider
import scala.collection.JavaConversions.{bufferAsJavaList, seqAsJavaList}
import org.apache.wicket.markup.repeater.data.DataView
import net.metrosystems.base.web.behavior.setTabFocusOnLoad
import org.apache.wicket.markup.repeater.Item
import net.metrosystems.base.web.component.wmc.RowWMC
import net.metrosystems.base.web.component.util.MSCompSettings
import net.metrosystems.base.web.model.VarModel
import net.metrosystems.base.web.component.label.MSLabel
import net.metrosystems.base.web.component.textfield.MSRichGenTextField
import org.apache.wicket.validation.validator.StringValidator
import org.apache.wicket.ajax.form.AjaxFormComponentUpdatingBehavior
import net.metrosystems.base.web.component.checkbox.MSAjaxCheckBox
import org.apache.wicket.ajax.AjaxEventBehavior
import net.metrosystems.base.web.behavior.TableClickSelectionBehavior
import net.metrosystems.base.web.behavior.TableHighlightBehavior
import net.metrosystems.base.web.component.MSPagingNavigatorWithSizeControl
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.ufm.template.TemplateScreen
import java.util.Date
import net.metrosystems.base.util.DateUtil
import java.text.SimpleDateFormat
import net.metrosystems.base.web.RootApp

class TableTemplatePanel (id: String, var masterList: List[TemplateTableEntity], mainPage: TemplateScreen) extends Panel(id){
 
  // #######################################
  // general panel properties / activities
  // #######################################
  // access to the mainPage
    val _mainPage = mainPage
  // attribute for holding error messages 
  var errMsg = ""

  // creating the form
  val mainForm = new Form("mainForm")
  this add (mainForm)
  mainForm.setOutputMarkupId(true)
    
  // creating main WebMarkupContainer for the table
  val mainwmc = new WebMarkupContainer("mainwmc")
  mainwmc.setOutputMarkupId(true)
  mainForm.add(mainwmc)

  // #######################################
  // Table Template Start
  // #######################################
    
  // To capture the page number of the list data view pager 
  var currTableListPage = 1
  // Size of the page in page navigator for the list data view 
  var pageSize = 20
  // This attribute holds the currently selected row 
  // By making it an attribute, it is possible to access it also from other Panels 
  var selectedTableEntity: TemplateTableEntity = null
  var selTableEntity: TemplateTableEntity = _

  val _masterList: ListBuffer[TemplateTableEntity] = new ListBuffer()

  // Initially Sort the master list for an attribute in ascending order 
  _masterList.++=:(masterList.sortWith((a, b) => (a.templateInt < b.templateInt)))

  // Variables which will be used in panels functionality like, 
  // next and previous store view navigation
  var currTableIndex = -1
  var currTableOnPaginatorIndex = 1

    
  
  
    /* Create Header List
   The Header is created by adding AJAX Links to a WebMarkupContainer
   Additionally we add the IDs of the Links to a ListMap
   This ListMap is later used during the population of the data to decide if the column shall be visible or not
   If the Header column is visible then the data column shall also be visible 
   and the other way round. */

  var linkMap = LinkedHashMap[String, AjaxLink[String] with java.io.Serializable]();
  mainwmc add createIndicatingAjaxLink("tableTemplatePanel_templateIntLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("tableTemplatePanel_templateStringLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("tableTemplatePanel_templateBooleanLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("tableTemplatePanel_templateDateLnk", linkMap)
	     
  
  def createIndicatingAjaxLink(id: String, linkMap: LinkedHashMap[String, AjaxLink[String] with java.io.Serializable]) = {
    /* The ascendingSort variable stores the sorting order and switches to the other value after a 
      sorting has been done. */
    var ascendingSort = true

    /* A new Link is being created with the sorting mechanism inside the onClick method */
    val msiAjaxLink = new MSIndicatingAjaxLink[String](id) with java.io.Serializable {
      def onClick(target: AjaxRequestTarget) {

        /* Clear the master list */
        masterList = Nil; masterList.++=(_masterList.toList);
        _masterList.clear();
 
        var sortingAlg = this.getId() match {
          case ("tableTemplatePanel_templateIntLnk") if ascendingSort => (a1: TemplateTableEntity, a2: TemplateTableEntity) => if (a1.templateInt < a2.templateInt) true else false
          case ("tableTemplatePanel_templateIntLnk") => (a1: TemplateTableEntity, a2: TemplateTableEntity) => if (a1.templateInt > a2.templateInt) true else false
          case ("tableTemplatePanel_templateStringLnk") if ascendingSort => (a1: TemplateTableEntity, a2: TemplateTableEntity) => if (a1.templateString < a2.templateString) true else false
          case ("tableTemplatePanel_templateStringLnk") => (a1: TemplateTableEntity, a2: TemplateTableEntity) => if (a1.templateString > a2.templateString) true else false
          case ("tableTemplatePanel_templateBooleanLnk") if ascendingSort => (a1: TemplateTableEntity, a2: TemplateTableEntity) => if (a1.templateBoolean < a2.templateBoolean) true else false
          case ("tableTemplatePanel_templateBooleanLnk") => (a1: TemplateTableEntity, a2: TemplateTableEntity) => if (a1.templateBoolean > a2.templateBoolean) true else false
          case ("tableTemplatePanel_templateDateLnk") if ascendingSort => (a1: TemplateTableEntity, a2: TemplateTableEntity) => a1.templateDate.after(a2.templateDate)
          case ("tableTemplatePanel_templateDateLnk") => (a1: TemplateTableEntity, a2: TemplateTableEntity) => a1.templateDate.after(a2.templateDate)
          case _ => (a1: TemplateTableEntity, a2: TemplateTableEntity) => true
        } //end of match

        /* switch sorting order so that next time sorting will be done the other way round */
        ascendingSort = !ascendingSort
        _masterList.appendAll(masterList.sortWith(sortingAlg))

        /* tell the AJAX request target to render the container anew */
        target.add(mainwmc)
        target.appendJavaScript("$('input[tabindex=1]').select();")
      } //end of onClick
    } //end of MSIndicatingAjaxLink

      //to set user preferred column in panel 
    mainPage.rootSession.setUserPreferedColInPanel(msiAjaxLink,id, this)

    msiAjaxLink.setOutputMarkupId(true)
    linkMap += (id -> msiAjaxLink)
    msiAjaxLink
  } //end of createIndicatingAjaxLink

  
  
  /* To create the list data view for the table*/
  var ldv = new ListDataProvider[TemplateTableEntity](_masterList)


  var tableDataView = new DataView[TemplateTableEntity]("tableList", ldv) {
    val serialVersionUID = 1L
    add(new setTabFocusOnLoad())

    @Override
    def populateItem(item: Item[TemplateTableEntity]) {
      /* Reassign the page size, if user changes the page size */
      var isPageChanged = false
      var itemsPerPage = getItemsPerPage
      if (pageSize != itemsPerPage) {
        isPageChanged = true
        pageSize = itemsPerPage.toInt
      } //end of page size change check.

      /* This WebMarkupContainer will hold a master record and all of the detail records
	         this is necessary if one needs to do something which shall effect a master record 
	         and all its detail records e.g. even/odd colorscheme */
      val wmc = new RowWMC("wmc", item, () => {
        val absoluteIndex = _masterList.indexOf(selectedTableEntity)
        val relIndex = absoluteIndex % (getItemsPerPage()) 
        relIndex.toInt
      })
      wmc.setOutputMarkupId(true)
      item add wmc

      val templateTableEntity = item.getModelObject()

      // function 
      val ajaxCheckBoxFunct = (target: AjaxRequestTarget) => {
    	  mainPage.buttonPanel.setBtnEnabled(true, target)
      }

      //***************************************
      // creating columns START
      //***************************************
      
      // creating models 
      val templateIntModel = VarModel(templateTableEntity.templateInt)
      val templateStringModel = VarModel(templateTableEntity.templateString, templateTableEntity.templateString_=(_ : String))
      val templateBooleanModel = VarModel(templateTableEntity.templateBoolean, templateTableEntity.templateBoolean_=(_ : Boolean))
      val templateDateModel = VarModel(DateUtil.formatDateTime(templateTableEntity.templateDate))
//      val templateDateModel = VarModel(DateUtil.formatDateTime(templateTableEntity.templateDate), templateTableEntity.templateDate_=(RootApp.dateFormat.parse(_)))
      
      //creating component settings
      val templateIntSet = MSCompSettings(()=>linkMap.get("tableTemplatePanel_templateIntLnk").get.isVisible)
      val templateStringSet = MSCompSettings(()=>linkMap.get("tableTemplatePanel_templateStringLnk").get.isVisible)
      val templateBooleanSet = MSCompSettings(()=>linkMap.get("tableTemplatePanel_templateBooleanLnk").get.isVisible)
      val templateDateSet = MSCompSettings(()=>linkMap.get("tableTemplatePanel_templateDateLnk").get.isVisible)
      
      var templateIntField = MSLabel("templateIntField",templateIntModel ) (templateIntSet) 
      var templateStringField = MSRichGenTextField("templateStringField", templateStringModel) (templateStringSet)
      templateStringField.add(StringValidator.maximumLength(32))  // just an example for the template! define as big as necessary 
      templateStringField.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    	  def onUpdate(target: AjaxRequestTarget) {
    	    target.add(mainPage.feedbackPanel)
    	    mainPage.buttonPanel.setBtnEnabled(true, target) // update was done now enabled the save button
    	  }

	      override def onError(target: AjaxRequestTarget, except: java.lang.RuntimeException) {
	        super.onError(target, except)
	        target.focusComponent(templateStringField)
	        target.add(mainPage.feedbackPanel)
//	        errMsg = if (templateStringField.getFeedbackMessage() == null) "" else templateStringField.getFeedbackMessage().getMessage().toString
	        errMsg = if (templateStringField.getFeedbackMessages() == null) "" else templateStringField.getFeedbackMessages().first().toString
	      }
      })

      var templateBooleanField = MSAjaxCheckBox("templateBooleanField", templateBooleanModel, ajaxCheckBoxFunct) (templateBooleanSet)
      var templateDateField = MSRichGenTextField("templateDateField", templateDateModel) (templateDateSet)
      templateDateField.add(StringValidator.maximumLength(32))  // just an example for the template! define as big as necessary 
      templateDateField.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    	  def onUpdate(target: AjaxRequestTarget) {
    	    target.add(mainPage.feedbackPanel)
    	    mainPage.buttonPanel.setBtnEnabled(true, target) // update was done now enabled the save button
    	  }

	      override def onError(target: AjaxRequestTarget, except: java.lang.RuntimeException) {
	        super.onError(target, except)
	        target.focusComponent(templateDateField)
	        target.add(mainPage.feedbackPanel)
//	        errMsg = if (templateDateField.getFeedbackMessage() == null) "" else templateDateField.getFeedbackMessage().getMessage().toString
	        errMsg = if (templateDateField.getFeedbackMessages() == null) "" else templateDateField.getFeedbackMessages().first().toString
	      }
      })

      
      
      wmc.add(templateIntField)      
      wmc.add(templateStringField)
      wmc.add(templateBooleanField)
      wmc.add(templateDateField)
      
      item add wmc
    } //end of populateItem
  } //end of Config List DataView object
   /*UFM-524 Usability - Ease up screen handling by saving number of lines user-screen individual*/
  val userPreferedRows=mainPage.rootSession.getUserPreferedRowsInDB(this.getClass.getSimpleName)
  if(userPreferedRows!=0)pageSize=userPreferedRows
  tableDataView.setItemsPerPage(pageSize)
  tableDataView
  //end of createDataView  
  mainwmc.add(tableDataView)

  mainwmc.add(new TableClickSelectionBehavior("#configTable")) //"$(this).find('input.inputdefault').select();"  
  mainwmc.add(new TableHighlightBehavior("#configTable"))

  // #######################################
  // Table Template END
  // #######################################


  // #######################################
  // Table Pager START
  // #######################################

    /** Adding the table pager */
  var tablePager = new MSPagingNavigatorWithSizeControl("pager", tableDataView, linkMap.values.toList, false,
    (c: AjaxLink[String] with java.io.Serializable) => c.getId(),
    (c: AjaxLink[String]) => c.isVisible,
    (c: AjaxLink[String], s: Boolean) =>{
     /* When the user changes his preferences in the column selector then capture his preferences and store in map.  
     To re render the screen with same columns when user launches the screen next time.  */
     mainPage.rootSession.captureAndSetUserPreferenceinMap(c,s,this)
      c.setVisible(s)
    },this.getClass.getSimpleName) {


    override protected def onAjaxEvent(target: AjaxRequestTarget): Unit = {
      super.onAjaxEvent(target)
      target add mainwmc

      // First record in the current page is treated as selected parent
      // this is necessary to jump to first Row after changing to a new page
      target.appendJavaScript("$('input[tabindex=1]').select();")
    } //end of onAjaxEvent 
  };
  mainwmc.add(tablePager)
    
  // #######################################
  // Table Pager END
  // #######################################

  
  /**
   * For any initialization operations.
   */
  def doInitialize = {
    try {
      if (_masterList.size > 0) {
        selectedTableEntity = _masterList.head
        currTableIndex = _masterList.indexOf(selectedTableEntity)
      } //end of size check.

    } catch {
      case e: Exception => log.error("Job Status list initialization failed:" ,e)
    }
  } //end of doInitialize

  override def onConfigure() = {
    super.onConfigure()
  }

}