package net.metrosystems.ufm.jobcontrol.comp 

import java.lang.Override
import java.util.Date
import scala.collection.JavaConversions.{bufferAsJavaList, seqAsJavaList}
import scala.collection.mutable.{HashMap, ListBuffer, ListMap, LinkedHashMap}
import net.metrosystems.base.web.component.wmc.RowWMC
import net.metrosystems.ufm.jobcontrol.JobControlScreen
import org.apache.wicket.markup.html.panel.Panel
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.markup.html.WebMarkupContainer
import scala.collection.mutable.ListMap
import org.apache.wicket.ajax.markup.html.AjaxLink
import net.metrosystems.base.web.component.link.MSIndicatingAjaxLink
import org.apache.wicket.ajax.AjaxRequestTarget
import net.metrosystems.ufm.jobcontrol.entity.JobConfigEntity
import scala.collection.mutable.ListBuffer
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.behavior.TableClickSelectionBehavior
import net.metrosystems.base.web.behavior.TableHighlightBehavior
import net.metrosystems.base.web.component.MSPagingNavigatorWithSizeControl
import net.metrosystems.base.web.model.VarModel
import org.apache.wicket.markup.repeater.data.DataView
import org.apache.wicket.markup.repeater.Item
import org.apache.wicket.markup.repeater.data.ListDataProvider
import net.metrosystems.base.web.behavior.setTabFocusOnLoad
import net.metrosystems.base.web.component.util.MSCompSettings
import net.metrosystems.base.web.component.label.MSLabel
import net.metrosystems.base.web.component.checkbox.MSAjaxCheckBox
import net.metrosystems.base.web.component.link.MSAjaxLink
import net.metrosystems.base.web.component.textfield.MSRichGenTextField
import org.apache.wicket.ajax.form.AjaxFormComponentUpdatingBehavior
import org.apache.wicket.ajax.AjaxEventBehavior
import net.metrosystems.base.web.component.MSModalWindow
import org.apache.wicket.validation.validator.StringValidator
import net.metrosystems.base.web.component.util.MSAjaxSettings
import net.metrosystems.base.web.behavior.ConfirmationListener


class JobConfigPanel (id: String, var masterList: List[JobConfigEntity], mainPage: JobControlScreen) extends Panel(id) {

  /* To capture the page number of Article list data view pager */
  var currJobConfigListPage = 1
  /* Size of the page in page navigator for article list data view */
  var pageSize = 20
  /* This attribute holds the currently selected article for which the DC information is shown
     By making it an attribute, it is possible to access it also in the DC or Store Panel */
  var selectedJobConfig: JobConfigEntity = null


  val _mainPage = mainPage
  var selJobConfig: JobConfigEntity = _

  val _masterList: ListBuffer[JobConfigEntity] = new ListBuffer()
  //if(masterList.size > 4) _masterList.++=:(masterList.slice(0, 4)) else //only for testing
  /* Sort the master list articles in ascending order */
  _masterList.++=:(masterList.sortWith((a, b) => (a.reportName < b.reportName)))

  /* Variables which will be used in Job Status panel functionality like, 
   * next and previous store view navigation*/
  var currJobConfigIndex = -1
  var currJobConfigOnPaginatorIndex = 1

  // attribute for holding error messages 
  var errMsg = ""
    
  // creating the form
  val jobConfigForm = new Form("jobConfigForm")
  this add (jobConfigForm)
  jobConfigForm.setOutputMarkupId(true)
  
  // creating main WebMarkupContainer for the table
  val mainwmc = new WebMarkupContainer("mainwmc")
  mainwmc.setOutputMarkupId(true)
  jobConfigForm.add(mainwmc)
  
  // Modal Dialog for new Job Configuration
  val modal: MSModalWindow = new MSModalWindow("modal")
  jobConfigForm.add(modal)
  
  
  /* Create Header List
   The Header is created by adding AJAX Links to a WebMarkupContainer
   Additionally we add the IDs of the Links to a ListMap
   This ListMap is later used during the population of the data to decide if the column shall be visible or not
   If the Header column is visible then the data column shall also be visible 
   and the other way round. */

  var linkMap = LinkedHashMap[String, AjaxLink[String] with java.io.Serializable]();
  mainwmc add createIndicatingAjaxLink("jobConfigPanel_configTableHeader_reportnameLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("jobConfigPanel_configTableHeader_runtimeLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("jobConfigPanel_configTableHeader_mondayLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("jobConfigPanel_configTableHeader_tuesdayLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("jobConfigPanel_configTableHeader_wednesdayLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("jobConfigPanel_configTableHeader_thursdayLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("jobConfigPanel_configTableHeader_fridayLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("jobConfigPanel_configTableHeader_saturdayLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("jobConfigPanel_configTableHeader_sundayLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("jobConfigPanel_configTableHeader_emailToLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("jobConfigPanel_configTableHeader_emailCCLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("jobConfigPanel_configTableHeader_dataAsAttachmentLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("jobConfigPanel_configTableHeader_filenameLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("jobConfigPanel_configTableHeader_deleteJobLnk", linkMap)
	     
  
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

        /* prepend the newly added articles to the existing master list */
        /* _masterList.filter(_.getChangeType == StateChangeType.ADD).toList.foreach(ele => 
      	                    	           if(!masterList.contains(ele)) masterList = masterList.:::(List(ele))) */
        /* Sorting shall be done for any of the other columns 
           First clear the current list */
        /* _masterList.clear(); */
 
        var sortingAlg = this.getId() match {
          case ("jobConfigPanel_configTableHeader_reportnameLnk") if ascendingSort => (a1: JobConfigEntity, a2: JobConfigEntity) => if (a1.reportName < a2.reportName) true else false
          case ("jobConfigPanel_configTableHeader_reportnameLnk") => (a1: JobConfigEntity, a2: JobConfigEntity) => if (a1.reportName > a2.reportName) true else false
          case ("jobConfigPanel_configTableHeader_runtimeLnk") if ascendingSort => (a1: JobConfigEntity, a2: JobConfigEntity) => if (a1.runtime < a2.runtime) true else false
          case ("jobConfigPanel_configTableHeader_runtimeLnk") => (a1: JobConfigEntity, a2: JobConfigEntity) => if (a1.runtime > a2.runtime) true else false
          case ("jobConfigPanel_configTableHeader_mondayLnk") if ascendingSort => (a1: JobConfigEntity, a2: JobConfigEntity) => if (a1.monday < a2.monday) true else false
          case ("jobConfigPanel_configTableHeader_mondayLnk") => (a1: JobConfigEntity, a2: JobConfigEntity) => if (a1.monday > a2.monday) true else false
          case ("jobConfigPanel_configTableHeader_tuesdayLnk") if ascendingSort => (a1: JobConfigEntity, a2: JobConfigEntity) => if (a1.tuesday < a2.tuesday) true else false
          case ("jobConfigPanel_configTableHeader_tuesdayLnk") => (a1: JobConfigEntity, a2: JobConfigEntity) => if (a1.tuesday > a2.tuesday) true else false
          case ("jobConfigPanel_configTableHeader_wednesdayLnk") if ascendingSort => (a1: JobConfigEntity, a2: JobConfigEntity) => if (a1.wednesday < a2.wednesday) true else false
          case ("jobConfigPanel_configTableHeader_wednesdayLnk") => (a1: JobConfigEntity, a2: JobConfigEntity) => if (a1.wednesday > a2.wednesday) true else false
          case ("jobConfigPanel_configTableHeader_thursdayLnk") if ascendingSort => (a1: JobConfigEntity, a2: JobConfigEntity) => if (a1.thursday < a2.thursday) true else false
          case ("jobConfigPanel_configTableHeader_thursdayLnk") => (a1: JobConfigEntity, a2: JobConfigEntity) => if (a1.thursday > a2.thursday) true else false
          case ("jobConfigPanel_configTableHeader_fridayLnk") if ascendingSort => (a1: JobConfigEntity, a2: JobConfigEntity) => if (a1.friday < a2.friday) true else false
          case ("jobConfigPanel_configTableHeader_fridayLnk") => (a1: JobConfigEntity, a2: JobConfigEntity) => if (a1.friday > a2.friday) true else false
          case ("jobConfigPanel_configTableHeader_saturdayLnk") if ascendingSort => (a1: JobConfigEntity, a2: JobConfigEntity) => if (a1.saturday < a2.saturday) true else false
          case ("jobConfigPanel_configTableHeader_saturdayLnk") => (a1: JobConfigEntity, a2: JobConfigEntity) => if (a1.saturday > a2.saturday) true else false
          case ("jobConfigPanel_configTableHeader_sundayLnk") if ascendingSort => (a1: JobConfigEntity, a2: JobConfigEntity) => if (a1.sunday < a2.sunday) true else false
          case ("jobConfigPanel_configTableHeader_sundayLnk") => (a1: JobConfigEntity, a2: JobConfigEntity) => if (a1.sunday > a2.sunday) true else false
          case ("jobConfigPanel_configTableHeader_emailToLnk") if ascendingSort => (a1: JobConfigEntity, a2: JobConfigEntity) => if (a1.emailTo < a2.emailTo) true else false
          case ("jobConfigPanel_configTableHeader_emailToLnk") => (a1: JobConfigEntity, a2: JobConfigEntity) => if (a1.emailTo > a2.emailTo) true else false
          case ("jobConfigPanel_configTableHeader_emailCCLnk") if ascendingSort => (a1: JobConfigEntity, a2: JobConfigEntity) => if (a1.emailCC < a2.emailCC) true else false
          case ("jobConfigPanel_configTableHeader_emailCCLnk") => (a1: JobConfigEntity, a2: JobConfigEntity) => if (a1.emailCC > a2.emailCC) true else false
          case ("jobConfigPanel_configTableHeader_dataAsAttachmentLnk") if ascendingSort => (a1: JobConfigEntity, a2: JobConfigEntity) => if (a1.dataAsAttachment < a2.dataAsAttachment) true else false
          case ("jobConfigPanel_configTableHeader_dataAsAttachmentLnk") => (a1: JobConfigEntity, a2: JobConfigEntity) => if (a1.dataAsAttachment > a2.dataAsAttachment) true else false
          case ("jobConfigPanel_configTableHeader_filenameLnk") if ascendingSort => (a1: JobConfigEntity, a2: JobConfigEntity) => if (a1.filename < a2.filename) true else false
          case ("jobConfigPanel_configTableHeader_filenameLnk") => (a1: JobConfigEntity, a2: JobConfigEntity) => if (a1.filename > a2.filename) true else false
          case _ => (a1: JobConfigEntity, a2: JobConfigEntity) => true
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
  
 
    /* To create the Job Config list data view */
  var ldv = new ListDataProvider[JobConfigEntity](_masterList)


  var jobConfigDataView = new DataView[JobConfigEntity]("jobConfigList", ldv) {
    val serialVersionUID = 1L
    add(new setTabFocusOnLoad())

    @Override
    def populateItem(item: Item[JobConfigEntity]) {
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
        val absoluteIndex = _masterList.indexOf(selectedJobConfig)
        val relIndex = absoluteIndex % (getItemsPerPage()) 
        relIndex.toInt
      })
//      val wmc = new RowWMC("wmc", item, (target: AjaxRequestTarget, item: Item[JobConfigEntity]) => {}, () => {
//        val absoluteIndex = _masterList.indexOf(selectedJobConfig)
//        val relIndex = absoluteIndex % (getItemsPerPage()) 
//        relIndex.toInt
//      })
      wmc.setOutputMarkupId(true)
      item add wmc
      
      item.add(new AjaxEventBehavior("onclick") {
        @Override
        def onEvent(target : AjaxRequestTarget) = {
        	mainPage.jobParamPanel.refreshParamView(item.getModelObject().asInstanceOf[JobConfigEntity].paramList, target)
//        	target.add(mainPage.jobBlock)
//        	target.add(mainPage.jobParamPanel)
//        	target.add(mainPage.jobConfigPanel)
        }
      })

      val jobConfigEntity = item.getModelObject()
      /* Creating columns for the master record in the article table. 
	         dummy columns are necessary, as some columns will have no values in the master record, 
	         but it is needed to be able to hide and show the columns. */

      val ajaxCheckBoxFunct = (target: AjaxRequestTarget) => {
    	  mainPage.buttonPanel.setBtnEnabled(true, target)
      }

      //***************************************
      // creating columns START
      //***************************************
      
      // creating models 
      val reportnameModel = VarModel(jobConfigEntity.reportName)
      val runtimeModel = VarModel(jobConfigEntity.runtime, jobConfigEntity.runtime_=)
      val mondayModel = VarModel(jobConfigEntity.monday, jobConfigEntity.monday_=)
      val tuesdayModel = VarModel(jobConfigEntity.tuesday, jobConfigEntity.tuesday_=)
      val wednesdayModel = VarModel(jobConfigEntity.wednesday, jobConfigEntity.wednesday_=)
      val thursdayModel = VarModel(jobConfigEntity.thursday, jobConfigEntity.thursday_=)
      val fridayModel = VarModel(jobConfigEntity.friday, jobConfigEntity.friday_=)
      val saturdayModel = VarModel(jobConfigEntity.saturday, jobConfigEntity.saturday_=)
      val sundayModel = VarModel(jobConfigEntity.sunday, jobConfigEntity.sunday_=)
      val emailToModel = VarModel(jobConfigEntity.emailTo, jobConfigEntity.emailTo_=)
      val emailCCModel = VarModel(jobConfigEntity.emailCC, jobConfigEntity.emailCC_=)
      val dataAsAttachmentModel = VarModel(jobConfigEntity.dataAsAttachment, jobConfigEntity.dataAsAttachment_=)
      val filenameModel = VarModel(jobConfigEntity.filename, jobConfigEntity.filename_=)
      
      //creating component settings
      val reportnameSet = MSCompSettings(()=>linkMap.get("jobConfigPanel_configTableHeader_reportnameLnk").get.isVisible)
      val runtimeSet = MSCompSettings(()=>linkMap.get("jobConfigPanel_configTableHeader_runtimeLnk").get.isVisible)
      val mondaySet = MSCompSettings(()=>linkMap.get("jobConfigPanel_configTableHeader_mondayLnk").get.isVisible)
      val tuesdaySet = MSCompSettings(()=>linkMap.get("jobConfigPanel_configTableHeader_tuesdayLnk").get.isVisible)
      val wednesdaySet = MSCompSettings(()=>linkMap.get("jobConfigPanel_configTableHeader_wednesdayLnk").get.isVisible)
      val thursdaySet = MSCompSettings(()=>linkMap.get("jobConfigPanel_configTableHeader_thursdayLnk").get.isVisible)
      val fridaySet = MSCompSettings(()=>linkMap.get("jobConfigPanel_configTableHeader_fridayLnk").get.isVisible)
      val saturdaySet = MSCompSettings(()=>linkMap.get("jobConfigPanel_configTableHeader_saturdayLnk").get.isVisible)
      val sundaySet = MSCompSettings(()=>linkMap.get("jobConfigPanel_configTableHeader_sundayLnk").get.isVisible)
      val emailToSet = MSCompSettings(()=>linkMap.get("jobConfigPanel_configTableHeader_emailToLnk").get.isVisible)
      val emailCCSet = MSCompSettings(()=>linkMap.get("jobConfigPanel_configTableHeader_emailCCLnk").get.isVisible)
      val dataAsAttachmentSet = MSCompSettings(()=>linkMap.get("jobConfigPanel_configTableHeader_dataAsAttachmentLnk").get.isVisible)
      val filenameSet = MSCompSettings(()=>linkMap.get("jobConfigPanel_configTableHeader_filenameLnk").get.isVisible)      
      
      var reportnameField = MSLabel("reportname",reportnameModel ) (reportnameSet) 
      var runtimeField = MSRichGenTextField("runtime", runtimeModel) (runtimeSet)
      runtimeField.add(StringValidator.maximumLength(32))
      runtimeField.add(new RuntimeValidator)
      runtimeField.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    	  def onUpdate(target: AjaxRequestTarget) {
    	    target.add(mainPage.feedbackPanel)
    	    mainPage.buttonPanel.setBtnEnabled(true, target)
    	  }

	      override def onError(target: AjaxRequestTarget, except: java.lang.RuntimeException) {
	        super.onError(target, except)
	        target.focusComponent(runtimeField)
	        target.add(mainPage.feedbackPanel)
	        errMsg = if (runtimeField.getFeedbackMessages() == null) "" else runtimeField.getFeedbackMessages().first().toString
	      }
      })

      var mondayField = MSAjaxCheckBox("monday", mondayModel, ajaxCheckBoxFunct) (mondaySet)
      var tuesdayField = MSAjaxCheckBox("tuesday", tuesdayModel, ajaxCheckBoxFunct) (tuesdaySet)
      var wednesdayField = MSAjaxCheckBox("wednesday", wednesdayModel, ajaxCheckBoxFunct) (wednesdaySet)
      var thursdayField = MSAjaxCheckBox("thursday", thursdayModel, ajaxCheckBoxFunct) (thursdaySet)
      var fridayField = MSAjaxCheckBox("friday", fridayModel, ajaxCheckBoxFunct) (fridaySet)
      var saturdayField = MSAjaxCheckBox("saturday", saturdayModel, ajaxCheckBoxFunct) (saturdaySet)
      var sundayField = MSAjaxCheckBox("sunday", sundayModel, ajaxCheckBoxFunct) (sundaySet)
      var emailToField = MSRichGenTextField("emailTo", emailToModel) (emailToSet)
      emailToField.add(StringValidator.maximumLength(256))
      emailToField.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    	  def onUpdate(target: AjaxRequestTarget) {
    	    target.add(mainPage.feedbackPanel)
    	    mainPage.buttonPanel.setBtnEnabled(true, target)
    	  }

	      override def onError(target: AjaxRequestTarget, except: java.lang.RuntimeException) {
	        super.onError(target, except)
	        target.focusComponent(emailToField)
	        target.add(mainPage.feedbackPanel)
	        errMsg = if (emailToField.getFeedbackMessages() == null) "" else emailToField.getFeedbackMessages().first().toString
	      }
      })
      
      var emailCCField = MSRichGenTextField("emailCC", emailCCModel) (emailCCSet)
      emailCCField.add(StringValidator.maximumLength(256))
      emailCCField.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    	  def onUpdate(target: AjaxRequestTarget) {
    	    target.add(mainPage.feedbackPanel)
    	    mainPage.buttonPanel.setBtnEnabled(true, target)
    	  }

	      override def onError(target: AjaxRequestTarget, except: java.lang.RuntimeException) {
	        super.onError(target, except)
	        target.focusComponent(emailCCField)
  	        target.add(mainPage.feedbackPanel)
	        errMsg = if (emailCCField.getFeedbackMessages() == null) "" else emailCCField.getFeedbackMessages().first().toString
	      }
      })
      
      var dataAsAttachmentField = MSAjaxCheckBox("dataAsAttachment", dataAsAttachmentModel, ajaxCheckBoxFunct) (dataAsAttachmentSet)
      var filenameField = MSRichGenTextField("filename", filenameModel) (filenameSet)
      filenameField.add(StringValidator.maximumLength(64))
      filenameField.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    	  def onUpdate(target: AjaxRequestTarget) {
    	    target.add(mainPage.feedbackPanel)
    	    mainPage.buttonPanel.setBtnEnabled(true, target)
    	  }

	      override def onError(target: AjaxRequestTarget, except: java.lang.RuntimeException) {
	        super.onError(target, except)
	        target.focusComponent(filenameField)
	        target.add(mainPage.feedbackPanel)
	        errMsg = if (filenameField.getFeedbackMessages() == null) "" else filenameField.getFeedbackMessages().first().toString
	      }
      })
      
      
      wmc.add(reportnameField)      
      wmc.add(runtimeField)
      wmc.add(mondayField)
      wmc.add(tuesdayField)
      wmc.add(wednesdayField)
      wmc.add(thursdayField)
      wmc.add(fridayField)
      wmc.add(saturdayField)
      wmc.add(sundayField)
      wmc.add(emailToField)
      wmc.add(emailCCField)
      wmc.add(dataAsAttachmentField)
      wmc.add(filenameField)
      wmc.add(renderJobControlConfigDeleteImage("deletejob", item))      
      
//      wmc.add(new AjaxEventBehavior("onclick") {
//        @Override
//        def onEvent(target : AjaxRequestTarget) = {
//        	mainPage.jobParamPanel.refreshParamView(item.getModelObject().asInstanceOf[JobConfigEntity].paramList)
//        	target.add(mainPage.jobBlock)
////        	target.add(mainPage.jobParamPanel)
////        	target.add(mainPage.jobConfigPanel)
//        }
//      });
//      item add wmc // is added in the beginning already!
    } //end of populateItem
  } //end of Config List DataView object
	/*UFM-524 Usability - Ease up screen handling by saving number of lines user-screen individual*/
  val userPreferedRows=mainPage.rootSession.getUserPreferedRowsInDB(this.getClass.getSimpleName)
  if(userPreferedRows!=0)pageSize=userPreferedRows
  jobConfigDataView.setItemsPerPage(pageSize)
  jobConfigDataView
  //end of createDataView  
  mainwmc.add(jobConfigDataView)

  mainwmc.add(new TableClickSelectionBehavior("#configTable")) //"$(this).find('input.inputdefault').select();"  
  mainwmc.add(new TableHighlightBehavior("#configTable"))
  
  
    var addNewGroup: Boolean = false
  /**
   * Open the model dialog to create a new OSMGroup
   */
//#W6S    
//  var addJobConfig = new MSAjaxLink("addJobConfig") {
//    private val serialVersionUID: Long = 1L
//    def onClick(target: AjaxRequestTarget) = {
//      /* To open a model dialog */
//      try {
//        mainPage.removeMsg(target)
//        val jobConfigGlue = mainPage.jobConfigGlue
//
//        // create new empty JobConfigEntity
//        val emptyJobConfig = jobConfigGlue.getEmptyJobConfigEntity()
//        
//        
////        var selectedRow = OSGroupDefEntity(None, None, "", "", null, null, storesList)
////        selectedRow.setChangeType(StateChangeType.ADD)
////
//        val modalpanel = new CreateJobConfigPanel(modal.getContentId, modal, JobConfigPanel.this, emptyJobConfig)
//        modal.setContent(modalpanel)
//        modal.setTitle(mainPage.getKeyVal("createJobConfigPanel_title"))
//
//        target.focusComponent(modalpanel.runtimeField)
//
//        /* To avoid the Warning "Do you want to navigate away from this page */
//        target.appendJavaScript("Wicket.Window.unloadConfirmation = false;");
//        modal.show(target)
//      } catch {
//        case e: Throwable => log.error("" ,e)
//      }
//    } //end of onSubmit
//    def onError(target: AjaxRequestTarget) = {}
//  };
//
//  mainwmc.add(addJobConfig)
  val addJobConfigOnClick = (target: AjaxRequestTarget) => {
      /* To open a model dialog */
      try {
        mainPage.removeMsg(target)
        val jobConfigGlue = mainPage.jobConfigGlue

        // create new empty JobConfigEntity
        val emptyJobConfig = jobConfigGlue.getEmptyJobConfigEntity()
        
//        var selectedRow = OSGroupDefEntity(None, None, "", "", null, null, storesList)
//        selectedRow.setChangeType(StateChangeType.ADD)
//
        val modalpanel = new CreateJobConfigPanel(modal.getContentId, modal, JobConfigPanel.this,mainPage, emptyJobConfig)
        modal.setContent(modalpanel)
        modal.setTitle(mainPage.getKeyVal("createJobConfigPanel_title"))
        target.focusComponent(modalpanel.runtimeField)

        /* To avoid the Warning "Do you want to navigate away from this page */
        target.appendJavaScript("Wicket.Window.unloadConfirmation = false;");
        modal.show(target)
      } catch {
        case e: Throwable => log.error("" ,e)
      }
    }
  var addJobConfig = MSAjaxLink("addJobConfig", addJobConfigOnClick, mainwmc) 
//#W6E  

  /** Adding the Job Status list pager */
  var jobStatusPager = new MSPagingNavigatorWithSizeControl("pager", jobConfigDataView, linkMap.values.toList, false,
    (c: AjaxLink[String] with java.io.Serializable) => c.getId(),
    (c: AjaxLink[String]) => c.isVisible,
    (c: AjaxLink[String], s: Boolean) =>{
    /*  When the user changes his preferences in the column selector then capture his preferences and store in map.  
     To re render the screen with same columns when user launches the screen next time.  */
     mainPage.rootSession.captureAndSetUserPreferenceinMap(c,s,this)
     c.setVisible(s)
    },this.getClass.getSimpleName) {

    override protected def onAjaxEvent(target: AjaxRequestTarget): Unit = {
      super.onAjaxEvent(target)
      /* Set the proper parent once the page is changed.*/
      //      setProperParent(true, target)
//      <!-- MBO201204-->
      //doInitialize
      //      mainwmc.add(artListDataView)
      target add mainwmc

      // First record in the current page is treated as selected parent
      // this is necessary to jump to first Row after changing to a new page
      target.appendJavaScript("$('input[tabindex=1]').select();")
    } //end of onAjaxEvent 
  };
  mainwmc.add(jobStatusPager)
    
  
    /**
   * For any initialization operations.
   */
  def doInitialize = {
    try {
      if (_masterList.size > 0) {
        selectedJobConfig = _masterList.head
        currJobConfigIndex = _masterList.indexOf(selectedJobConfig)
      } //end of size check.

    } catch {
      case e: Exception => log.error("Job Status list initialization failed:" ,e)
    }
  } //end of doInitialize

    /**
   * To add the button (Delete Job) to the DataView component column.
   */
//#W6S  
//  def renderJobControlConfigDeleteImage(markupid: String, item: Item[JobConfigEntity]): MSAjaxLink[Nothing] = {
//    val ajButton = new MSAjaxLink(markupid) {
//      def onClick(target: AjaxRequestTarget): Unit = {
//        mainPage.jobConfigGlue.deleteJob(item.getModelObject().asInstanceOf[JobConfigEntity])
//        //this refresh click handles also the adding of the form to the target and therefore also the rerendering
//        mainPage.onRefreshClick(target)  
//        // First record in the current page is treated as selected parent
//        // this is necessary to jump to first Row after changing to a new page
//        target.appendJavaScript("$('input[tabindex=1]').select();")
//      }//end of onClick
//      def onError(target: AjaxRequestTarget) = {}
//      
//      override protected def onConfigure() = {
//        super.onConfigure()
//        setEnabled(true)
//      }
//
//      /* To get the confirmation dialog before executing the job */
//      override def getAjaxCallDecorator(): IAjaxCallDecorator = {
//        return new AjaxPreprocessingCallDecorator(super.getAjaxCallDecorator()) {
//          override def preDecorateScript(script: CharSequence): CharSequence = {
//            var conMsg = mainPage.getKeyVal("jobConfigPanel_configTableHeader_jobDeleteConfirmation")
//            return "if(!confirm('" + conMsg + "')) return false;" + script;
//          }
//        };
//      } //end of getAjaxCallDecorator  		
//    };
//    
//    ajButton
//  }//end of renderImage 
  def renderJobControlConfigDeleteImage(markupid: String, item: Item[JobConfigEntity]): MSAjaxLink[_] = {
    val ajButtonOnClick = (target: AjaxRequestTarget) => {
        mainPage.jobConfigGlue.deleteJob(item.getModelObject().asInstanceOf[JobConfigEntity])
        //this refresh click handles also the adding of the form to the target and therefore also the rerendering
        mainPage.onRefreshClick(target)  
        // First record in the current page is treated as selected parent
        // this is necessary to jump to first Row after changing to a new page
        target.appendJavaScript("$('input[tabindex=1]').select();")
      }
    val ajButton = MSAjaxLink(markupid, ajButtonOnClick)(  
        MSAjaxSettings(ConfirmationListener(mainPage, "jobConfigPanel_configTableHeader_jobDeleteConfirmation"), 
            MSCompSettings(() => true, () => true)))
    ajButton
  }//end of renderImage 
//#W6E  
  // get a list of all JobConfigEntities which have been changed
  def getAllChangedEntities(): List[JobConfigEntity] = {
    _masterList.toList.filter( (a)=> a.hasStateChanged() || a.paramList.exists(p => p.hasStateChanged()))
  }
  
  // 
  override def onConfigure() = {
    super.onConfigure()
    setVisible(mainPage.getShowJobConfigView())
  }
 
  def refreshConfigView(newMasterList: List[JobConfigEntity]) = {
    _masterList.clear()
    _masterList ++= newMasterList
    mainPage.jobParamPanel.refreshParamView(if ((_masterList != null) && !(_masterList.isEmpty)) {_masterList.head.paramList} else null, null)
  }

  
  
}