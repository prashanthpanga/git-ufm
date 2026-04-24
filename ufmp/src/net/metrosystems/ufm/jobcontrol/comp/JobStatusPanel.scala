package net.metrosystems.ufm.jobcontrol.comp
 

import java.lang.Override
import java.util.Date
import scala.annotation.serializable
import scala.collection.JavaConversions.{bufferAsJavaList, seqAsJavaList}
import scala.collection.mutable.{HashMap, ListBuffer, ListMap, LinkedHashMap}
import scala.math.BigDecimal.javaBigDecimal2bigDecimal
import net.metrosystems.base.util.UFMLogger.log
import org.apache.wicket.markup.html.panel.Panel
import net.metrosystems.ufm.jobcontrol.JobControlScreen
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.ajax.markup.html.AjaxLink
import net.metrosystems.base.web.component.link.MSIndicatingAjaxLink
import org.apache.wicket.ajax.AjaxRequestTarget
import net.metrosystems.ufm.jobcontrol.entity.JobStatusEntity
import org.apache.wicket.markup.repeater.data.ListDataProvider
import net.metrosystems.base.web.component.wmc.RowWMC
import net.metrosystems.base.web.behavior.setTabFocusOnLoad
import org.apache.wicket.markup.repeater.data.DataView
import org.apache.wicket.markup.repeater.Item
import net.metrosystems.base.web.component.label.MSLabel
import net.metrosystems.base.web.model.VarModel
import net.metrosystems.base.web.behavior.TableClickSelectionBehavior
import net.metrosystems.base.web.behavior.TableHighlightBehavior
import net.metrosystems.base.web.component.MSPagingNavigatorWithSizeControl
import net.metrosystems.base.web.component.textfield.MSRichGenTextField
import org.apache.wicket.validation.validator.StringValidator
import org.apache.wicket.extensions.ajax.markup.html.modal.ModalWindow
import net.metrosystems.base.web.component.util.MSCompSettings
import net.metrosystems.base.web.component.checkbox.MSAjaxCheckBox
import net.metrosystems.base.web.component.textfield.MSRichDateTextField
import net.metrosystems.base.util.DateUtil
import net.metrosystems.base.web.component.link.MSAjaxLink
import net.metrosystems.ufm.common.user.UserRole
import scala.concurrent._
import ExecutionContext.Implicits.global
import net.metrosystems.base.web.component.util.MSAjaxSettings
import net.metrosystems.base.web.behavior.ConfirmationListener




class JobStatusPanel (id: String, var masterList: List[JobStatusEntity] ,mainPage: JobControlScreen) extends Panel(id) {

  /* To capture the page number of Article list data view pager */
  var currJobStatusListPage = 1
  /* Size of the page in page navigator for article list data view */
  var pageSize = 20
  /* This attribute holds the currently selected article for which the DC information is shown
     By making it an attribute, it is possible to access it also in the DC or Store Panel */
  var selectedJobStatus: JobStatusEntity = null

  var selJobStatus: JobStatusEntity = _

  val _masterList: ListBuffer[JobStatusEntity] = new ListBuffer()
  //if(masterList.size > 4) _masterList.++=:(masterList.slice(0, 4)) else //only for testing
  /* Sort the master list articles in ascending order */
  _masterList.++=:(masterList.sortWith((a, b) => (a._reportName < b._reportName)))

  /* Variables which will be used in Job Status panel functionality like, 
   * next and previous store view navigation*/
  var currJobStatusIndex = -1
  var currJobStatusOnPaginatorIndex = 1

  
  
  // creating the form
  val jobStatusForm = new Form("jobStatusForm")
  this add (jobStatusForm)
  jobStatusForm.setOutputMarkupId(true)
  
  // creating main WebMarkupContainer for the table
  val mainwmc = new WebMarkupContainer("mainwmc")
  mainwmc.setOutputMarkupId(true)
  jobStatusForm.add(mainwmc)

  
    /* Create Header List
   The Header is created by adding AJAX Links to a WebMarkupContainer
   Additionally we add the IDs of the Links to a ListMap
   This ListMap is later used during the population of the data to decide if the column shall be visible or not
   If the Header column is visible then the data column shall also be visible 
   and the other way round. */

  var linkMap = LinkedHashMap[String, AjaxLink[String] with java.io.Serializable]();
  mainwmc add createIndicatingAjaxLink("jobStatusPanel_statusTableHeader_reportnameLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("jobStatusPanel_statusTableHeader_runtimeLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("jobStatusPanel_statusTableHeader_mondayLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("jobStatusPanel_statusTableHeader_tuesdayLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("jobStatusPanel_statusTableHeader_wednesdayLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("jobStatusPanel_statusTableHeader_thursdayLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("jobStatusPanel_statusTableHeader_fridayLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("jobStatusPanel_statusTableHeader_saturdayLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("jobStatusPanel_statusTableHeader_sundayLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("jobStatusPanel_statusTableHeader_nextrunLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("jobStatusPanel_statusTableHeader_lastrunLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("jobStatusPanel_statusTableHeader_failuresLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("jobStatusPanel_statusTableHeader_failuretextLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("jobStatusPanel_statusTableHeader_execjobLnk", linkMap)
	     
  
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
          case ("jobStatusPanel_statusTableHeader_reportnameLnk") if ascendingSort => (a1: JobStatusEntity, a2: JobStatusEntity) => if (a1.reportName < a2.reportName) true else false
          case ("jobStatusPanel_statusTableHeader_reportnameLnk") => (a1: JobStatusEntity, a2: JobStatusEntity) => if (a1.reportName > a2.reportName) true else false
          case ("jobStatusPanel_statusTableHeader_runtimeLnk") if ascendingSort => (a1: JobStatusEntity, a2: JobStatusEntity) => if (a1.runtime < a2.runtime) true else false
          case ("jobStatusPanel_statusTableHeader_runtimeLnk") => (a1: JobStatusEntity, a2: JobStatusEntity) => if (a1.runtime > a2.runtime) true else false
          case ("jobStatusPanel_statusTableHeader_mondayLnk") if ascendingSort => (a1: JobStatusEntity, a2: JobStatusEntity) => if (a1.monday < a2.monday) true else false
          case ("jobStatusPanel_statusTableHeader_mondayLnk") => (a1: JobStatusEntity, a2: JobStatusEntity) => if (a1.monday > a2.monday) true else false
          case ("jobStatusPanel_statusTableHeader_tuesdayLnk") if ascendingSort => (a1: JobStatusEntity, a2: JobStatusEntity) => if (a1.tuesday < a2.tuesday) true else false
          case ("jobStatusPanel_statusTableHeader_tuesdayLnk") => (a1: JobStatusEntity, a2: JobStatusEntity) => if (a1.tuesday > a2.tuesday) true else false
          case ("jobStatusPanel_statusTableHeader_wednesdayLnk") if ascendingSort => (a1: JobStatusEntity, a2: JobStatusEntity) => if (a1.wednesday < a2.wednesday) true else false
          case ("jobStatusPanel_statusTableHeader_wednesdayLnk") => (a1: JobStatusEntity, a2: JobStatusEntity) => if (a1.wednesday > a2.wednesday) true else false
          case ("jobStatusPanel_statusTableHeader_thursdayLnk") if ascendingSort => (a1: JobStatusEntity, a2: JobStatusEntity) => if (a1.thursday < a2.thursday) true else false
          case ("jobStatusPanel_statusTableHeader_thursdayLnk") => (a1: JobStatusEntity, a2: JobStatusEntity) => if (a1.thursday > a2.thursday) true else false
          case ("jobStatusPanel_statusTableHeader_fridayLnk") if ascendingSort => (a1: JobStatusEntity, a2: JobStatusEntity) => if (a1.friday < a2.friday) true else false
          case ("jobStatusPanel_statusTableHeader_fridayLnk") => (a1: JobStatusEntity, a2: JobStatusEntity) => if (a1.friday > a2.friday) true else false
          case ("jobStatusPanel_statusTableHeader_saturdayLnk") if ascendingSort => (a1: JobStatusEntity, a2: JobStatusEntity) => if (a1.saturday < a2.saturday) true else false
          case ("jobStatusPanel_statusTableHeader_saturdayLnk") => (a1: JobStatusEntity, a2: JobStatusEntity) => if (a1.saturday > a2.saturday) true else false
          case ("jobStatusPanel_statusTableHeader_sundayLnk") if ascendingSort => (a1: JobStatusEntity, a2: JobStatusEntity) => if (a1.sunday < a2.sunday) true else false
          case ("jobStatusPanel_statusTableHeader_sundayLnk") => (a1: JobStatusEntity, a2: JobStatusEntity) => if (a1.sunday > a2.sunday) true else false
          case ("jobStatusPanel_statusTableHeader_nextrunLnk") if ascendingSort => (a1: JobStatusEntity, a2: JobStatusEntity) => a1.nextRun.after(a2.nextRun)
          case ("jobStatusPanel_statusTableHeader_nextrunLnk") => (a1: JobStatusEntity, a2: JobStatusEntity) => a2.nextRun.after(a1.nextRun)
          case ("jobStatusPanel_statusTableHeader_lastrunLnk") if ascendingSort => (a1: JobStatusEntity, a2: JobStatusEntity) => if (a1.lastRun == null || a2.lastRun == null) true else a1.lastRun.after(a2.lastRun)
          case ("jobStatusPanel_statusTableHeader_lastrunLnk") => (a1: JobStatusEntity, a2: JobStatusEntity) => if (a1.lastRun == null || a2.lastRun == null) false else a2.lastRun.after(a1.lastRun)
          case ("jobStatusPanel_statusTableHeader_failuresLnk") if ascendingSort => (a1: JobStatusEntity, a2: JobStatusEntity) => if (a1.failures < a2.failures) true else false
          case ("jobStatusPanel_statusTableHeader_failuresLnk") => (a1: JobStatusEntity, a2: JobStatusEntity) => if (a1.failures > a2.failures) true else false
          case ("jobStatusPanel_statusTableHeader_failuretextLnk") if ascendingSort => (a1: JobStatusEntity, a2: JobStatusEntity) => if (a1.failureText < a2.failureText) true else false
          case ("jobStatusPanel_statusTableHeader_failuretextLnk") => (a1: JobStatusEntity, a2: JobStatusEntity) => if (a1.failureText > a2.failureText) true else false
          case _ => (a1: JobStatusEntity, a2: JobStatusEntity) => true
        } //end of match

        /* switch sorting order so that next time sorting will be done the other way round */
        ascendingSort = !ascendingSort
        _masterList.appendAll(masterList.sortWith(sortingAlg))

        /* now add/replace the data view anew and by doing this the newly created sorted list will be taken. */
        //        mainwmc.addOrReplace(artListDataView)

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
  
  
  
    /* To create the Job Status list data view */
  var ldv = new ListDataProvider[JobStatusEntity](_masterList)


  var jobStatusDataView = new DataView[JobStatusEntity]("jobStatusList", ldv) {
    val serialVersionUID = 1L
    add(new setTabFocusOnLoad())

    @Override
    def populateItem(item: Item[JobStatusEntity]) {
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
        val absoluteIndex = _masterList.indexOf(selectedJobStatus)
        val relIndex = absoluteIndex % (getItemsPerPage())
        relIndex.toInt
      })
//      val wmc = new RowWMC("wmc", item, (target: AjaxRequestTarget, item: Item[JobStatusEntity]) => {},() => {
//        val absoluteIndex = _masterList.indexOf(selectedJobStatus)
//        val relIndex = absoluteIndex % (getItemsPerPage())
//        relIndex.toInt
//      })
      wmc.setOutputMarkupId(true)
      item add wmc

      val jobStatusEntity = item.getModelObject()
      /* Creating columns for the master record in the article table. 
	         dummy columns are necessary, as some columns will have no values in the master record, 
	         but it is needed to be able to hide and show the columns. */

      val ajaxCheckBoxFunct = (target: AjaxRequestTarget) => {
    	  mainPage.buttonPanel.setBtnEnabled(true, target)
      }

      
      // creating models 
      val reportnameModel = VarModel(jobStatusEntity.reportName)
      val runtimeModel = VarModel(jobStatusEntity.runtime)
      val mondayModel = VarModel(jobStatusEntity.monday, jobStatusEntity.monday_=)
      val tuesdayModel = VarModel(jobStatusEntity.tuesday, jobStatusEntity.tuesday_=)
      val wednesdayModel = VarModel(jobStatusEntity.wednesday, jobStatusEntity.wednesday_=)
      val thursdayModel = VarModel(jobStatusEntity.thursday, jobStatusEntity.thursday_=)
      val fridayModel = VarModel(jobStatusEntity.friday, jobStatusEntity.friday_=)
      val saturdayModel = VarModel(jobStatusEntity.saturday, jobStatusEntity.saturday_=)
      val sundayModel = VarModel(jobStatusEntity.sunday, jobStatusEntity.sunday_=)
      val nextRunModel = VarModel(DateUtil.formatDateTime(jobStatusEntity.nextRun))
      val lastRunModel = VarModel(DateUtil.formatDateTime(jobStatusEntity.lastRun))
      val failuresModel = VarModel(jobStatusEntity.failures)
      val failureTextModel = VarModel(jobStatusEntity.failureText)
      
      //creating component settings
      val reportnameSet = MSCompSettings(()=>linkMap.get("jobStatusPanel_statusTableHeader_reportnameLnk").get.isVisible)
      val runtimeSet = MSCompSettings(()=>linkMap.get("jobStatusPanel_statusTableHeader_runtimeLnk").get.isVisible)
      val mondaySet = MSCompSettings(()=>linkMap.get("jobStatusPanel_statusTableHeader_mondayLnk").get.isVisible, ()=> false)
      val tuesdaySet = MSCompSettings(()=>linkMap.get("jobStatusPanel_statusTableHeader_tuesdayLnk").get.isVisible, ()=> false)
      val wednesdaySet = MSCompSettings(()=>linkMap.get("jobStatusPanel_statusTableHeader_wednesdayLnk").get.isVisible, ()=> false)
      val thursdaySet = MSCompSettings(()=>linkMap.get("jobStatusPanel_statusTableHeader_thursdayLnk").get.isVisible, ()=> false)
      val fridaySet = MSCompSettings(()=>linkMap.get("jobStatusPanel_statusTableHeader_fridayLnk").get.isVisible, ()=> false)
      val saturdaySet = MSCompSettings(()=>linkMap.get("jobStatusPanel_statusTableHeader_saturdayLnk").get.isVisible, ()=> false)
      val sundaySet = MSCompSettings(()=>linkMap.get("jobStatusPanel_statusTableHeader_sundayLnk").get.isVisible, ()=> false)
      val nextRunSet = MSCompSettings(()=>linkMap.get("jobStatusPanel_statusTableHeader_nextrunLnk").get.isVisible)
      val lastRunSet = MSCompSettings(()=>linkMap.get("jobStatusPanel_statusTableHeader_lastrunLnk").get.isVisible)
      val failuresSet = MSCompSettings(()=>linkMap.get("jobStatusPanel_statusTableHeader_failuresLnk").get.isVisible)
      val failureTextSet = MSCompSettings(()=>linkMap.get("jobStatusPanel_statusTableHeader_failuretextLnk").get.isVisible)      
      
      var reportnameField = MSLabel("reportname",reportnameModel ) (reportnameSet) 
      var runtimeField = MSLabel("runtime", runtimeModel) (runtimeSet)
      var mondayField = MSAjaxCheckBox("monday", mondayModel, ajaxCheckBoxFunct) (mondaySet)
      var tuesdayField = MSAjaxCheckBox("tuesday", tuesdayModel, ajaxCheckBoxFunct) (tuesdaySet)
      var wednesdayField = MSAjaxCheckBox("wednesday", wednesdayModel, ajaxCheckBoxFunct) (wednesdaySet)
      var thursdayField = MSAjaxCheckBox("thursday", thursdayModel, ajaxCheckBoxFunct) (thursdaySet)
      var fridayField = MSAjaxCheckBox("friday", fridayModel, ajaxCheckBoxFunct) (fridaySet)
      var saturdayField = MSAjaxCheckBox("saturday", saturdayModel, ajaxCheckBoxFunct) (saturdaySet)
      var sundayField = MSAjaxCheckBox("sunday", sundayModel, ajaxCheckBoxFunct) (sundaySet)
      var nextRunField = MSLabel("nextrun", nextRunModel) (nextRunSet)
      var lastRunField = MSLabel("lastrun", lastRunModel) (lastRunSet)
      var failuresField = MSLabel("failures", failuresModel) (failuresSet)
      var failureTextField = MSLabel("failuretext", failureTextModel) (failureTextSet)

      wmc.add(reportnameField)      
      wmc.add(runtimeField)
      wmc.add(mondayField)
      wmc.add(tuesdayField)
      wmc.add(wednesdayField)
      wmc.add(thursdayField)
      wmc.add(fridayField)
      wmc.add(saturdayField)
      wmc.add(sundayField)
      wmc.add(nextRunField)
      wmc.add(lastRunField)
      wmc.add(failuresField)
      wmc.add(failureTextField)
      wmc.add(renderJobControlStatusExecImage("execjob", item))      
      
      item add wmc
    } //end of populateItem
  } //end of art list DataView object
	/*UFM-524 Usability - Ease up screen handling by saving number of lines user-screen individual*/
  val userPreferedRows=mainPage.rootSession.getUserPreferedRowsInDB(this.getClass.getSimpleName)
  if(userPreferedRows!=0)pageSize=userPreferedRows
  jobStatusDataView.setItemsPerPage(pageSize)
  jobStatusDataView
  //end of createDataView  
  mainwmc.add(jobStatusDataView)
  // the second parameter ensures that onClick on the table row the input field is selected
  // if that click is on the callStorePanelLnk, a flag is set for this event, then the focus is set via this select, and in the onFocus 
  // the event for clicking on the link is handled
  //#W6S
  //this.add(new TableClickSelectionBehavior("#statusTable", "", "$(this).find('input.inputdefault').select();")) //(this).find('input.inputdefault').select();
  mainwmc.add(new TableClickSelectionBehavior("#statusTable")) //(this).find('input.inputdefault').select();
  //#W6E
  mainwmc.add(new TableHighlightBehavior("#statusTable"))
  
  /** Adding the Job Status list pager */
  var jobStatusPager = new MSPagingNavigatorWithSizeControl("pager", jobStatusDataView, linkMap.values.toList, false,
    (c: AjaxLink[String] with java.io.Serializable) => c.getId(),
    (c: AjaxLink[String]) => c.isVisible,
    (c: AjaxLink[String], s: Boolean) => {
     /* When the user changes his preferences in the column selector then capture his preferences and store in map.  
      To re render the screen with same columns when user launches the screen next time. */ 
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
        selectedJobStatus = _masterList.head
        currJobStatusIndex = _masterList.indexOf(selectedJobStatus)
      } //end of size check.

    } catch {
      case e: Exception => log.error("Job Status list initialization failed:" ,e)
    }
  } //end of doInitialize

  // 
  override def onConfigure() = {
    super.onConfigure()
    setVisible(mainPage.getShowJobStatusView())
  }
  
    /**
   * To add the button (Execute Job) to the DataView component column.
   */
//#W6S  
//  def renderJobControlStatusExecImage(markupid: String, item: Item[JobStatusEntity]): MSAjaxLink[Nothing] = {
//    val ajButton = new MSAjaxLink(markupid) {
//      def onClick(target: AjaxRequestTarget): Unit = {        
//        if ( mainPage.jobControlScreenUserRole == UserRole.FULLACCESS) {
//        	selJobStatus = item.getModelObject
//        	log.info("executing job: "+selJobStatus.jobPlanId+" / Name: "+ selJobStatus.reportName)
////Commented below as we use Scala futures	        	
////        	new GeneralPurposeActor(() => mainPage.jobStatusGlue.executeJob(selJobStatus)).start()
//        	future {mainPage.jobStatusGlue.executeJob(selJobStatus)}
//
//        } 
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
//            if ( mainPage.jobControlScreenUserRole == UserRole.FULLACCESS) {            
//              var conMsg = mainPage.getKeyVal("jobStatusPanel_statusTableHeader_jobExecutionConfirmation")
//              return "if(!confirm('" + conMsg + "')) return false;" + script;
//            } else null
//          }
//        };
//      } //end of getAjaxCallDecorator
//      
//    };
//    
//    ajButton
//  }//end of renderImage 
    def renderJobControlStatusExecImage(markupid: String, item: Item[JobStatusEntity]): MSAjaxLink[_] = {
    val ajButtonOnClick = (target: AjaxRequestTarget) => {        
        if ( mainPage.jobControlScreenUserRole == UserRole.FULLACCESS) {
        	selJobStatus = item.getModelObject
        	log.info("executing job: "+selJobStatus.jobPlanId+" / Name: "+ selJobStatus.reportName)
//Commented below as we use Scala futures	        	
//        	new GeneralPurposeActor(() => mainPage.jobStatusGlue.executeJob(selJobStatus)).start()
        	val result = future {mainPage.jobStatusGlue.executeJob(selJobStatus)}
        } 
      }
    val ajButton = MSAjaxLink(markupid, ajButtonOnClick)(
        MSAjaxSettings(ConfirmationListener(mainPage, "jobStatusPanel_statusTableHeader_jobExecutionConfirmation"), 
            MSCompSettings(()=>true,()=>true)))
//    ajButton.ajaxSettings.aclList.+:(ConfirmationBehavior(mainPage, "jobStatusPanel_statusTableHeader_jobExecutionConfirmation"))    
    ajButton
  }//end of renderImage 
  
  def refreshStatusView(newMasterList: List[JobStatusEntity]) = {
    _masterList.clear()
    _masterList ++= newMasterList
  }
  
} 