package net.metrosystems.ufm.jobcontrol.comp

import net.metrosystems.ufm.jobcontrol.JobControlScreen
import scala.collection.JavaConversions.{ bufferAsJavaList, seqAsJavaList }
import scala.collection.mutable.{ HashMap, ListBuffer, ListMap }
import org.apache.wicket.markup.html.panel.Panel
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.ajax.markup.html.AjaxLink
import net.metrosystems.base.web.component.link.MSIndicatingAjaxLink
import org.apache.wicket.ajax.AjaxRequestTarget
import net.metrosystems.ufm.jobcontrol.entity.JobParamEntity
import org.apache.wicket.markup.repeater.data.ListDataProvider
import org.apache.wicket.markup.repeater.data.DataView
import net.metrosystems.base.web.component.wmc.RowWMC
import net.metrosystems.base.web.behavior.setTabFocusOnLoad
import org.apache.wicket.markup.repeater.Item
import net.metrosystems.base.web.component.checkbox.MSAjaxCheckBox
import net.metrosystems.base.web.behavior.TableClickSelectionBehavior
import net.metrosystems.base.web.behavior.TableHighlightBehavior
import net.metrosystems.base.web.component.textfield.MSRichGenTextField
import net.metrosystems.base.web.component.label.MSLabel
import net.metrosystems.base.web.component.util.MSCompSettings
import net.metrosystems.base.web.model.VarModel
import org.apache.wicket.ajax.form.AjaxFormComponentUpdatingBehavior
import org.apache.wicket.validation.validator.StringValidator

class JobParamPanel(id: String, var masterList: List[JobParamEntity], mainPage: JobControlScreen) extends Panel(id) {
  setOutputMarkupId(true)

  /* To capture the page number of Article list data view pager */
  var currJobConfigListPage = 1
  /* Size of the page in page navigator for article list data view */
  var pageSize = 20
  /* This attribute holds the currently selected article for which the DC information is shown
     By making it an attribute, it is possible to access it also in the DC or Store Panel */
  var selectedJobParam: JobParamEntity = null

  var selJobParam: JobParamEntity = _

  val _masterList: ListBuffer[JobParamEntity] = new ListBuffer()
  //if(masterList.size > 4) _masterList.++=:(masterList.slice(0, 4)) else //only for testing
  /* Sort the master list articles in ascending order */
  if ((_masterList != null) && !(_masterList.isEmpty)) { _masterList.++=:(masterList.sortWith((a, b) => (a.paramName < b.paramName))) }

  // attribute for holding error messages 
  var errMsg = ""

  // creating the form
  val jobParamForm = new Form("jobParamForm")
  this add (jobParamForm)
  jobParamForm.setOutputMarkupId(true)

  // creating main WebMarkupContainer for the table
  val mainwmc = new WebMarkupContainer("mainwmc")
  mainwmc.setOutputMarkupId(true)
  jobParamForm.add(mainwmc)

  /* Create Header List
   The Header is created by adding AJAX Links to a WebMarkupContainer
   Additionally we add the IDs of the Links to a ListMap
   This ListMap is later used during the population of the data to decide if the column shall be visible or not
   If the Header column is visible then the data column shall also be visible 
   and the other way round. */

  var linkMap = ListMap[String, AjaxLink[String] with java.io.Serializable]();
  mainwmc add createIndicatingAjaxLink("jobParamPanel_paramTableHeader_ParameterNameLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("jobParamPanel_paramTableHeader_ParameterTypeLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("jobParamPanel_paramTableHeader_ParameterValueLnk", linkMap)

  def createIndicatingAjaxLink(id: String, linkMap: ListMap[String, AjaxLink[String] with java.io.Serializable]) = {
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
          case ("jobParamPanel_paramTableHeader_ParameterNameLnk") if ascendingSort => (a1: JobParamEntity, a2: JobParamEntity) => if (a1.paramName < a2.paramName) true else false
          case ("jobParamPanel_paramTableHeader_ParameterNameLnk") => (a1: JobParamEntity, a2: JobParamEntity) => if (a1.paramName > a2.paramName) true else false
          case ("jobParamPanel_paramTableHeader_ParameterTypeLnk") if ascendingSort => (a1: JobParamEntity, a2: JobParamEntity) => if (a1.paramType < a2.paramType) true else false
          case ("jobParamPanel_paramTableHeader_ParameterTypeLnk") => (a1: JobParamEntity, a2: JobParamEntity) => if (a1.paramType > a2.paramType) true else false
          case ("jobParamPanel_paramTableHeader_ParameterValueLnk") if ascendingSort => (a1: JobParamEntity, a2: JobParamEntity) => if (a1.paramValue < a2.paramValue) true else false
          case ("jobParamPanel_paramTableHeader_ParameterValueLnk") => (a1: JobParamEntity, a2: JobParamEntity) => if (a1.paramValue > a2.paramValue) true else false
          case _ => (a1: JobParamEntity, a2: JobParamEntity) => true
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

    msiAjaxLink.setOutputMarkupId(true)
    linkMap += (id -> msiAjaxLink)
    msiAjaxLink
  } //end of createIndicatingAjaxLink

  /* To create the Job Status list data view */
  var ldv = new ListDataProvider[JobParamEntity](_masterList)

  var jobParamDataView = new DataView[JobParamEntity]("jobParamList", ldv) {
    val serialVersionUID = 1L
    add(new setTabFocusOnLoad())

    @Override
    def populateItem(item: Item[JobParamEntity]) {
      /* Reassign the page size, if user changes the page size */
      var isPageChanged = false
      var itemsPerPage = getItemsPerPage.toInt
      if (pageSize != itemsPerPage) {
        isPageChanged = true
        pageSize = itemsPerPage
      } //end of page size change check.

      /* This WebMarkupContainer will hold a master record and all of the detail records
	         this is necessary if one needs to do something which shall effect a master record 
	         and all its detail records e.g. even/odd colorscheme */
      val wmc = new RowWMC("wmc", item, () => {
        val absoluteIndex = _masterList.indexOf(selectedJobParam)
        val relIndex = absoluteIndex % (getItemsPerPage())
        relIndex.toInt
      })
//      val wmc = new RowWMC("wmc", item, (target: AjaxRequestTarget, item: Item[JobParamEntity]) => {}, () => {
//        val absoluteIndex = _masterList.indexOf(selectedJobParam)
//        val relIndex = absoluteIndex % (getItemsPerPage())
//        relIndex.toInt
//      })
      wmc.setOutputMarkupId(true)
      item add wmc

      val jobParamEntity = item.getModelObject()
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
      val paramNameModel = VarModel(jobParamEntity.paramName)
      val paramTypeModel = VarModel(jobParamEntity.paramType)
      val paramValueModel = VarModel(jobParamEntity.paramValue, jobParamEntity.paramValue_=)

      //creating component settings
      val paramNameSet = MSCompSettings(() => linkMap.get("jobParamPanel_paramTableHeader_ParameterNameLnk").get.isVisible)
      val paramTypeSet = MSCompSettings(() => linkMap.get("jobParamPanel_paramTableHeader_ParameterTypeLnk").get.isVisible)
      val paramValueSet = MSCompSettings(() => linkMap.get("jobParamPanel_paramTableHeader_ParameterValueLnk").get.isVisible)

      var paramNameField = MSLabel("paramName", paramNameModel)(paramNameSet)
      var paramTypeField = MSLabel("paramType", paramTypeModel)(paramTypeSet)
      var paramValueField = MSRichGenTextField("paramValue", paramValueModel)(paramValueSet)
      paramValueField.add(new AjaxFormComponentUpdatingBehavior("onchange") {
        def onUpdate(target: AjaxRequestTarget) {
          target.add(mainPage.feedbackPanel)
          mainPage.buttonPanel.setBtnEnabled(true, target)
        }

        override def onError(target: AjaxRequestTarget, except: java.lang.RuntimeException) {
          super.onError(target, except)
          target.focusComponent(paramValueField)
          target.add(mainPage.feedbackPanel)
          errMsg = if (paramValueField.getFeedbackMessages() == null) "" else paramValueField.getFeedbackMessages().first().toString()
        }
      })
      paramValueField.add(StringValidator.maximumLength(128))
      paramValueField.add(new ParamValueValidator(jobParamEntity.paramType))
      paramValueField.setOutputMarkupId(true)

      wmc.add(paramNameField)
      wmc.add(paramTypeField)
      wmc.add(paramValueField)

      item add wmc
    } //end of populateItem
  } //end of art list DataView object

  jobParamDataView.setItemsPerPage(pageSize)
  jobParamDataView
  //end of createDataView  
  mainwmc.add(jobParamDataView)
  // the second parameter ensures that onClick on the table row the input field is selected
  // if that click is on the callStorePanelLnk, a flag is set for this event, then the focus is set via this select, and in the onFocus 
  // the event for clicking on the link is handled
  //#W6S
//  this.add(new TableClickSelectionBehavior("#paramTable", "", "$(this).find('input.inputdefault').select();")) //(this).find('input.inputdefault').select();
  mainwmc.add(new TableClickSelectionBehavior("#paramTable"))
  mainwmc.add(new TableHighlightBehavior("#paramTable"))

  // 
  override def onConfigure() = {
    super.onConfigure()
    setVisible(mainPage.getShowJobConfigView())
  }

  def refreshParamView(newMasterList: List[JobParamEntity], target : AjaxRequestTarget) = {
  	_masterList.clear()
    if ((newMasterList != null) && !(newMasterList.isEmpty)) _masterList ++= newMasterList
    if (target != null) target.add(mainwmc)
  }
}

