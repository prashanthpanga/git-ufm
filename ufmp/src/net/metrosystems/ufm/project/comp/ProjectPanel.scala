package net.metrosystems.ufm.project.comp

import java.lang.Override
import scala.annotation.serializable
import scala.collection.JavaConversions.bufferAsJavaList
import scala.collection.mutable.{ ListBuffer, ListMap, LinkedHashMap }
import scala.math.round
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.ajax.form.AjaxFormComponentUpdatingBehavior
import org.apache.wicket.ajax.markup.html.AjaxLink
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.markup.html.panel.Panel
import org.apache.wicket.markup.repeater.Item
import org.apache.wicket.markup.repeater.data.{ DataView, ListDataProvider }
import org.apache.wicket.model.IModel
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.RootApp
import net.metrosystems.base.web.behavior.{ TableClickSelectionBehavior, TableHighlightBehavior, setTabFocusOnLoad }
import net.metrosystems.base.web.component.label.MSLabel
import net.metrosystems.base.web.component.link.MSIndicatingAjaxLink
import net.metrosystems.base.web.component.textfield.MSRichGenTextField
import net.metrosystems.base.web.component.util.MSCompSettings
import net.metrosystems.base.web.model.VarModel
import net.metrosystems.base.web.session.RootSession
import net.metrosystems.ufm.common.util.UFMUtils
import net.metrosystems.base.web.component.MSPagingNavigatorWithSizeControl
import net.metrosystems.base.util.StateChangeType
import org.apache.wicket.ajax.AjaxEventBehavior
import net.metrosystems.base.web.component.checkbox.MSCheckBox
import net.metrosystems.base.util.DateUtil
import org.apache.wicket.AttributeModifier
import org.apache.wicket.ajax.AbstractDefaultAjaxBehavior
import net.metrosystems.base.web.component.textfield.MSRichCurrTextField
import net.metrosystems.ufm.project.entity.ProjectEntity
import net.metrosystems.ufm.project.ProjectScreen
import org.apache.wicket.Component
import net.metrosystems.base.web.component.MSModalWindow
import org.apache.wicket.behavior.AttributeAppender
import scala.util.control.Breaks
import net.metrosystems.ufm.common.masterdata.AssortmentEntity
import org.apache.wicket.markup.head.IHeaderResponse
import net.metrosystems.base.web.component.wmc.AssortWMC
import net.metrosystems.base.web.component.link.MSAjaxLink
import org.apache.wicket.markup.head.OnLoadHeaderItem
import org.apache.wicket.ajax.attributes.AjaxRequestAttributes
import net.metrosystems.base.web.behavior.BlockingAjaxCallListener
import net.metrosystems.base.web.RootAppConstants
import net.metrosystems.ufm.stockassignment.entity.StockAssignParamEntity

class ProjectPanel(id: String, var proList: List[ProjectEntity], ms: ProjectScreen) extends Panel(id) {

  /**To capture the page number of Article list data view pager*/
  var currArtListPage = 0
  /** Size of the page in page navigator for article list data view*/
  var pageSize = 20

  var newProId = 1L
  var cotEnable=false
  var currArtIndex = -1
  /**main list*/
  var masterList = ListBuffer[ProjectEntity]()
  /** Temp list will be used for sorting */
  var tempDsdLiBuf = ListBuffer[ProjectEntity]()

  var selectedRow: ProjectEntity = null

  /** To Sort Projects based on validity*/
  def sortingEntities() = {
    masterList.clear()
    /**sorting the projects based on period*/
    masterList.++=:(proList.sortWith((a, b) => (if (a.validFrom.equals(b.validFrom)) a.validUntil.before(b.validUntil) else a.validFrom.before(b.validFrom))))
    /**Selection of project when creating new project */
    if (newProId != 1L) {
      val selProOption = masterList.filter(_.proId == newProId).headOption
      selectedRow = selProOption match { case Some(x) => selProOption.get case _ => masterList.head }
      checkIsSelectedRow
      selectedRow.isSelectedRow_=(true)
      setProjectInSession()
      newProId = 1L
    }
  } //end of sortingEntities
  /**calling the sorting*/
  sortingEntities

  doInitialize

  val proListForm = new Form("proListForm")
  add(proListForm)
  proListForm.setOutputMarkupId(true)

  val mainwmc = new WebMarkupContainer("mainwmc")
  mainwmc.setOutputMarkupId(true)
  proListForm.add(mainwmc)

  /**
   * Create Header List
   * The Header is created by adding AJAX Links to a WebMarkupContainer
   * Additionally we add the IDs of the Links to a ListMap
   * This ListMap is later used during the population of the data to decide if the column shall be visible or not
   * If the Header column is visible then the data column shall also be visible
   * and the other way round.
   */

  var linkMap = LinkedHashMap[String, MSIndicatingAjaxLink[String] with java.io.Serializable]();
  val activeSl = "SL" + RootApp.vl

  mainwmc add createIndicatingAjaxLink("proNameLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("puarLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("periodLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("statusLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("COT1Lnk", linkMap)
  mainwmc add createIndicatingAjaxLink("cot2Lnk", linkMap)
  mainwmc add createIndicatingAjaxLink("acot1Lnk", linkMap)
  mainwmc add createIndicatingAjaxLink("acot2Lnk", linkMap)
  mainwmc add createIndicatingAjaxLink("slLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("holApprLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("proTypeLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("pushThroughLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("wsexportLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("autoExportLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("isSplitAllowedLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("ufmMoqPercentageLink",linkMap) 
   mainwmc add createIndicatingAjaxLink("ufmsqsBoxesAllowedLnk",linkMap)
   mainwmc add createIndicatingAjaxLink("ufmsqsMultipleDMSLnk",linkMap)
   mainwmc add createIndicatingAjaxLink("ufmsqsMaxSBLnk",linkMap)
  mainwmc add createIndicatingAjaxLink("expLnk", linkMap)

  def createIndicatingAjaxLink(id: String, linkMap: LinkedHashMap[String, MSIndicatingAjaxLink[String] with java.io.Serializable]) = {
    /**
     * The ascendingSort variable stores the sorting order and switches to the other value after a
     * sorting has been done.
     */
    var ascendingSort = true

    // A new Link is being created with the sorting mechanism inside the onClick method 
    val msiAjaxLink = new MSIndicatingAjaxLink[String](id) with java.io.Serializable {
      def onClick(target: AjaxRequestTarget) {

        /** Clear and append the existing mainPage list to temp list*/
        tempDsdLiBuf.clear(); tempDsdLiBuf.appendAll(masterList); masterList.clear()

        /** Sorting shall be done for any of the other columns First clear the current list*/

        var sortingAlg = this.getId() match {

          case ("proNameLnk") if ascendingSort => (a1: ProjectEntity, a2: ProjectEntity) => if (a1.proName < a2.proName) true else false
          case ("proNameLnk") => (a1: ProjectEntity, a2: ProjectEntity) => if (a1.proName > a2.proName) true else false

          case ("puarLnk") if ascendingSort => (a1: ProjectEntity, a2: ProjectEntity) => if (a1.puar < a2.puar) true else false
          case ("puarLnk") => (a1: ProjectEntity, a2: ProjectEntity) => if (a1.puar > a2.puar) true else false

          case ("periodLnk") if ascendingSort => (a1: ProjectEntity, a2: ProjectEntity) => if (a1.validFrom.equals(a2.validFrom)) { if (a1.validUntil.after(a2.validUntil)) true else false } else if (a1.validFrom.after(a2.validFrom)) true else false
          case ("periodLnk") => (a1: ProjectEntity, a2: ProjectEntity) => if (a2.validFrom.equals(a1.validFrom)) { if (a2.validUntil.after(a1.validUntil)) true else false } else if (a2.validFrom.after(a1.validFrom)) true else false

          case ("statusLnk") if ascendingSort => (a1: ProjectEntity, a2: ProjectEntity) => if (a1.status < a2.status) true else false
          case ("statusLnk") => (a1: ProjectEntity, a2: ProjectEntity) => if (a1.status > a2.status) true else false

          
           case ("COT1Lnk") if ascendingSort => (a1: ProjectEntity, a2: ProjectEntity) => {
              if(a1.portTime1==null ){a1.portTime1=a1.puarPortTime1} 
              if(a2.portTime1==null ){a2.portTime1=a2.puarPortTime1}
              if (a1.portTime1 == null) true 
			  else if (a2.portTime1 == null) false
              else if (a1.portTime1 < a2.portTime1) true 
              else false
            }
           case ("COT1Lnk") => (a1: ProjectEntity, a2: ProjectEntity) => {
         
              if (a1.portTime1 == null) false 
			  else if (a2.portTime1 == null) true
              else if (a1.portTime1 > a2.portTime1) true 
              else false
            }
          
          case ("cot2Lnk") if ascendingSort => (a1: ProjectEntity, a2: ProjectEntity) => {
            if(a1.portTime2==null ){a1.portTime2=a1.puarPortTime2}
            if(a2.portTime2==null ){a2.portTime2=a2.puarPortTime2}
              if (a1.portTime2 == null) true 
			  else if (a2.portTime2 == null) false
              else if (a1.portTime2 < a2.portTime2) true
              else false
            }
           case ("cot2Lnk")  =>(a1: ProjectEntity, a2: ProjectEntity) => {
              if (a1.portTime2 == null) false 
			  else if (a2.portTime2 == null) true
              else if (a1.portTime2 > a2.portTime2) true 
              else false
            }
          case ("acot1Lnk") if ascendingSort => (a1: ProjectEntity, a2: ProjectEntity) => {
            if(a1.assorCOT1==null ){a1.assorCOT1=a1.puarCOT1}
            if(a2.assorCOT1==null ){a2.assorCOT1=a2.puarCOT1}
             if (a1.assorCOT1 == null) true 
             else if (a2.assorCOT1 == null) false 
             else if (a1.assorCOT1 < a2.assorCOT1) true
             else false
            }
           case ("acot1Lnk") => (a1: ProjectEntity, a2: ProjectEntity) => {
              if (a1.assorCOT1 == null) false 
			  else if (a2.assorCOT1 == null) true 
              else if (a1.assorCOT1 > a2.assorCOT1) true
              else false
            }
          case ("acot2Lnk") if ascendingSort => (a1: ProjectEntity, a2: ProjectEntity) => {
            if(a1.assorCOT2==null ){a1.assorCOT2=a1.puarCOT2}
            if(a2.assorCOT2==null ){a2.assorCOT2=a2.puarCOT2}

              if (a1.assorCOT2 == null) true else if (a2.assorCOT2 == null) false 
              else if (a1.assorCOT2 < a2.assorCOT2) true 
              else false
            }
           case ("acot2Lnk")  => (a1: ProjectEntity, a2: ProjectEntity) => {
              if (a1.assorCOT2 == null) false
			  else if (a2.assorCOT2 == null) true
              else if (a1.assorCOT2 > a2.assorCOT2) true 
              else false
            }

          case ("slLnk") if ascendingSort => (a1: ProjectEntity, a2: ProjectEntity) => if (a1.isActiveSl < a2.isActiveSl) true else false
          case ("slLnk") => (a1: ProjectEntity, a2: ProjectEntity) => if (a1.isActiveSl > a2.isActiveSl) true else false

          case ("holApprLnk") if ascendingSort => (a1: ProjectEntity, a2: ProjectEntity) => if (a1.holApproval < a2.holApproval) true else false
          case ("holApprLnk") => (a1: ProjectEntity, a2: ProjectEntity) => if (a1.holApproval > a2.holApproval) true else false

          case ("proTypeLnk") if ascendingSort => (a1: ProjectEntity, a2: ProjectEntity) => if (a1.proType < a2.proType) true else false
          case ("proTypeLnk") => (a1: ProjectEntity, a2: ProjectEntity) => if (a1.proType > a2.proType) true else false

          case ("pushThroughLnk") if ascendingSort => (a1: ProjectEntity, a2: ProjectEntity) => if (a1.isPushThroughAlllowed < a2.isPushThroughAlllowed) true else false
          case ("pushThroughLnk") => (a1: ProjectEntity, a2: ProjectEntity) => if (a1.isPushThroughAlllowed > a2.isPushThroughAlllowed) true else false
          
          case ("wsexportLnk") if ascendingSort => (a1: ProjectEntity, a2: ProjectEntity) => if (a1.isWSExport < a2.isWSExport) true else false
          case ("wsexportLnk") => (a1: ProjectEntity, a2: ProjectEntity) => if (a1.isWSExport > a2.isWSExport) true else false
          
          case ("isSplitAllowedLnk") if ascendingSort => (a1: ProjectEntity, a2: ProjectEntity) => if (a1.isSplitAllowed < a2.isSplitAllowed) true else false
          case ("isSplitAllowedLnk") => (a1: ProjectEntity, a2: ProjectEntity) => if (a1.isSplitAllowed > a2.isSplitAllowed) true else false
          case ("autoExportLnk") if ascendingSort => (a1: ProjectEntity, a2: ProjectEntity) => if (a1.isAutoExpAllowed < a2.isAutoExpAllowed) true else false
          case ("autoExportLnk") => (a1: ProjectEntity, a2: ProjectEntity) => if (a1.isAutoExpAllowed > a2.isAutoExpAllowed) true else false
         
          case ("ufmMoqPercentageLink") if ascendingSort => (a1: ProjectEntity, a2: ProjectEntity) => { 
              if (a1.moqPercentage == null) true 
            else if (a2.moqPercentage == null) false
              else if (a1.moqPercentage < a2.moqPercentage) true 
              else false
            }
           case ("ufmMoqPercentageLink") => (a1: ProjectEntity, a2: ProjectEntity) => {         
              if (a1.moqPercentage == null) false 
        else if (a2.moqPercentage == null) true
              else if (a1.moqPercentage > a2.moqPercentage) true 
              else false
            }
           case ("ufmsqsBoxesAllowedLnk") if ascendingSort => (a1: ProjectEntity, a2: ProjectEntity) => { 
              if (a1.sqsBoxesAllowed == null) true 
            else if (a2.sqsBoxesAllowed == null) false
              else if (a1.sqsBoxesAllowed < a2.sqsBoxesAllowed) true 
              else false
            }
           case ("ufmsqsBoxesAllowedLnk") => (a1: ProjectEntity, a2: ProjectEntity) => {         
              if (a1.sqsBoxesAllowed == null) false 
        else if (a2.sqsBoxesAllowed == null) true
              else if (a1.sqsBoxesAllowed > a2.sqsBoxesAllowed) true 
              else false
            }
           case ("ufmsqsMultipleDMSLnk") if ascendingSort => (a1: ProjectEntity, a2: ProjectEntity) => { 
              if (a1.sqsMultipleDMS == null) true 
            else if (a2.sqsMultipleDMS == null) false
              else if (a1.sqsMultipleDMS < a2.sqsMultipleDMS) true 
              else false
            }
           case ("ufmsqsMultipleDMSLnk") => (a1: ProjectEntity, a2: ProjectEntity) => {         
              if (a1.sqsMultipleDMS == null) false 
        else if (a2.sqsMultipleDMS == null) true
              else if (a1.sqsMultipleDMS > a2.sqsMultipleDMS) true 
              else false
            }
           case ("ufmsqsMaxSBLnk") if ascendingSort => (a1: ProjectEntity, a2: ProjectEntity) => { 
              if (a1.sqsMaxSB == null) true 
            else if (a2.sqsMaxSB == null) false
              else if (a1.sqsMaxSB < a2.sqsMaxSB) true 
              else false
            }
           case ("ufmsqsMaxSBLnk") => (a1: ProjectEntity, a2: ProjectEntity) => {         
              if (a1.sqsMaxSB == null) false 
        else if (a2.sqsMaxSB == null) true
              else if (a1.sqsMaxSB > a2.sqsMaxSB) true 
              else false
            }
          
          case _ => (a1: ProjectEntity, a2: ProjectEntity) => true
        } //end of match

        //switch sorting order so that next time sorting will be done the other way round 
        ascendingSort = !ascendingSort
        masterList.appendAll(tempDsdLiBuf.sortWith(sortingAlg))

        // tell the AJAX request target to render the container anew 
        target.add(mainwmc)
        //target.appendJavaScript("$('input[tabindex=1]').select();")
      } //end of onClick

      override def updateAjaxAttributes(attributes: AjaxRequestAttributes) = {
        super.updateAjaxAttributes(attributes)
        attributes.getAjaxCallListeners().add(BlockingAjaxCallListener())
      }
    } //end of MSIndicatingAjaxLink

    //to set user preferred column in panel
    ms.rootSession.setUserPreferedColInPanel(msiAjaxLink, id, this)

    msiAjaxLink.setOutputMarkupId(true)
    if (id.equalsIgnoreCase("slLnk")) msiAjaxLink.add(new MSLabel("activeSl", VarModel(activeSl)))
    if (id.equalsIgnoreCase("expLnk")) msiAjaxLink.setVisible(RootApp.canHoldMDLSExp.equals("J"))
    if (!id.equalsIgnoreCase("expLnk") || id.equalsIgnoreCase("expLnk") && RootApp.canHoldMDLSExp.equals("J")) linkMap += (id -> msiAjaxLink)
    msiAjaxLink
  } //end of createIndicatingAjaxLink

  /** To create the article list data view*/
  var ldv = new ListDataProvider[ProjectEntity](masterList)

  var proListDataView = new DataView[ProjectEntity]("projectList", ldv) {
    val serialVersionUID = 1L
    //add(new setTabFocusOnLoad())

    @Override
    def populateItem(item: Item[ProjectEntity]) {
      /**Reassign the page size, if user changes the page size*/
      var isPageChanged = false
      var itemsPerPage = getItemsPerPage
      if (pageSize != itemsPerPage) {
        isPageChanged = true
        pageSize = itemsPerPage.toInt
      } //end of page size change check.

      /** To capture the selected row/object in the data view */
      item.add(new AjaxEventBehavior("onclick") {
        def onEvent(target: AjaxRequestTarget) {
          target.appendJavaScript("$('tr.selected').css('font-weight' , 'bold');")
          target.appendJavaScript("$('tr:not(.selected)').css('font-weight' , 'normal');")
          selectedRow = item.getModelObject()
          checkIsSelectedRow
          selectedRow.isSelectedRow_=(true)
          setProjectInSession
          target.add(mainwmc)
          ms.btnPanel.setButtonStatus(selectedRow.status, selectedRow.validUntil)
          target.add(ms.btnPanel.wmc)
        }

        override def updateAjaxAttributes(attributes: AjaxRequestAttributes) = {
          super.updateAjaxAttributes(attributes);
          attributes.getAjaxCallListeners().add(BlockingAjaxCallListener());
        }
      })

      /**
       * This WebMarkupContainer will hold a master record and all of the detail records
       * this is necessary if one needs to do something which shall effect a master record
       * and all its detail records e.g. even/odd colorscheme
       */

      val wmc = new AssortWMC("wmc", item)

      wmc.setOutputMarkupId(true)
      item add wmc

      /**
       * Creating columns for the master record in the article table.
       * dummy columns are necessary, as some columns will have no values in the master record,
       * but it is needed to be able to hide and show the columns.
       */

      val projectEntity = item.getModelObject()

      projectEntity.isSelectedRow match {
        case true => wmc.add(new AttributeModifier("class", "selected"))
        case _    => {}
      }

      var defaultPort1: String = ""
      var defaultPort2: String = ""
      var defaultCot1: String = ""
      var defaultCot2: String = ""

      if (projectEntity.portTime1 == null) defaultPort1 = projectEntity.puarPortTime1 else defaultPort1 = projectEntity.portTime1
      if (projectEntity.portTime2 == null) defaultPort2 = projectEntity.puarPortTime2 else defaultPort2 = projectEntity.portTime2
      if (projectEntity.assorCOT1 == null) defaultCot1 = projectEntity.puarCOT1 else defaultCot1 = projectEntity.assorCOT1
      if (projectEntity.assorCOT2 == null) defaultCot2 = projectEntity.puarCOT2 else defaultCot2 = projectEntity.assorCOT2
      wmc.add(new MSLabel("proName", VarModel(projectEntity.proName)).setVisible(linkMap.get("proNameLnk").get.isVisible))
      wmc.add(new MSLabel("puar", VarModel(projectEntity.puar)).setVisible(linkMap.get("puarLnk").get.isVisible))
      wmc.add(new MSLabel("period", VarModel(projectEntity.period)).setVisible(linkMap.get("periodLnk").get.isVisible))
      wmc.add(new MSLabel("status", VarModel(projectEntity.status)).setVisible(linkMap.get("statusLnk").get.isVisible))
      wmc.add(new MSLabel("cot1", VarModel(defaultPort1)).setVisible(linkMap.get("COT1Lnk").get.isVisible))
      wmc.add(new MSLabel("cot2", VarModel(defaultPort2)).setVisible(linkMap.get("cot2Lnk").get.isVisible))
      wmc.add(new MSLabel("acot1", VarModel(defaultCot1)).setVisible(linkMap.get("acot1Lnk").get.isVisible))
      wmc.add(new MSLabel("acot2", VarModel(defaultCot2)).setVisible(linkMap.get("acot2Lnk").get.isVisible))
      wmc.add(new MSCheckBox("isActiveSl", VarModel(projectEntity.isActiveSl)).setVisible(linkMap.get("slLnk").get.isVisible))
      wmc.add(new MSCheckBox("isApproval", VarModel(projectEntity.holApproval)).setVisible(linkMap.get("holApprLnk").get.isVisible))
      wmc.add(new MSLabel("proType", VarModel(projectEntity.projectType)).setVisible(linkMap.get("proTypeLnk").get.isVisible))
      wmc.add(new MSCheckBox("pushThrough", VarModel(projectEntity.isPushThroughAlllowed)).setVisible(linkMap.get("pushThroughLnk").get.isVisible).setEnabled(if(projectEntity.projectType.equalsIgnoreCase(RootAppConstants.PRO_STAS))true else false))
      wmc.add(new MSCheckBox("wsexport", VarModel(projectEntity.isWSExport)).setVisible(linkMap.get("wsexportLnk").get.isVisible()))
      wmc.add(new MSCheckBox("isSplitAllowed", VarModel(projectEntity.isSplitAllowed)).setVisible(linkMap.get("isSplitAllowedLnk").get.isVisible))
      wmc.add(new MSCheckBox("autoExport", VarModel(projectEntity.isAutoExpAllowed)).setVisible(linkMap.get("autoExportLnk").get.isVisible))
      
       var moqSetting = (MSCompSettings(() => linkMap.get("ufmMoqPercentageLink").get.isVisible(), () => cotEnable))
       val moqPercentage = MSRichGenTextField("ufmMoqPercentage", VarModel(projectEntity.moqPercentage, projectEntity.moqPercentage_=), wmc)(moqSetting)
      moqPercentage.setOutputMarkupId(true)
      var sqsBoxesAllowedSetting = (MSCompSettings(() => linkMap.get("ufmsqsBoxesAllowedLnk").get.isVisible(), () => cotEnable))
       val sqsBoxesAllowed = MSRichGenTextField("ufmsqsBoxesAllowed", VarModel(projectEntity.sqsBoxesAllowed, projectEntity.sqsBoxesAllowed_=), wmc)(sqsBoxesAllowedSetting)
      sqsBoxesAllowed.setOutputMarkupId(true)
      var sqsMultipleDMSSetting = (MSCompSettings(() => linkMap.get("ufmsqsMultipleDMSLnk").get.isVisible(), () => cotEnable))
       val sqsMultipleDMS = MSRichGenTextField("ufmsqsMultipleDMS", VarModel(projectEntity.sqsMultipleDMS, projectEntity.sqsMultipleDMS_=), wmc)(sqsMultipleDMSSetting)
      sqsMultipleDMS.setOutputMarkupId(true)
      var sqsMaxSBLnkSetting = (MSCompSettings(() => linkMap.get("ufmsqsMaxSBLnk").get.isVisible(), () => cotEnable))
       val sqsMaxSB = MSRichGenTextField("ufmsqsMaxSB", VarModel(projectEntity.sqsMaxSB, projectEntity.sqsMaxSB_=), wmc)(sqsMaxSBLnkSetting)
      sqsMaxSB.setOutputMarkupId(true)
      val doExpFunc = (target: AjaxRequestTarget) => {
        log.debug("Do export order to MDLS ")
        target.appendJavaScript("$('tr.selected').css('font-weight' , 'bold');")
        target.appendJavaScript("$('tr:not(.selected)').css('font-weight' , 'normal');")
        selectedRow = item.getModelObject()
        checkIsSelectedRow
        selectedRow.isSelectedRow_=(true)
        setProjectInSession
        target.add(mainwmc)
        ms.btnPanel.setButtonStatus(selectedRow.status, selectedRow.validUntil)
        target.add(ms.btnPanel.wmc)
        ms.operation.doExportProject(target)
      }

      val expDisable = MSAjaxLink("expDisable", doDisableFunc, doErrorFunc, wmc)(MSCompSettings(() => (RootApp.canHoldMDLSExp == "J" && (projectEntity.status != "IWO" || !projectEntity.isMDLSExpAllow4Puar) && linkMap.get("expLnk").get.isVisible), () => false))
      val exp = MSAjaxLink("exp", doExpFunc, doErrorFunc, wmc)(MSCompSettings(() => (RootApp.canHoldMDLSExp == "J" && projectEntity.isMDLSExpAllow4Puar && linkMap.get("expLnk").get.isVisible && projectEntity.status == "IWO"), () => projectEntity.isMDLSExpAllow4Puar))

      item add wmc
    } //end of populateItem
  } //end of art list DataView object
  /*UFM-524 Usability - Ease up screen handling by saving number of lines user-screen individual*/
  val userPreferedRows=ms.rootSession.getUserPreferedRowsInDB(this.getClass.getSimpleName)
  if(userPreferedRows!=0)pageSize=userPreferedRows
  proListDataView.setItemsPerPage(pageSize)
  proListDataView
  //end of createDataView  
  mainwmc.add(proListDataView)

  val doDisableFunc = (target: AjaxRequestTarget) => { log.debug("This link is disabled") }
  val doErrorFunc = (target: AjaxRequestTarget) => { log.debug("********Error occurred***********") }
     
  //mainwmc.add(new TableClickSelectionBehavior("#pageList"))
  mainwmc.add(new TableHighlightBehavior("#pageList"))

  /** Script to make selected row's font bold*/
  val jqBold = new AbstractDefaultAjaxBehavior {
    def respond(target: AjaxRequestTarget) {}
    override def renderHead(comp: Component, response: IHeaderResponse) {
      val str = """
          $('tr.selected').css('font-weight' , 'bold');     
          
          """
      //      response.renderOnLoadJavaScript(str)
      response.render(OnLoadHeaderItem.forScript(str))
    }
  }
  mainwmc.add(jqBold)

  /** Adding the article list pager */
  var proListPager = new MSPagingNavigatorWithSizeControl("pager", proListDataView, linkMap.values.toList, false,
    (c: AjaxLink[String] with java.io.Serializable) => c.getId(),
    (c: AjaxLink[String]) => c.isVisible,
    (c: AjaxLink[String], s: Boolean) =>
      {
        /* When the user changes his preferences in the column selector then capture his preferences and store in map.  
     To re render the screen with same columns when user launches the screen next time.  */
        ms.rootSession.captureAndSetUserPreferenceinMap(c, s, this)
        c.setVisible(s)
      },this.getClass.getSimpleName) {

    override protected def onAjaxEvent(target: AjaxRequestTarget): Unit = {
      super.onAjaxEvent(target)
      mainwmc.add(proListDataView)
      target add mainwmc
      // First record in the current page is treated as selected parent this is necessary to jump to first Row after changing to a new page
      //target.appendJavaScript("$('input[tabindex=1]').select();")
      //target.appendJavaScript("$('#pageList').find('tbody:first>tr').click()")
    } //end of onAjaxEvent 
  } //end of artListPager
  mainwmc.add(proListPager)
  proListPager.getPageable().setCurrentPage(setProjectPage)

  def getMainpage = ms

  def doInitialize = {
    (masterList.size > 0) match {
      case true => {
        val optSelRow = masterList.filter(_.isSelectedRow).headOption
        selectedRow = optSelRow match { case Some(x) => optSelRow.get case _ => getProjectFromSession }
        setProjectInSession()
      }
      case _ => /* Nothing to do */
    }
  } //end of doInitialize

  /**Transform the project to Assortment Entity*/
  def transfromProEnty(): AssortmentEntity = {
    val entity = AssortmentEntity(selectedRow.proId.toInt, selectedRow.proName, selectedRow.puar, selectedRow.proType, 2, selectedRow.validFrom, selectedRow.validUntil)
    entity.status_=(selectedRow.status)
    entity
  } //transfromProEnty

  def transfromAssortmentEnty(enty: Any): ProjectEntity = {
    var proEnty = masterList.head
    if (enty.isInstanceOf[AssortmentEntity]) {
      val proId = enty.asInstanceOf[AssortmentEntity].projektID
      val optSelPro = masterList.filter(_.proId == proId).headOption
      proEnty = optSelPro match { case Some(x) => optSelPro.get case _ => log.warn("No Entity found in setSelProject"); masterList.head }
    } else {
      log.warn("Entity matching not found in project panel ")
    }
    proEnty
  } //setSelProject

  /**Get the Assortment from session*/
  def getProjectFromSession(): ProjectEntity = {
    val proInfo = ms.session.capture.get(ms.session.sel_assortment)

    val enty = proInfo match {
      case Some(x) => transfromAssortmentEnty(proInfo.get);
      case _ => {
        ms.selProEnty != null match {
          case true => ms.selProEnty
          case false => masterList.head
        }
      }
    }
    enty.isSelectedRow_=(true)

    enty
  } //getProjectFromSession

  def checkIsSelectedRow = masterList.filter(_.isSelectedRow).foreach(_.isSelectedRow_=(false))

  def callAfterRefresh = {
    checkIsSelectedRow
    selectedRow = masterList.head
    selectedRow.isSelectedRow_=(true)
    setProjectInSession()
  }

  /**Set the Assortment in session*/
  def setProjectInSession() = {
    val mastEleOpt = masterList.filter(_.proId == selectedRow.proId).headOption
    if (mastEleOpt.isDefined) { masterList(masterList.indexOf(mastEleOpt.get)) = selectedRow }

    ms.isFrmReportScreen() match {
      case true => if (ms.btnPanel != null) setPro4ReportData()
      case false => {
        ms.session.capture.put(ms.session.sel_assortment, transfromProEnty)
        ms.session.capture.put(ms.session.sel_assort, selectedRow.proName)
        /*
         *UFM-306
         Assortment is not pre-selected while opening different order screens*/
        ms.session.capture.put(ms.session.sel_puar, selectedRow.puar)
        if (selectedRow.proType == RootAppConstants.STAS) {
          val stockAssignParamEntity = StockAssignParamEntity(selectedRow.puar, selectedRow.proId.toInt, selectedRow.proName)
          ms.session.setAttribute("UserAssortment", stockAssignParamEntity)
        }
        /**set the project id in root session */
        //ms.session.setAssortEntity(selectedRow.proId)
        //For legacy supplier Assignment need the project info, so maintain in context
        setSupplierAssignmentInfo()
      }
    }
  } //setProjectInSession

  /**Set the project info in context for legacy navigations,After supplier Assignment redesign - remove this call*/
  def setSupplierAssignmentInfo(): Unit = {
    val ProData = prepareOrder()
    val utils = new UFMUtils()
    utils.postProjectData(ProData, ms.session.userId())
    utils.setProjectData(ms.session.userId(), selectedRow)
  } //setSupplierAssignmentInfo

  /**Set the project info in context for Report legacy navigations,After Report redesign - remove this call*/
  def setPro4ReportData(): Unit = {
    val reportData = prepareOrder()
    val utils = new UFMUtils()
    utils.postReportData(reportData, ms.session.userId())
    ms.operation.callReportScreen()
  } //setPro4ReportData

  /**Prepare the header information*/
  def prepareOrder(): (String, String) = {
    val dtFmt = RootApp.dateFormat
    val head = new StringBuffer()
    val projName = selectedRow.proName
    head.append(selectedRow.puar).append(",")
    head.append(dtFmt.format(selectedRow.validFrom)).append(",")
    head.append(dtFmt.format(selectedRow.validUntil)).append(",")
    head.append(selectedRow.status).append(",")
    head.append(selectedRow.portTime1).append(",")
    head.append(selectedRow.portTime2).append(",")
    head.append(selectedRow.assorCOT1).append(",")
    head.append(selectedRow.assorCOT2).append(",")
    head.append(selectedRow.proId).append(",")
    head.append(selectedRow.proVl).append(",")
    head.append(selectedRow.holApproval).append(",")
    head.append(selectedRow.proType).append(",")
    head.append(selectedRow.isActiveSl).append(",")
    head.append(ms.vlHierLfd)
    (head.toString(),projName)
  } // end of prepareOrders 

  /** To set page number based on selected project */
  def setProjectPage(): Int = {
    val index = masterList.indexOf(selectedRow) + 1
    currArtListPage = index > pageSize match {
      case true => if (index % pageSize == 0) (index / pageSize) - 1 else (index / pageSize)
      case false => 0
    }
    currArtListPage
  }

}//end of ProjectPanel.