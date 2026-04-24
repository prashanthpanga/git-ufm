package net.metrosystems.ufm.suppliercommunication.comp

import scala.collection.JavaConversions.bufferAsJavaList
import scala.collection.mutable.{ ListBuffer, ListMap, LinkedHashMap }
import net.metrosystems.base.web.behavior.{ TableClickSelectionBehavior, TableHighlightBehavior, setTabFocusOnLoad }
import org.apache.wicket.markup.repeater.data.{ DataView, ListDataProvider }
import net.metrosystems.base.web.component.checkbox.{MSCheckBox,MSAjaxCheckBox}
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.ajax.markup.html.AjaxLink
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.markup.html.panel.Panel
import org.apache.wicket.markup.repeater.Item
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.component.label.MSLabel
import net.metrosystems.base.web.component.link.MSIndicatingAjaxLink
import net.metrosystems.base.web.component.wmc.RowWMC
import net.metrosystems.base.web.model.VarModel
import net.metrosystems.base.web.component.MSPagingNavigatorWithSizeControl
import net.metrosystems.base.util.DateUtil
import org.apache.wicket.model.IModel
import net.metrosystems.ufm.suppliercommunication.entity.SCEntity
import net.metrosystems.ufm.suppliercommunication.SCScreen
import org.apache.wicket.request.mapper.parameter.PageParameters
import net.metrosystems.base.web.component.textfield.MSRichGenTextField
import org.apache.wicket.ajax.form.AjaxFormComponentUpdatingBehavior
import net.metrosystems.base.web.component.util.MSCompSettings
import net.metrosystems.base.web.RootAppConstants
import net.metrosystems.base.web.component.wmc.MSWebMarkupContainer
import net.metrosystems.base.util.StateChangeType

class SCPanel(id: String, var masterList: List[SCEntity], mainPage: SCScreen) extends Panel(id) {

  /** Size of the page in page navigator for store order transfer list data view */

  var pageSize = 20
  val _masterList = ListBuffer[SCEntity]()
  
  /**sorting the store order transfer panel based on store id*/
  _masterList.++=:(masterList.sortWith((a, b) => (a.supNo < b.supNo)))

  var orderedStatus = false
  var isAllBtnsEnable = true

  def setBtnStatus(): Unit = { if (orderedStatus) isAllBtnsEnable = false }

  val supcommform = new Form("supcommform")
  add(supcommform)
  supcommform.setOutputMarkupId(true)

  val wmc = new WebMarkupContainer("wmc")

  wmc.setOutputMarkupId(true)
  supcommform.add(wmc)

  var Selectedsot: SCEntity = null

  /** Set the initial values if required, to any variables */
  doInitialize

  /**
   * Create Header List
   * The Header is created by adding AJAX Links to a WebMarkupContainer
   * Additionally we add the IDs of the Links to a ListMap
   * This ListMap is later used during the population of the data to decide if the column shall be visible or not
   * If the Header column is visible then the data column shall also be visible
   * and the other way round.
   */

  var linkMap = LinkedHashMap[String, AjaxLink[String] with java.io.Serializable]()

  wmc add createIndicatingAjaxLink("supplierNoLnk", linkMap)
  wmc add createIndicatingAjaxLink("supplierNameLnk", linkMap)
  wmc add createIndicatingAjaxLink("supplierpaxdLnk", linkMap)
  wmc add createIndicatingAjaxLink("supplieremailLnk", linkMap)
  wmc add createIndicatingAjaxLink("supplierfaxLnk", linkMap)
  wmc add createIndicatingAjaxLink("supplierpdfLnk", linkMap)

  val ediHeadMSCSettings = (MSCompSettings(() => isEDIVisible))
  val ediHeader = MSWebMarkupContainer("ediHeader")(ediHeadMSCSettings)
  ediHeader add createIndicatingAjaxLink("supplierediLnk", linkMap)
  wmc add ediHeader

  val vtoHeadMSCSettings = (MSCompSettings(() => isVTOVisible))
  val vtoHeader = MSWebMarkupContainer("vtoHeader")(vtoHeadMSCSettings)
  vtoHeader add createIndicatingAjaxLink("suppliervtoLnk", linkMap)
  wmc add vtoHeader

  wmc add createIndicatingAjaxLink("addOrderInfoLnk", linkMap)

  var isAllEmailSelected = false
  var isAllFaxSelected = false
  var isAllPDFSelected = false

  def createIndicatingAjaxLink(id: String, linkMap: LinkedHashMap[String, AjaxLink[String] with java.io.Serializable]) = {

    /**
     * The ascendingSort variable stores the sorting order and switches to the other value after a
     * sorting has been done.
     */

    var ascendingSort = true

    /** A new Link is being created with the sorting mechanism inside the onClick method */

    val msiAjaxLink = new MSIndicatingAjaxLink[String](id) with java.io.Serializable {
      def onClick(target: AjaxRequestTarget) {

        /** Clear the master list */

        masterList = Nil; masterList.++=(_masterList.toList);
        _masterList.clear()

        var sortingAlg = this.getId() match {

          case ("supplierNoLnk") if ascendingSort => (a1: SCEntity, a2: SCEntity) => if (a1.supNo < a2.supNo) true else false
          case ("supplierNoLnk") => (a1: SCEntity, a2: SCEntity) => if (a1.supNo > a2.supNo) true else false

          case ("supplierNameLnk") if ascendingSort => (a1: SCEntity, a2: SCEntity) => if (a1.supName < a2.supName) true else false
          case ("supplierNameLnk") => (a1: SCEntity, a2: SCEntity) => if (a1.supName > a2.supName) true else false

          case _ => (a1: SCEntity, a2: SCEntity) => true
        } //end of match

        /** switch sorting order so that next time sorting will be done the other way round */

        ascendingSort = !ascendingSort
        _masterList.appendAll(masterList.sortWith(sortingAlg))

        /** now add/replace the data view anew and by doing this the newly created sorted list will be taken. */

        wmc.addOrReplace(scDataView)

        /** tell the AJAX request target to render the container anew */

        target.add(wmc)
        target.appendJavaScript("$('input[tabindex=1]').select();")
      } //end of onClick
    } //end of MSIndicatingAjaxLink

      //to set user preferred column in panel 
    mainPage.rootSession.setUserPreferedColInPanel(msiAjaxLink,id, this)

    msiAjaxLink.setOutputMarkupId(true)
    
    if (!(id.equalsIgnoreCase("supplierediLnk") ||id.equalsIgnoreCase("suppliervtoLnk")) ) linkMap += (id -> msiAjaxLink)
    else if ((mainPage.scFilterEnty.mode == RootAppConstants.SEND_ORDER_MODE) && (id.equalsIgnoreCase("supplierediLnk"))) linkMap += (id -> msiAjaxLink)
    else if ((mainPage.scFilterEnty.mode != RootAppConstants.NOTIFY_MODE) && (id.equalsIgnoreCase("suppliervtoLnk"))) linkMap += (id -> msiAjaxLink)
    
    msiAjaxLink
  } //end of createIndicatingAjaxLink

  /**It will check All Sisible or not*/
  
  def isCheckAllVisible(key: String): Boolean = {
    var isVisible = false
    if (linkMap.get(key).get.isVisible) {
      isVisible = if (masterList.size > 1) true else false
    }
    isVisible
  }
  
  /**It checks PDFEnable or not*/
  
  def isPDFCheckEnable :Boolean = {
    var isEnable = true
    if(mainPage.scFilterEnty.parentView == RootAppConstants.ORDER_MAINTENANCE && mainPage.scFilterEnty.ordType == RootAppConstants.PRED_TYP){
      isEnable = false
    }
    isEnable
  }
   /**It checks PDFEnable or not*/
  
  def isFaxCheckEnable :Boolean = {
    var isEnable = true
    if(mainPage.scFilterEnty.parentView == RootAppConstants.ORDER_MAINTENANCE && mainPage.scFilterEnty.ordType == RootAppConstants.PRED_TYP){
      isEnable = false
    }
    isEnable
  }
 
  /**It checks EDI visible or not*/ 
  
  def isEDIVisible: Boolean = {
    val isSupEdiLnk = linkMap.get("supplierediLnk")
    
    val isVisible = isSupEdiLnk.isDefined match {
      case true => true
      case fasle => false
    }
    isVisible
  }
  
  /**It checks VTO visible or not*/ 
  
  def isVTOVisible: Boolean = {
    val isSupVTOLnk = linkMap.get("suppliervtoLnk")
    
    val isVisible = isSupVTOLnk.isDefined match {
      case true => true
      case fasle => false
    }
    isVisible
  }
  
  val selectAllEmailMSCSettings = (MSCompSettings(() => isCheckAllVisible("supplieremailLnk"),() => isAllBtnsEnable))
  val checkAllEmail = MSAjaxCheckBox("checkAllEmail", VarModel(isAllEmailSelected, (bool: Boolean) =>
    {
      isAllEmailSelected_=(bool); masterList.foreach(ele=>{if(ele.supEmailInfo!=null && !ele.supEmailInfo.equals("")) ele.isEmailCheck_= (isAllEmailSelected) else ele.isEmailCheck_=(false)})
    }), (target: AjaxRequestTarget) => { log.debug("checkAllEmail " + isAllEmailSelected); target add wmc }, wmc)(selectAllEmailMSCSettings)

  val selectAllFaxMSCSettings = (MSCompSettings(() => isCheckAllVisible("supplierfaxLnk"),() => isAllBtnsEnable&& isFaxCheckEnable))
  val checkAllFax = MSAjaxCheckBox("checkAllFax", VarModel(isAllFaxSelected, (bool: Boolean) =>
    {
      isAllFaxSelected_=(bool); masterList.foreach(ele => {if(!ele.frmEmailLOV && ele.supFaxInfo!=null && !ele.supFaxInfo.equals(""))ele.isFaxCheck_=(isAllFaxSelected) else ele.isFaxCheck_=(false)})
    }), (target: AjaxRequestTarget) => { log.debug("checkAllFax " + isAllFaxSelected); target add wmc }, wmc)(selectAllFaxMSCSettings)

  val selectAllPdfMSCSettings = (MSCompSettings(() => isCheckAllVisible("supplierpdfLnk"), () => (isAllBtnsEnable && isPDFCheckEnable)))
  val checkAllPDF = MSAjaxCheckBox("checkAllPDF", VarModel(isAllPDFSelected, (bool: Boolean) =>
    {
      isAllPDFSelected_=(bool); masterList.foreach(ele => {if(!ele.frmEmailLOV) ele.isPdfCheck_=(isAllPDFSelected)})
    }), (target: AjaxRequestTarget) => { log.debug("checkAllPDF " + isAllPDFSelected); target add wmc }, wmc)(selectAllPdfMSCSettings)

  /** To create the article list data view */

  val ldv = new ListDataProvider[SCEntity](_masterList)

  val scDataView = new DataView[SCEntity]("scDataView", ldv) {
    val serialVersionUID = 1L
    add(new setTabFocusOnLoad())

    /** This method populates each record if data is available for the specified criteria in filter panel*/

    @Override
    def populateItem(item: Item[SCEntity]) {

      /** Reassign the page size, if user changes the page size */

      var isPageChanged = false
      var itemsPerPage = getItemsPerPage
      if (pageSize != itemsPerPage) {
        isPageChanged = true
        pageSize = itemsPerPage.toInt
      } //end of page size change check.

      val wmc = new RowWMC("wmc", item)
      wmc.setOutputMarkupId(true)
      item add wmc

      val scEntity = item.getModelObject()
      /** Here we get each required field from sotEntity and add to wmc*/
      val supNoMSCSettings = (MSCompSettings(() => linkMap.get("supplierNoLnk").get.isVisible))
      val suppNo = if(scEntity.isMultipleDCs) scEntity.selectedDCs else scEntity.supNo
      wmc.add(MSLabel("supplierNo", VarModel(suppNo))(supNoMSCSettings))

      val supNameMSCSettings = (MSCompSettings(() => linkMap.get("supplierNameLnk").get.isVisible))
      wmc.add(MSLabel("supplierName", VarModel(scEntity.supName))(supNameMSCSettings))

      val paxdMSCSettings = (MSCompSettings(() => linkMap.get("supplierpaxdLnk").get.isVisible))
      wmc.add(MSAjaxCheckBox("paxd", VarModel(scEntity.isPaxdSupplier), (target: AjaxRequestTarget) => {})(paxdMSCSettings))

      val emailMSCSettings = (MSCompSettings(() => linkMap.get("supplieremailLnk").get.isVisible, () => (scEntity.supEmailInfo!=null && !scEntity.supEmailInfo.equals(""))))
      wmc.add(MSAjaxCheckBox("emailCheckbox", VarModel(scEntity.isEmailCheck, scEntity.isEmailCheck_=), (target: AjaxRequestTarget) => {})(emailMSCSettings)) //scEntity.isEmailChecked
      wmc.add(MSLabel("email", VarModel(scEntity.supEmailInfo))(emailMSCSettings))

      val faxMSCSettings = (MSCompSettings(() => linkMap.get("supplierfaxLnk").get.isVisible, () => if ((scEntity.supFaxInfo!=null && !scEntity.supFaxInfo.equals(""))) scEntity.isFaxEnable else false))
      wmc.add(MSAjaxCheckBox("faxCheckbox", VarModel(scEntity.isFaxCheck, scEntity.isFaxCheck_=), (target: AjaxRequestTarget) => {})(faxMSCSettings))
      wmc.add(MSLabel("fax", VarModel(scEntity.fax))(faxMSCSettings))

      val pdfMSCSettings = (MSCompSettings(() => linkMap.get("supplierpdfLnk").get.isVisible, () => if (isAllBtnsEnable) scEntity.isPdfEnable else false))
      wmc.add(MSAjaxCheckBox("pdf", VarModel(scEntity.isPdfCheck, scEntity.isPdfCheck_=), (target: AjaxRequestTarget) => {})(pdfMSCSettings))

      val ediMSCSettings = (MSCompSettings(() => isEDIVisible, () => scEntity.isEDIAllowed))
      val ediBody = MSWebMarkupContainer("ediBody")(ediMSCSettings)

      val ediCheckBoxSetting = (MSCompSettings(() => linkMap.get("supplierediLnk").get.isVisible(), () => if (isAllBtnsEnable) true else false))
      ediBody.add(MSAjaxCheckBox("edi", VarModel(scEntity.isEdiCheck, scEntity.isEdiCheck_=), (target: AjaxRequestTarget) => {})(ediCheckBoxSetting))
      wmc.add(ediBody)

      val vtoMSCSettings = (MSCompSettings(() => isVTOVisible, () => scEntity.isVTOAllowed))
      val vtoBody = MSWebMarkupContainer("vtoBody")(vtoMSCSettings)

      val vtoCheckBoxSetting = (MSCompSettings(() => linkMap.get("suppliervtoLnk").get.isVisible(), () => if (isAllBtnsEnable) true else false))
      vtoBody.add(MSAjaxCheckBox("vto", VarModel(scEntity.isVTOCheck, scEntity.isVTOCheck_=), (target: AjaxRequestTarget) => {})(vtoCheckBoxSetting))
      wmc.add(vtoBody)      

      var adlInfoMSCSettings = MSCompSettings(() => linkMap.get("addOrderInfoLnk").get.isVisible, () => if (isAllBtnsEnable) scEntity.isOrdCommentEnable else false)
      wmc.add(textBox("addOrderInfo", VarModel(scEntity.comment, scEntity.comment_=), classOf[String], adlInfoMSCSettings, scEntity, item))

      item add wmc
    } //end of populateItem
  } //end of sot list DataView object

    /*UFM-524 Usability - Ease up screen handling by saving number of lines user-screen individual*/
  val userPreferedRows=mainPage.rootSession.getUserPreferedRowsInDB(this.getClass.getSimpleName)
  if(userPreferedRows!=0)pageSize=userPreferedRows
  scDataView.setItemsPerPage(pageSize)

  //end of createDataView  
  wmc.add(scDataView)
//  wmc.add(new TableClickSelectionBehavior("#pageList", "", "$(this).select();"))
  wmc.add(new TableClickSelectionBehavior("#pageList"))
  wmc.add(new TableHighlightBehavior("#pageList"))

  def textBox[T](markupid: String, model: IModel[T], cls: java.lang.Class[T], settings: MSCompSettings, scEty: SCEntity, item: Item[SCEntity]): MSRichGenTextField[T] = {
    val textField = MSRichGenTextField(markupid, model, cls)(settings)
    textField.add(new AjaxFormComponentUpdatingBehavior("onchange") {
      def onUpdate(target: AjaxRequestTarget) {
        scEty.setChangeType(StateChangeType.UPDATE)
        target.add(textField)
      } //end of onUpdates
    })

    textField
  } //end of textField

  /** Adding the sot list pager */

  val scPager = new MSPagingNavigatorWithSizeControl("pager", scDataView, linkMap.values.toList, false,
    (c: AjaxLink[String] with java.io.Serializable) => c.getId(),
    (c: AjaxLink[String]) => c.isVisible(), (c: AjaxLink[String], s: Boolean) =>
      {
       /* When the user changes his preferences in the column selector then capture his preferences and store in map.  
     To re render the screen with same columns when user launches the screen next time.  */
     mainPage.rootSession.captureAndSetUserPreferenceinMap(c,s,this)
     c.setVisible(s)
    },this.getClass.getSimpleName)  {

    override protected def onAjaxEvent(target: AjaxRequestTarget): Unit = {
      super.onAjaxEvent(target)
      doInitialize
      target add wmc
      
      /** First record in the current page is treated as selected parent
      this is necessary to jump to first Row after changing to a new page
       */  
      target.appendJavaScript("$('input[tabindex=1]').select();")
    } //end of onAjaxEvent 
  }
  wmc.add(scPager)
  /**
   * For any initialization operations.
   */

  def doInitialize = {
    if (_masterList.size > 0) {
      Selectedsot = _masterList.head
    } //end of size check.
  } //end of doInitialize

}
