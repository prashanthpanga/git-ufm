package net.metrosystems.ufm.pricemaintenance.comp

import java.lang.Override
import java.util.Date
import scala.annotation.serializable
import scala.collection.JavaConversions.bufferAsJavaList
import scala.collection.mutable.ListBuffer
import scala.collection.mutable.ListMap
import scala.collection.mutable.LinkedHashMap
import org.apache.wicket.ajax.markup.html.AjaxLink
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.markup.html.panel.Panel
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.markup.repeater.data.DataView
import org.apache.wicket.markup.repeater.data.ListDataProvider
import org.apache.wicket.markup.repeater.Item
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.component.checkbox.MSCheckBox
import net.metrosystems.base.web.behavior.TableClickSelectionBehavior
import net.metrosystems.base.web.behavior.TableHighlightBehavior
import net.metrosystems.base.web.component.label.MSLabel
import net.metrosystems.base.web.component.link.{ MSAjaxLink, MSIndicatingAjaxLink }
import net.metrosystems.base.web.component.textfield.MSRichGenTextField
import net.metrosystems.base.web.component.wmc.RowWMC
import net.metrosystems.base.web.component.MSModalWindow
import org.apache.wicket.extensions.ajax.markup.html.modal.ModalWindow
import net.metrosystems.base.web.component.MSPagingNavigatorWithSizeControl
import net.metrosystems.base.web.model.VarModel
import net.metrosystems.ufm.pricemaintenance.entity.{ PMEntity, PMGlue }
import net.metrosystems.ufm.pricemaintenance.PMScreen
import net.metrosystems.base.web.component.util.MSCompSettings
import net.metrosystems.ufm.common.util.UFMUtils
import net.metrosystems.base.util.DateUtil
import net.metrosystems.base.web.RootApp
import net.metrosystems.base.web.component.label.MSCurrencyLabel
import org.apache.wicket.ajax.AjaxEventBehavior
import net.metrosystems.base.web.component.wmc.MSWebMarkupContainer
import org.apache.wicket.behavior.AttributeAppender
import net.metrosystems.ufm.common.util.storeadlinfo.entity.PromotionInfoGlue
import net.metrosystems.ufm.supplierassignment.comp.SAPromotionPanel
import net.metrosystems.ufm.common.util.ArticlePromotionEntity


class PMPanel(id: String, var artList: List[PMEntity], ms: PMScreen) extends Panel(id) {

  // Size of the page in page navigator for article list data view 
  var pageSize = 20
  /**Enable or Disable the order panel*/
  val canEdit = if (ms.isBubpToCB && ms.isFullAccess) true else false
  /**main list*/
  var masterList = ListBuffer[PMEntity]()
  /** Temp list will be used for sorting */
  var tempPmLiBuf = ListBuffer[PMEntity]()

  
  var selectedRow = 0
  // current date taken as SQL date format 
  val todayDate = DateUtil.toUtilDate(DateUtil.toSqlDate())
  var oldValidFrom: Date = null
  var oldValidTo: Date = null
  var selectedArticle: PMEntity = null

  def sortingEntities() = {
    masterList.clear()
    /**sorting the articles based on article number and added the sorting article*/
    masterList.++=:(artList.sortWith((a, b) => (a.artNr < b.artNr)))
    if (masterList.size > 1000) masterList = masterList.dropRight(1)
  } //end of sortingEntities 

  /**calling the sorting*/
  sortingEntities

  val validate = ms.validate
  val pmForm = new Form("pmForm")
  this add (pmForm)
  pmForm.setOutputMarkupId(true)

  val mainwmc = new WebMarkupContainer("Wmc")

  mainwmc.setOutputMarkupId(true)
  mainwmc.setOutputMarkupPlaceholderTag(true)
  pmForm.add(mainwmc)

  /**
   * This attribute holds the currently selected article for which the DC information is shown
   * By making it an attribute, it is possible to access it also in the DC or Store Panel
   */

  /**
   * Create Header List
   * The Header is created by adding AJAX Links to a WebMarkupContainer
   * Additionally we add the IDs of the Links to a ListMap
   * This ListMap is later used during the population of the data to decide if the column shall be visible or not
   * If the Header column is visible then the data column shall also be visible
   * and the other way round.
   */

  var linkMap = LinkedHashMap[String, MSIndicatingAjaxLink[String] with java.io.Serializable]();

  mainwmc add createIndicatingAjaxLink("sortgroupLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("artNoLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("varNoLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("bdleLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("subsysNumberLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("artDesLnk", linkMap)
//  mainwmc add createIndicatingAjaxLink("varDesLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("sortTextLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("sizeTextLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("contentBuyingBundleLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("supNoLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("supNameLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("bubpLink", linkMap)
  mainwmc add createIndicatingAjaxLink("validFromLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("validToLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("promotionLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("EditLink", linkMap)

  /* Add the model window for display in child info*/
  val childModal: MSModalWindow = new MSModalWindow("childModal")
  pmForm add childModal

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
        tempPmLiBuf.clear(); tempPmLiBuf.appendAll(masterList); masterList.clear()

        /** Sorting shall be done for any of the other columns First clear the current list*/

        var sortingAlg = this.getId() match {

          case ("sortgroupLnk") if ascendingSort => (a1: PMEntity, a2: PMEntity) => {
            if (a1.sgNr == null) true else if (a2.sgNr == null) false else if (a1.sgNr < a2.sgNr) true else false
          }
          case ("sortgroupLnk") => (a1: PMEntity, a2: PMEntity) => {
            if (a1.sgNr == null) false else if (a2.sgNr == null) true else if (a1.sgNr > a2.sgNr) true else false
          }
          
          case ("artNoLnk") if ascendingSort => (a1: PMEntity, a2: PMEntity) => if (a1.artNr < a2.artNr) true else false
          case ("artNoLnk") => (a1: PMEntity, a2: PMEntity) => if (a1.artNr > a2.artNr) true else false

          case ("artDesLnk") if ascendingSort => (a1: PMEntity, a2: PMEntity) => a1.artDesc < a2.artDesc
          case ("artDesLnk") => (a1: PMEntity, a2: PMEntity) => a1.artDesc > a2.artDesc

          case ("varNoLnk") if ascendingSort => (a1: PMEntity, a2: PMEntity) => a1.varNr < a2.varNr
          case ("varNoLnk") => (a1: PMEntity, a2: PMEntity) => a1.varNr > a2.varNr

//          case ("varDesLnk") if ascendingSort => (a1: PMEntity, a2: PMEntity) => a1.varDesc < a2.varDesc
//          case ("varDesLnk") => (a1: PMEntity, a2: PMEntity) => a1.varDesc > a2.varDesc

          case ("bdleLnk") if ascendingSort => (a1: PMEntity, a2: PMEntity) => if (a1.gebiNr < a2.gebiNr) true else false
          case ("bdleLnk") => (a1: PMEntity, a2: PMEntity) => if (a1.gebiNr > a2.gebiNr) true else false
          
          case ("subsysNumberLnk") if ascendingSort => (a1: PMEntity, a2: PMEntity) => if (a1.subSys < a2.subSys) true else false
          case ("subsysNumberLnk") => (a1: PMEntity, a2: PMEntity) => if (a1.subSys > a2.subSys) true else false
          
          case ("sortTextLnk") if ascendingSort => (a1: PMEntity, a2: PMEntity) => {
            if (a1.sorten_text == null) true else if (a2.sorten_text == null) false else if (a1.sorten_text < a2.sorten_text) true else false
          }
          case ("sortTextLnk") => (a1: PMEntity, a2: PMEntity) => {
            if (a1.sorten_text == null) false else if (a2.sorten_text == null) true else if (a1.sorten_text > a2.sorten_text) true else false
          }

          case ("sizeTextLnk") if ascendingSort => (a1: PMEntity, a2: PMEntity) => {
            if (a1.sizeText == null) true else if (a2.sizeText == null) false else if (a1.sizeText < a2.sizeText) true else false
          }
          case ("sizeTextLnk") => (a1: PMEntity, a2: PMEntity) => {
            if (a1.sizeText == null) false else if (a2.sizeText == null) true else if (a1.sizeText > a2.sizeText) true else false
          }
          case ("contentBuyingBundleLnk") if ascendingSort => (a1: PMEntity, a2: PMEntity) => if (a1.cbb < a2.cbb) true else false
          case ("contentBuyingBundleLnk") => (a1: PMEntity, a2: PMEntity) => if (a1.cbb > a2.cbb) true else false
          
          case ("supNoLnk") if ascendingSort => (a1: PMEntity, a2: PMEntity) => a1.supNo < a2.supNo
          case ("supNoLnk") => (a1: PMEntity, a2: PMEntity) => a1.supNo > a2.supNo

          case ("supNameLnk") if ascendingSort => (a1: PMEntity, a2: PMEntity) => a1.supName < a2.supName
          case ("supNameLnk") => (a1: PMEntity, a2: PMEntity) => a1.supName > a2.supName

          case ("bubpLink") if ascendingSort => (a1: PMEntity, a2: PMEntity) => a1.bubp < a2.bubp
          case ("bubpLink") => (a1: PMEntity, a2: PMEntity) => a1.bubp > a2.bubp

          case ("validFromLnk") if ascendingSort => (a1: PMEntity, a2: PMEntity) => a1.validFrom.after(a2.validFrom)
          case ("validFromLnk") => (a1: PMEntity, a2: PMEntity) => a2.validFrom.after(a1.validFrom)

          case ("validToLnk") if ascendingSort => (a1: PMEntity, a2: PMEntity) => a1.validTo.after(a2.validTo)
          case ("validToLnk") => (a1: PMEntity, a2: PMEntity) => a2.validTo.after(a1.validTo)

          case ("promotionLnk") if ascendingSort => (a1: PMEntity, a2: PMEntity) =>
            if (a1.promotion == null) false else if (a2.promotion == null) true else if (a1.promotion < a2.promotion) true else false
          case ("promotionLnk") => (a1: PMEntity, a2: PMEntity) =>
            if (a1.promotion == null) true else if (a2.promotion == null) false else if (a1.promotion > a2.promotion) true else false
            
          case _ => (a1: PMEntity, a2: PMEntity) => true
        } //end of match

        //switch sorting order so that next time sorting will be done the other way round 
        ascendingSort = !ascendingSort
        masterList.appendAll(tempPmLiBuf.sortWith(sortingAlg))

        // tell the AJAX request target to render the container anew 
        target.add(mainwmc)
        target.appendJavaScript("$('input[tabindex=1]').select();")
      } //end of onClick
    } //end of MSIndicatingAjaxLink

      //to set user preferred column in panel 
    ms.rootSession.setUserPreferedColInPanel(msiAjaxLink,id, this)
 
    msiAjaxLink.setOutputMarkupId(true)
    linkMap += (id -> msiAjaxLink)
    msiAjaxLink
  } //end of createIndicatingAjaxLink

  // To create the article list data view 
  var ldv = new ListDataProvider[PMEntity](masterList)
  lazy val modalWindow = new ModalWindow("modalPromo");

  var artListDataView = new DataView[PMEntity]("parentTable", ldv) {
    val serialVersionUID = 1L

    @Override
    def populateItem(item: Item[PMEntity]) {
      //Reassign the page size, if user changes the page size 
      var isPageChanged = false

      var itemsPerPage = getItemsPerPage
      if (pageSize != itemsPerPage) {
        isPageChanged = true
        pageSize = itemsPerPage.toInt
      } //end of page size change check.

      item.add(new AjaxEventBehavior("onclick") {
        def onEvent(target: AjaxRequestTarget) {
          selectedRow = item.getIndex() + 1
        }
      })

      /**
       * This WebMarkupContainer will hold a master record and all of the detail records
       * this is necessary if one needs to do something which shall effect a master record
       * and all its detail records e.g. even/odd colorscheme
       */
      val wmc = new RowWMC("RowWmc", item)
      wmc.setOutputMarkupId(true)
      item add wmc

      val pmEntity = item.getModelObject() 
      var isEditEnable = false
      if (pmEntity.validTo != null) {
        if (canEdit) isEditEnable = pmEntity.validTo.compareTo(todayDate) > 0
      }
      /**
       * Creating columns for the master record in the article table.
       * dummy columns are necessary, as some columns will have no values in the master record,
       * but it is needed to be able to hide and show the columns.
       */
      wmc.add(new MSLabel("sortgroup", VarModel((pmEntity.sgNr) match { case "0" => "" case _ => pmEntity.sgNr })).setVisible(linkMap.get("sortgroupLnk").get.isVisible))
      wmc.add((new MSLabel("artNr", VarModel(pmEntity.artNr))).setVisible(linkMap.get("artNoLnk").get.isVisible))
      wmc.add((new MSLabel("artDesc", VarModel(pmEntity.artDesc))).setVisible(linkMap.get("artDesLnk").get.isVisible))
      wmc.add((new MSLabel("varNr", VarModel(pmEntity.varNr))).setVisible(linkMap.get("varNoLnk").get.isVisible))
      wmc add (new MSLabel("bdle", VarModel(pmEntity.gebiNr.toString())).setVisible(linkMap.get("bdleLnk").get.isVisible))
//      wmc.add((new MSLabel("varDesc", VarModel(pmEntity.varDesc))).setVisible(linkMap.get("varDesLnk").get.isVisible))
      wmc.add(new MSLabel("subsysNumber", VarModel(if(pmEntity.subSys==0)"" else pmEntity.subSys)).setVisible(linkMap.get("subsysNumberLnk").get.isVisible))
      wmc.add(new MSLabel("sortText", VarModel(pmEntity.sorten_text)).setVisible(linkMap.get("sortTextLnk").get.isVisible))
      wmc.add(new MSLabel("sizeText", VarModel(pmEntity.sizeText)).setVisible(linkMap.get("sizeTextLnk").get.isVisible))
      wmc.add(new MSLabel("contentBuyingBundle", VarModel(pmEntity.cbb)).setVisible(linkMap.get("contentBuyingBundleLnk").get.isVisible))
      wmc.add((new MSLabel("supNo", VarModel(pmEntity.supNo))).setVisible(linkMap.get("supNoLnk").get.isVisible))
      wmc.add((new MSLabel("supName", VarModel(pmEntity.supName))).setVisible(linkMap.get("supNameLnk").get.isVisible))
      wmc.add(new MSCurrencyLabel("bubp", VarModel(pmEntity.bubp)).setVisible(linkMap.get("bubpLink").get.isVisible))
      wmc.add(new MSLabel("validFrom", VarModel(DateUtil.formatDate(pmEntity.validFrom))).setVisible(linkMap.get("validFromLnk").get.isVisible))
      val validTo = if (DateUtil.formatDate(pmEntity.validTo).equals(DateUtil.MAX_DATE)) "" else DateUtil.formatDate(pmEntity.validTo).toString()
      wmc.add(new MSLabel("validTo", VarModel(validTo)).setVisible(linkMap.get("validToLnk").get.isVisible))
      mainwmc.add(modalWindow)
     var promo=new MSCheckBox("promotion", VarModel(!pmEntity.promotion.isEmpty()))
      wmc.add(MSAjaxLink("promoDetailLink",
        (target: AjaxRequestTarget) => {
          selectedArticle = item.getModelObject()
          
          promoInfoDetails(selectedArticle.promotion,modalWindow)
          modalWindow.show(target);
        }
      ).add(promo.setVisible(linkMap.get("promotionLnk").get.isVisible)))
      
      
     /* wmc.add(new MSLabel("promotion", VarModel(pmEntity.promotion)).setVisible(linkMap.get("promotionLnk").get.isVisible))
     */ val editSettings = (MSCompSettings(() => linkMap.get("EditLink").get.isVisible()))
      val editHide = MSWebMarkupContainer("editHide")(editSettings)
      editHide.add(renderPmEditImage("pmEdit", item, isEditEnable))
      editHide.add(MSAjaxLink("pmEdit_Dis", doDisableFunc)(MSCompSettings(() => !isEditEnable, () => false)))
      wmc.add(editHide)

      item add wmc
    } //end of populateItem
  } //end of art list DataView object

 def promoInfoDetails(promoId:String, window:ModalWindow) = {
    
     window.setTitle("Promotion");
    window.setCloseButtonCallback(new ModalWindow.CloseButtonCallback() {
      def onCloseButtonClicked(target: AjaxRequestTarget) = {
        true;
      }
    });
    var promoDetail:ArticlePromotionEntity = null
    if(!promoId.isEmpty()){
     val promoDetailOption =  new PromotionInfoGlue().getArtListPromoInfo(DateUtil.today, selectedArticle.avg, false).headOption
     promoDetailOption match {
       case Some(x) => promoDetail = promoDetailOption.head
       case None => //Nothing to do
     }
      //promoDetail=mainPage.getSAReadGlue.getPromotionForOneArticle(selectedArticle)
    }
     var  panel = new PricePromotionPanel(window,"content", selectedArticle,promoDetail )
   
    window.setContent(panel)
  }  
  
  
  
  /**
   * To add the button (delete) to the DataView component column.
   */
  def renderPmEditImage(markupid: String, item: Item[PMEntity], isEditEnable: Boolean): MSAjaxLink[_] = {
    //Get the model object value and perform deep copy
    val selChild = item.getModelObject()
    val editBtn = MSAjaxLink(markupid, doOpenPmEditDialog(selChild), doErrorFunc)(MSCompSettings(() => isEditEnable, () => true))
    editBtn.add(new AttributeAppender("onclick", "this.parentNode.parentNode.parentNode.click();"));
    editBtn
  } //end of renderPmEditImage

  /**
   * To add the button (delete) to the DataView component column.
   */
  def renderPmEditDisableImage(markupid: String): MSAjaxLink[_] = {
    val editDisBtn = MSAjaxLink(markupid, doDisableFunc)(MSCompSettings(() => !ms.isBubpToCB, () => false))
    editDisBtn
  } //end of renderPmEditDisableImage

  def doOpenPmEditDialog(selEntity: PMEntity) = (target: AjaxRequestTarget) => {
    try {
      ms.removeMsg(target)
      oldValidFrom = selEntity.validFrom
      oldValidTo = selEntity.validTo
      if (selEntity.validFrom != null && selEntity.validFrom.compareTo(DateUtil.getCurrentDate()) < 0) selEntity.validFrom_=(DateUtil.getNextDayDate())
      val pmEditModal = new PMEditModalPanel(childModal.getContentId, childModal, selEntity, this, ms)
      childModal.setContent(pmEditModal)
      childModal.setInitialWidth(450)
      childModal.setInitialHeight(350)
      /* To set the focus component */
      childModal.setTitle(ms.getKeyVal("PMEditBUBPTitle"))
      target.focusComponent(pmEditModal.editBUBP)
      /* To avoid the Warning "Do you want to navigate away from this page */
      target.appendJavaScript("Wicket.Window.unloadConfirmation = false;")
      childModal.show(target)
    } catch { case e: Throwable => log.error("",e) }
  }

  /**
   * To edit the existing bubp definition
   */
  def editSelPmEnty(target: AjaxRequestTarget, editedDefEnty: PMEntity, callUpdateOnly: Boolean): Boolean = {
    var result = false
    var res = 0
    try {
      if (editedDefEnty != null) {
        if (callUpdateOnly) res = ms.getPmGlue.updateModifiedPMInfo(editedDefEnty)
        else res = ms.getPmGlue.terminateProcess(editedDefEnty)
        res match {
          case 1 => {
            log.info("price records updated successfully")
            result = true; ms.doRefresh(target)
            target.appendJavaScript("$('#parentHeaderTable > tbody:nth-of-type(" + selectedRow + ") > tr').click();")
          }
          case _ => log.info("no matching condition in editing price maintanance ")
        }
      }
    } catch {
      case e: Exception => {
        log.error("Modify the existing price maintenance failed, reason:" ,e)
      }
    } //end of try
    result
  } //end of editSelPmEnty

  val doErrorFunc = (target: AjaxRequestTarget) => { log.debug("********Error occurred in PM Screen***********") }
  val doDisableFunc = (target: AjaxRequestTarget) => { log.debug("This link is disabled") }
  /*UFM-524 Usability - Ease up screen handling by saving number of lines user-screen individual*/
  val userPreferedRows=ms.rootSession.getUserPreferedRowsInDB(this.getClass.getSimpleName)
  if(userPreferedRows!=0)pageSize=userPreferedRows
  artListDataView.setItemsPerPage(pageSize)
  artListDataView
  //end of createDataView  
  mainwmc.add(artListDataView)

  mainwmc.add(new TableClickSelectionBehavior("#parentHeaderTable"))
  mainwmc.add(new TableHighlightBehavior("#parentHeaderTable"))

  /** Adding the article list pager */
  var artListPager = new MSPagingNavigatorWithSizeControl("pager", artListDataView, linkMap.values.toList, false,
    (c: AjaxLink[String] with java.io.Serializable) => c.getId(),
    (c: AjaxLink[String]) => c.isVisible,
    (c: AjaxLink[String], s: Boolean) =>
      {
    /* When the user changes his preferences in the column selector then capture his preferences and store in map.  
     To re render the screen with same columns when user launches the screen next time.  */
     ms.rootSession.captureAndSetUserPreferenceinMap(c,s,this)
     c.setVisible(s)
    },this.getClass.getSimpleName) {
    override protected def onAjaxEvent(target: AjaxRequestTarget): Unit = {
      ms.removeMsg(target)
      super.onAjaxEvent(target)
      mainwmc.add(artListDataView)
      target add mainwmc
      // First record in the current page is treated as selected parent this is necessary to jump to first Row after changing to a new page
      target.appendJavaScript("$('input[tabindex=1]').select();")
    } //end of onAjaxEvent 
  } //end of artListPager
  mainwmc.add(artListPager)

  /** To get the OSGroupScreen object */
  def getMainPage: PMScreen = ms
}//end of PMPanel.