package net.metrosystems.ufm.storeordertransfer.comp

import net.metrosystems.ufm.storeordertransfer.StOrdTransferScreen
import net.metrosystems.ufm.storeordertransfer.entity.StOrdTransEntity
import scala.collection.JavaConversions.bufferAsJavaList
import scala.collection.mutable.{ ListBuffer, ListMap, LinkedHashMap }
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.ajax.markup.html.AjaxLink
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.markup.html.panel.Panel
import org.apache.wicket.markup.repeater.Item
import org.apache.wicket.markup.repeater.data.{ DataView, ListDataProvider }
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.behavior.{ TableClickSelectionBehavior, TableHighlightBehavior, setTabFocusOnLoad }
import net.metrosystems.base.web.component.label.MSLabel
import net.metrosystems.base.web.component.link.MSIndicatingAjaxLink
import net.metrosystems.base.web.component.wmc.RowWMC
import net.metrosystems.base.web.model.VarModel
import net.metrosystems.base.web.component.MSPagingNavigatorWithSizeControl
import net.metrosystems.base.util.DateUtil
import net.metrosystems.base.web.component.image.TrafficLight

class StOrdTransPanel(id: String, var masterList: List[StOrdTransEntity], mainPage: StOrdTransferScreen) extends Panel(id) {

  /** Size of the page in page navigator for store order transfer list data view */
  var pageSize = 20
  val _masterList: ListBuffer[StOrdTransEntity] = new ListBuffer()
  /**sorting the store order transfer panel based on store id*/
  def sortingEntites() {
    _masterList.clear
  _masterList.++=:(masterList.sortWith((a, b) => (a.sid < b.sid)))
  }
  sortingEntites
  val stOrdTransferForm = new Form("stOrdTransferForm")
  add(stOrdTransferForm)
  stOrdTransferForm.setOutputMarkupId(true)

  val mainwmc = new WebMarkupContainer("mainwmc")

  mainwmc.setOutputMarkupId(true)
  stOrdTransferForm.add(mainwmc)

  var Selectedsot: StOrdTransEntity = null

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

  var linkMap = LinkedHashMap[String, AjaxLink[String] with java.io.Serializable]();

  mainwmc add createIndicatingAjaxLink("sidLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("storeNameLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("cutOffTime1Lnk", linkMap)
  mainwmc add createIndicatingAjaxLink("savedCutOffTime1Lnk", linkMap)
  mainwmc add createIndicatingAjaxLink("boxInfoLnk1", linkMap)
  mainwmc add createIndicatingAjaxLink("cutOffTime2Lnk", linkMap)
  mainwmc add createIndicatingAjaxLink("savedCutOffTime2Lnk", linkMap)
  mainwmc add createIndicatingAjaxLink("boxInfoLnk2", linkMap)
  mainwmc add createIndicatingAjaxLink("storeImpCot1CheckLnk1", linkMap)
  mainwmc add createIndicatingAjaxLink("storeImpCot2CheckLnk2", linkMap)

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
        masterList = Nil; masterList.++=(_masterList.toList)
        _masterList.clear()

        var sortingAlg = this.getId() match {

          case ("sidLnk") if ascendingSort => (a1: StOrdTransEntity, a2: StOrdTransEntity) => if (a1.sid < a2.sid) true else false
          case ("sidLnk") => (a1: StOrdTransEntity, a2: StOrdTransEntity) => if (a1.sid > a2.sid) true else false

          case ("storeNameLnk") if ascendingSort => (a1: StOrdTransEntity, a2: StOrdTransEntity) => if (a1.storeName < a2.storeName) true else false
          case ("storeNameLnk") => (a1: StOrdTransEntity, a2: StOrdTransEntity) => if (a1.storeName > a2.storeName) true else false

          case ("cutOffTime1Lnk") if ascendingSort => (a1: StOrdTransEntity, a2: StOrdTransEntity) => {
            if (!a1.cutOffTime1.equals("")) { if (a1.cutOffTime1 < a2.cutOffTime1) true else false } else false
          }
          case ("cutOffTime1Lnk") => (a1: StOrdTransEntity, a2: StOrdTransEntity) => {
            if (!a1.cutOffTime1.equals("")) { if (a1.cutOffTime1 > a2.cutOffTime1) true else false } else false
          }
          case ("savedCutOffTime1Lnk") if ascendingSort => (a1: StOrdTransEntity, a2: StOrdTransEntity) => {
            if (!a1.savedCutOffTime1.equals("")) { if (a1.savedCutOffTime1 < a2.savedCutOffTime1) true else false } else false
          }
          case ("savedCutOffTime1Lnk") => (a1: StOrdTransEntity, a2: StOrdTransEntity) => {
            if (!a1.savedCutOffTime1.equals("")) { if (a1.savedCutOffTime1 > a2.savedCutOffTime1) true else false } else false
          }

          case ("cutOffTime2Lnk") if ascendingSort => (a1: StOrdTransEntity, a2: StOrdTransEntity) => {
            if (!a1.cutOffTime2.equals("")) { if (a1.cutOffTime2 < a2.cutOffTime2) true else false } else false
          }
          case ("cutOffTime2Lnk") => (a1: StOrdTransEntity, a2: StOrdTransEntity) => {
            if (!a1.cutOffTime2.equals("")) { if (a1.cutOffTime2 > a2.cutOffTime2) true else false } else false
          }
          case ("savedCutOffTime2Lnk") if ascendingSort => (a1: StOrdTransEntity, a2: StOrdTransEntity) => {
            if (!a1.savedCutOffTime2.equals("")) { if (a1.savedCutOffTime2 < a2.savedCutOffTime2) true else false } else false
          }
          case ("savedCutOffTime2Lnk") => (a1: StOrdTransEntity, a2: StOrdTransEntity) => {
            if (!a1.savedCutOffTime2.equals("")) { if (a1.savedCutOffTime2 > a2.savedCutOffTime2) true else false } else false
          }

          case ("boxInfoLnk1") if ascendingSort => (a1: StOrdTransEntity, a2: StOrdTransEntity) => if (a1.box1 > 0) { if (a1.box1 < a2.box1) true else false } else false
          case ("boxInfoLnk1") => (a1: StOrdTransEntity, a2: StOrdTransEntity) => if (a1.box1 > 0) { if (a1.box1 > a2.box1) true else false } else false

          case ("boxInfoLnk2") if ascendingSort => (a1: StOrdTransEntity, a2: StOrdTransEntity) => if (a1.box2 > 0) { if (a1.box2 < a2.box2) true else false } else false
          case ("boxInfoLnk2") => (a1: StOrdTransEntity, a2: StOrdTransEntity) => if (a1.box2 > 0) { if (a1.box2 > a2.box2) true else false } else false
          
          case ("storeImpCot1CheckLnk1")=>(a1: StOrdTransEntity, a2: StOrdTransEntity) => true      
          case ("storeImpCot2CheckLnk2") =>(a1: StOrdTransEntity, a2: StOrdTransEntity) => true
          case _ => (a1: StOrdTransEntity, a2: StOrdTransEntity) => true
        } //end of match

        /** switch sorting order so that next time sorting will be done the other way round */
        ascendingSort = !ascendingSort
        _masterList.appendAll(masterList.sortWith(sortingAlg))

        /** now add/replace the data view anew and by doing this the newly created sorted list will be taken. */
        mainwmc.addOrReplace(sotListDataView)

        /** tell the AJAX request target to render the container anew */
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

  /** To create the article list data view */
  var ldv = new ListDataProvider[StOrdTransEntity](_masterList)

  var sotListDataView = new DataView[StOrdTransEntity]("sotListDataView", ldv) {
    val serialVersionUID = 1L
    add(new setTabFocusOnLoad())
    /** This method populates each record if data is available for the specified criteria in filter panel*/
    @Override
    def populateItem(item: Item[StOrdTransEntity]) {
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

      val sotEntity = item.getModelObject()
      /** Here we get each required field from sotEntity and add to wmc*/
      wmc.add(new MSLabel("sid", VarModel(sotEntity.sid)).setVisible(linkMap.get("sidLnk").get.isVisible))
      wmc.add(new MSLabel("storeName", VarModel(sotEntity.storeName)).setVisible(linkMap.get("storeNameLnk").get.isVisible))
      //Query point view , we get only one date, it may cut off time 1 or 2 depends on cut off time flag
      wmc.add(new MSLabel("cutOffTime1", VarModel(sotEntity.cutOffTime1 )).setVisible(linkMap.get("cutOffTime1Lnk").get.isVisible))
      wmc.add(new MSLabel("savedCutOffTime1", VarModel(sotEntity.savedCutOffTime1 )).setVisible(linkMap.get("savedCutOffTime1Lnk").get.isVisible))
      var boxInfo1: String = if (sotEntity.box1 != 0) sotEntity.box1.toString() else ""
      wmc.add(new MSLabel("boxInfo1", VarModel(boxInfo1)).setVisible(linkMap.get("boxInfoLnk1").get.isVisible))

      wmc.add(new MSLabel("cutOffTime2", VarModel(sotEntity.cutOffTime2)).setVisible(linkMap.get("cutOffTime2Lnk").get.isVisible))
      wmc.add(new MSLabel("savedCutOffTime2", VarModel(sotEntity.savedCutOffTime2 )).setVisible(linkMap.get("savedCutOffTime2Lnk").get.isVisible))
      var boxInfo2: String = if (sotEntity.box2 != 0) sotEntity.box2.toString() else ""
      wmc.add(new MSLabel("boxInfo2", VarModel(boxInfo2)).setVisible(linkMap.get("boxInfoLnk2").get.isVisible))
        val trafficLightGap = new TrafficLight("taffLight", getSignalCodeForQuantityGap(sotEntity.storeImpCot1Check))
      trafficLightGap.setOutputMarkupId(true)
      wmc.add(trafficLightGap.setVisible(linkMap.get("storeImpCot1CheckLnk1").get.isVisible))
      
      val trafficLightGap2 = new TrafficLight("taffLight2", getSignalCodeForQuantityGap(sotEntity.storeImpCot2Check))
      trafficLightGap.setOutputMarkupId(true)
      wmc.add(trafficLightGap2.setVisible(linkMap.get("storeImpCot2CheckLnk2").get.isVisible))

      
      
   /*   wmc.add(new MSLabel("storeImpCot1CheckID", VarModel(sotEntity.storeImpCot1Check )).setVisible(linkMap.get("storeImpCot1CheckLnk1").get.isVisible))
      wmc.add(new MSLabel("storeImpCot2CheckID", VarModel(sotEntity.storeImpCot2Check )).setVisible(linkMap.get("storeImpCot2CheckLnk2").get.isVisible))
*/
      item add wmc
    } //end of populateItem
  } //end of sot list DataView object
    /*UFM-524 Usability - Ease up screen handling by saving number of lines user-screen individual*/
  val userPreferedRows=mainPage.rootSession.getUserPreferedRowsInDB(this.getClass.getSimpleName)
  if(userPreferedRows!=0)pageSize=userPreferedRows
  sotListDataView.setItemsPerPage(pageSize)
  sotListDataView

  //end of createDataView  
  mainwmc.add(sotListDataView)
//  mainwmc.add(new TableClickSelectionBehavior("#pageList", "", "$(this).select();"))
  mainwmc.add(new TableClickSelectionBehavior("#pageList"))
  mainwmc.add(new TableHighlightBehavior("#pageList"))

  /** Adding the sot list pager */
  var sotListPager = new MSPagingNavigatorWithSizeControl("pager", sotListDataView, linkMap.values.toList, false,
    (c: AjaxLink[String] with java.io.Serializable) => c.getId(),
    (c: AjaxLink[String]) => c.isVisible(), (c: AjaxLink[String], s: Boolean) =>{
     /* When the user changes his preferences in the column selector then capture his preferences and store in map.  
    To re render the screen with same columns when user launches the screen next time.*/  
     mainPage.rootSession.captureAndSetUserPreferenceinMap(c,s,this)
     c.setVisible(s)
    },this.getClass.getSimpleName) {

    override protected def onAjaxEvent(target: AjaxRequestTarget): Unit = {
      super.onAjaxEvent(target)
      doInitialize
      target add mainwmc
      // First record in the current page is treated as selected parent
      // this is necessary to jump to first Row after changing to a new page
      target.appendJavaScript("$('input[tabindex=1]').select();")
    } //end of onAjaxEvent 
  }
  mainwmc.add(sotListPager)

  /**
   * For any initialization operations.
   */
  def doInitialize = {
    if (_masterList.size > 0) {
      Selectedsot = _masterList.head
    } //end of size check.
  } //end of doInitialize
  
  
   /**
   * To get the traffic light signal related code to the quantity gap.
   */
  def getSignalCodeForQuantityGap(param: Boolean): Byte = if (param) 1 else 2

}