package net.metrosystems.ufm.palfactor.comp

import java.lang.Override
import java.util.Date
import scala.annotation.serializable
import scala.collection.JavaConversions.bufferAsJavaList
import scala.collection.mutable.ListBuffer
import scala.collection.mutable.ListMap
import org.apache.wicket.ajax.markup.html.AjaxLink
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.markup.html.panel.Panel
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.markup.repeater.data.DataView
import org.apache.wicket.markup.repeater.data.ListDataProvider
import org.apache.wicket.markup.repeater.Item
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.behavior.TableClickSelectionBehavior
import net.metrosystems.base.web.behavior.TableHighlightBehavior
import net.metrosystems.base.web.component.label.MSLabel
import net.metrosystems.base.web.component.link.{ MSAjaxLink, MSIndicatingAjaxLink }
import net.metrosystems.base.web.component.textfield.MSRichGenTextField
import net.metrosystems.base.web.component.wmc.RowWMC
import net.metrosystems.base.web.component.MSModalWindow
import net.metrosystems.base.web.component.MSPagingNavigatorWithSizeControl
import net.metrosystems.base.web.model.VarModel
import net.metrosystems.base.web.component.util.MSCompSettings
import net.metrosystems.ufm.common.util.UFMUtils
import net.metrosystems.base.util.DateUtil
import net.metrosystems.base.web.RootApp
import net.metrosystems.base.web.component.label.MSCurrencyLabel
import org.apache.wicket.ajax.AjaxEventBehavior
import net.metrosystems.base.web.component.wmc.MSWebMarkupContainer
import net.metrosystems.ufm.palfactor.PalFactorScreen
import net.metrosystems.ufm.palfactor.entity.PalFactorEntity
import org.apache.wicket.ajax.form.AjaxFormComponentUpdatingBehavior
import net.metrosystems.ufm.palfactor.entity.PalFactorEntity
import scala.collection.mutable.LinkedHashMap
import org.apache.wicket.markup.ComponentTag

class PalFactorPanel(id: String, var artList: List[PalFactorEntity], ms: PalFactorScreen) extends Panel(id) {
  // Size of the page in page navigator for article list data view 
  var pageSize = 30
  var masterList = ListBuffer[PalFactorEntity]()
  /** Temp list will be used for sorting */
  var tempPmLiBuf = ListBuffer[PalFactorEntity]()
  
  def sortingEntities() = {
    masterList.clear()
    /**sorting the articles based on article number and added the sorting article*/
   masterList.++=:(artList.sortWith((a, b) => (
        if (a.artNr < b.artNr) {true} else {if (a.artNr > b.artNr){false}else{
          if (a.varNr < b.varNr) {true} else {if (a.varNr > b.varNr){false}else{
        	  if (a.gebiNr < b.gebiNr) {true} else {if (a.gebiNr > b.gebiNr){false}else{
        	    if (a.suppNo < b.suppNo) {true} else {if (a.suppNo > b.suppNo){false}else{true}}
        	  }}
          }}
        }}
        )))
    if (masterList.size > 1000) masterList = masterList.dropRight(1)
  } //end of sortingEntities 
  /**calling the sorting*/
  sortingEntities

  var selectedRow: PalFactorEntity = null
  
  val validate = ms.validate
  val pfForm = new Form("pfForm")
  this add (pfForm)
  pfForm.setOutputMarkupId(true)

  val mainwmc = new WebMarkupContainer("Wmc")

  mainwmc.setOutputMarkupId(true)
  mainwmc.setOutputMarkupPlaceholderTag(true)
  pfForm.add(mainwmc)

  var linkMap = LinkedHashMap[String, MSIndicatingAjaxLink[String] with java.io.Serializable]();

  mainwmc add createIndicatingAjaxLink("sortgroupLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("artNoLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("varNoLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("bdleLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("subsysNumberLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("artDesLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("sortTextLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("sizeTextLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("contentBuyingBundleLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("supNoLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("supNameLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("pfLink", linkMap)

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

          case ("sortgroupLnk") if ascendingSort => (a1: PalFactorEntity, a2: PalFactorEntity) => {
            if (a1.sgNr == null) true else if (a2.sgNr == null) false else if (a1.sgNr < a2.sgNr) true else false
          }
          case ("sortgroupLnk") => (a1: PalFactorEntity, a2: PalFactorEntity) => {
            if (a1.sgNr == null) false else if (a2.sgNr == null) true else if (a1.sgNr > a2.sgNr) true else false
          }

          case ("artNoLnk") if ascendingSort => (a1: PalFactorEntity, a2: PalFactorEntity) => if (a1.artNr < a2.artNr) true else false
          case ("artNoLnk") => (a1: PalFactorEntity, a2: PalFactorEntity) => if (a1.artNr > a2.artNr) true else false

          case ("artDesLnk") if ascendingSort => (a1: PalFactorEntity, a2: PalFactorEntity) => a1.artDesc < a2.artDesc
          case ("artDesLnk") => (a1: PalFactorEntity, a2: PalFactorEntity) => a1.artDesc > a2.artDesc

          case ("varNoLnk") if ascendingSort => (a1: PalFactorEntity, a2: PalFactorEntity) => a1.varNr < a2.varNr
          case ("varNoLnk") => (a1: PalFactorEntity, a2: PalFactorEntity) => a1.varNr > a2.varNr

          //          case ("varDesLnk") if ascendingSort => (a1: PalFactorEntity, a2: PalFactorEntity) => a1.varDesc < a2.varDesc
          //          case ("varDesLnk") => (a1: PalFactorEntity, a2: PalFactorEntity) => a1.varDesc > a2.varDesc

          case ("bdleLnk") if ascendingSort => (a1: PalFactorEntity, a2: PalFactorEntity) => if (a1.gebiNr < a2.gebiNr) true else false
          case ("bdleLnk") => (a1: PalFactorEntity, a2: PalFactorEntity) => if (a1.gebiNr > a2.gebiNr) true else false

          case ("subsysNumberLnk") if ascendingSort => (a1: PalFactorEntity, a2: PalFactorEntity) => if (a1.subSys < a2.subSys) true else false
          case ("subsysNumberLnk") => (a1: PalFactorEntity, a2: PalFactorEntity) => if (a1.subSys > a2.subSys) true else false

          case ("sortTextLnk") if ascendingSort => (a1: PalFactorEntity, a2: PalFactorEntity) => {
            if (a1.sorten_text == null) true else if (a2.sorten_text == null) false else if (a1.sorten_text < a2.sorten_text) true else false
          }
          case ("sortTextLnk") => (a1: PalFactorEntity, a2: PalFactorEntity) => {
            if (a1.sorten_text == null) false else if (a2.sorten_text == null) true else if (a1.sorten_text > a2.sorten_text) true else false
          }

          case ("sizeTextLnk") if ascendingSort => (a1: PalFactorEntity, a2: PalFactorEntity) => {
            if (a1.sizeText == null) true else if (a2.sizeText == null) false else if (a1.sizeText < a2.sizeText) true else false
          }
          case ("sizeTextLnk") => (a1: PalFactorEntity, a2: PalFactorEntity) => {
            if (a1.sizeText == null) false else if (a2.sizeText == null) true else if (a1.sizeText > a2.sizeText) true else false
          }
          case ("contentBuyingBundleLnk") if ascendingSort => (a1: PalFactorEntity, a2: PalFactorEntity) => if (a1.cbb < a2.cbb) true else false
          case ("contentBuyingBundleLnk") => (a1: PalFactorEntity, a2: PalFactorEntity) => if (a1.cbb > a2.cbb) true else false

          case ("pfLink") if ascendingSort => (a1: PalFactorEntity, a2: PalFactorEntity) => a1.palFactor < a2.palFactor
          case ("pfLink") => (a1: PalFactorEntity, a2: PalFactorEntity) => a1.palFactor > a2.palFactor

          case ("supNoLnk") if ascendingSort => (a1: PalFactorEntity, a2: PalFactorEntity) => a1.suppNo < a2.suppNo
          case ("supNoLnk") => (a1: PalFactorEntity, a2: PalFactorEntity) => a1.suppNo > a2.suppNo

          case ("supNameLnk") if ascendingSort => (a1: PalFactorEntity, a2: PalFactorEntity) => a1.suppName < a2.suppName
          case ("supNameLnk") => (a1: PalFactorEntity, a2: PalFactorEntity) => a1.suppName > a2.suppName

          case _ => (a1: PalFactorEntity, a2: PalFactorEntity) => true
        } //end of match

        //switch sorting order so that next time sorting will be done the other way round 
        ascendingSort = !ascendingSort
        masterList.appendAll(tempPmLiBuf.sortWith(sortingAlg))

        // tell the AJAX request target to render the container anew 
        target.add(mainwmc)
      } //end of onClick
    } //end of MSIndicatingAjaxLink

      //to set user preferred column in panel 
    ms.rootSession.setUserPreferedColInPanel(msiAjaxLink,id, this)
     
    msiAjaxLink.setOutputMarkupId(true)
    linkMap += (id -> msiAjaxLink)
    msiAjaxLink
  } //end of createIndicatingAjaxLink

  // To create the article list data view 
  var ldv = new ListDataProvider[PalFactorEntity](masterList)

  var artListDataView = new DataView[PalFactorEntity]("parentTable", ldv) {
    val serialVersionUID = 1L

    @Override
    def populateItem(item: Item[PalFactorEntity]) {
      //Reassign the page size, if user changes the page size 
      var isPageChanged = false

      item.add(new AjaxEventBehavior("onclick") {
        def onEvent(target: AjaxRequestTarget) {
          selectedRow = item.getModelObject()
          var selection = item.getModelObject()
          /*
           * Edit button works based on supplier 
           * if supplier not present it's disabled 
           * otherwise enabled*/
          if ((selection.suppNo ne null) && (!selection.suppNo.isEmpty()))
            ms.btnPanel.isEditEnabled = true
          else ms.btnPanel.isEditEnabled = false
          if (selectedRow.isUFMValue) {
            ms.btnPanel.isDeleteEnabled = true
          } else {
            ms.btnPanel.isDeleteEnabled = false
          }
          //          target.add(mainwmc)
          target.add(ms.btnPanel.wmc)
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

      val pfEntity = item.getModelObject()

      /**
       * Creating columns for the master record in the article table.
       * dummy columns are necessary, as some columns will have no values in the master record,
       * but it is needed to be able to hide and show the columns.
       */
      wmc.add(new MSLabel("sortgroup", VarModel((pfEntity.sgNr) match { case "0" => "" case _ => pfEntity.sgNr })).setVisible(linkMap.get("sortgroupLnk").get.isVisible))
      wmc.add((new MSLabel("artNr", VarModel(pfEntity.artNr))).setVisible(linkMap.get("artNoLnk").get.isVisible))
      wmc.add((new MSLabel("varNr", VarModel(pfEntity.varNr))).setVisible(linkMap.get("varNoLnk").get.isVisible))
      wmc add ((new MSLabel("bdle", VarModel(pfEntity.gebiNr.toString())).setVisible(linkMap.get("bdleLnk").get.isVisible)))
      wmc.add(new MSLabel("subsysNumber", VarModel(if(pfEntity.subSys==0)"" else pfEntity.subSys)).setVisible(linkMap.get("subsysNumberLnk").get.isVisible))
      wmc.add((new MSLabel("artDesc", VarModel(pfEntity.artDesc))).setVisible(linkMap.get("artDesLnk").get.isVisible))
      wmc.add(new MSLabel("sortText", VarModel(pfEntity.sorten_text)).setVisible(linkMap.get("sortTextLnk").get.isVisible))
      wmc.add(new MSLabel("sizeText", VarModel(pfEntity.sizeText)).setVisible(linkMap.get("sizeTextLnk").get.isVisible))
      wmc.add(new MSLabel("contentBuyingBundle", VarModel(pfEntity.cbb)).setVisible(linkMap.get("contentBuyingBundleLnk").get.isVisible))
      wmc.add((new MSLabel("supNo", VarModel(pfEntity.suppNo))).setVisible(linkMap.get("supNoLnk").get.isVisible))
      wmc.add((new MSLabel("supName", VarModel(pfEntity.suppName))).setVisible(linkMap.get("supNameLnk").get.isVisible))
      wmc.add((new MSLabel("palFactor", VarModel(pfEntity.palFactor))).setVisible(linkMap.get("supNameLnk").get.isVisible))

  
      item add wmc
    } //end of populateItem
  } //end of art list DataView object
   /*UFM-524 Usability - Ease up screen handling by saving number of lines user-screen individual*/
  val userPreferedRows=ms.rootSession.getUserPreferedRowsInDB(this.getClass.getSimpleName)
  if(userPreferedRows!=0)pageSize=userPreferedRows
  artListDataView.setItemsPerPage(pageSize)
  mainwmc.add(new TableClickSelectionBehavior("#parentHeaderTable"))
  mainwmc.add(new TableHighlightBehavior("#parentHeaderTable"))

  mainwmc.add(artListDataView)
  mainwmc add new MSPagingNavigatorWithSizeControl("pager", artListDataView, linkMap.values.toList, false, 
      (c: AjaxLink[String] with java.io.Serializable) => c.asInstanceOf[MSIndicatingAjaxLink[String]].getMarkup().get(2).asInstanceOf[ComponentTag].getAttribute("key"),
      (c: AjaxLink[String]) => c.isVisible, 
      (c: AjaxLink[String], s: Boolean) => 
         {
          /* When the user changes his preferences in the column selector then capture his preferences and store in map.  
            To re render the screen with same columns when user launches the screen next time.*/  
      ms.rootSession.captureAndSetUserPreferenceinMap(c,s,this)
      c.setVisible(s)
    },this.getClass.getSimpleName) 
  val modal: MSModalWindow = new MSModalWindow("modal")
  pfForm add modal

  def onEdit(target: AjaxRequestTarget) = {
            val modalpanel = new PalFactorModalPanel(modal.getContentId, modal, PalFactorPanel.this, true)
        modal.setContent(modalpanel)
        modal.setInitialWidth(400)
        modal.setInitialHeight(250)
        modal.setTitle(ms.getKeyVal("maintenance.paletFactor.edit.windowName"))

        /* To set the focus component - you can only modify the DC name*/
        target.appendJavaScript("Wicket.Window.unloadConfirmation = false;");
        modal.show(target)
        target.add(mainwmc)

  }
 def getScreen = ms 
}