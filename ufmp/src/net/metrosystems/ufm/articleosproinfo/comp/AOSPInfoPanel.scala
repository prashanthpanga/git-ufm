package net.metrosystems.ufm.articleosproinfo.comp

import scala.collection.JavaConversions.bufferAsJavaList
import org.apache.wicket.markup.html.panel.Panel
import scala.collection.mutable.{ ListBuffer, ListMap }
import net.metrosystems.ufm.articleosproinfo.entity.AOSPInfoEntity
import net.metrosystems.base.web.component.wmc.RowWMC
import org.apache.wicket.markup.repeater.data.{ DataView, ListDataProvider }
import org.apache.wicket.ajax.AjaxRequestTarget
import net.metrosystems.base.web.component.MSPagingNavigatorWithSizeControl
import org.apache.wicket.ajax.markup.html.AjaxLink
import org.apache.wicket.markup.repeater.Item
import net.metrosystems.base.web.component.label.MSLabel
import net.metrosystems.base.web.model.VarModel
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.markup.html.form.Form
import net.metrosystems.base.web.component.link.MSIndicatingAjaxLink
import net.metrosystems.base.web.component.MSModalWindow
import net.metrosystems.ufm.articleosproinfo.AOSPInfoScreen
import net.metrosystems.base.web.behavior.TableHighlightBehavior
import net.metrosystems.base.web.behavior.TableClickSelectionBehavior
import org.apache.wicket.markup.ComponentTag
import scala.collection.mutable.LinkedHashMap

class AOSPInfoPanel(id: String, var artList: List[AOSPInfoEntity], ms: AOSPInfoScreen) extends Panel(id) {
  /** To capture the page number of Article list data view pager */ 
  var currArtListPage = 1
  /** Size of the page in page navigator for article list data view */ 
  var pageSize = 20
  /**main list*/
  var masterList = ListBuffer[AOSPInfoEntity]()
  /** Temp list will be used for sorting */
  var tempLiBuf = ListBuffer[AOSPInfoEntity]()

  def sortingEntities() = {
    masterList.clear()
    /**sorting the articles based on article number and added the sorting article*/
    masterList.++=:(artList)
   // masterList.++=:(artList.sortWith((a, b) => (a.artNr < b.artNr)))
  } //end of sortingEntities
  /**calling the sorting*/
  sortingEntities

  val asopForm = new Form("asopForm")
  this add (asopForm)
  asopForm.setOutputMarkupId(true)

  val mainwmc = new WebMarkupContainer("Wmc")

  mainwmc.setOutputMarkupId(true)
  mainwmc.setOutputMarkupPlaceholderTag(true)
  asopForm.add(mainwmc)

  /**
   * Create Header List
   * The Header is created by adding AJAX Links to a WebMarkupContainer
   * Additionally we add the IDs of the Links to a ListMap
   * This ListMap is later used during the population of the data to decide if the column shall be visible or not
   * If the Header column is visible then the data column shall also be visible
   * and the other way round.
   */

  var linkMap = LinkedHashMap[String, MSIndicatingAjaxLink[String] with java.io.Serializable]();

  mainwmc add createIndicatingAjaxLink("sortNoLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("artNoLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("varNoLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("bdleLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("subsysLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("artDescLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("sortTextLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("sizeTextLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("cbbLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("asrtLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("asrtValidLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("OSLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("OSValidLnk", linkMap)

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
        tempLiBuf.clear(); tempLiBuf.appendAll(masterList); masterList.clear()

        /** Sorting shall be done for any of the other columns First clear the current list*/

        var sortingAlg = this.getId() match {

          case ("sortNoLnk") if ascendingSort => (a1: AOSPInfoEntity, a2: AOSPInfoEntity) => if (a1.sg_no < a2.sg_no) true else false
          case ("sortNoLnk") => (a1: AOSPInfoEntity, a2: AOSPInfoEntity) => if (a1.sg_no > a2.sg_no) true else false
          case ("artNoLnk") if ascendingSort => (a1: AOSPInfoEntity, a2: AOSPInfoEntity) => if (a1.artNr < a2.artNr) true else false
          case ("artNoLnk") => (a1: AOSPInfoEntity, a2: AOSPInfoEntity) => if (a1.artNr > a2.artNr) true else false
          case ("varNoLnk") if ascendingSort => (a1: AOSPInfoEntity, a2: AOSPInfoEntity) => a1.varNr < a2.varNr
          case ("varNoLnk") => (a1: AOSPInfoEntity, a2: AOSPInfoEntity) => a1.varNr > a2.varNr
          case ("bdleLnk") if ascendingSort => (a1: AOSPInfoEntity, a2: AOSPInfoEntity) => a1.bdleNr < a2.bdleNr
          case ("bdleLnk") => (a1: AOSPInfoEntity, a2: AOSPInfoEntity) => a1.bdleNr > a2.bdleNr
          case ("subsysLnk") if ascendingSort => (a1: AOSPInfoEntity, a2: AOSPInfoEntity) => a1.subSysNo < a2.subSysNo
          case ("subsysLnk") => (a1: AOSPInfoEntity, a2: AOSPInfoEntity) => a1.subSysNo > a2.subSysNo

          case ("artDescLnk") if ascendingSort => (a1: AOSPInfoEntity, a2: AOSPInfoEntity) => a1.art_desc < a2.art_desc
          case ("artDescLnk") => (a1: AOSPInfoEntity, a2: AOSPInfoEntity) => a1.art_desc > a2.art_desc
          case ("sortTextLnk") if ascendingSort => (a1: AOSPInfoEntity, a2: AOSPInfoEntity) => a1.sort_text < a2.sort_text
          case ("sortTextLnk") => (a1: AOSPInfoEntity, a2: AOSPInfoEntity) => a1.sort_text > a2.sort_text
          case ("sizeTextLnk") if ascendingSort => (a1: AOSPInfoEntity, a2: AOSPInfoEntity) =>            
             if (a1.size_text == null) false else if (a2.size_text == null) true else if (a1.size_text < a2.size_text) true else false
          case ("sizeTextLnk") => (a1: AOSPInfoEntity, a2: AOSPInfoEntity) =>           
              if (a1.size_text == null) true else if (a2.size_text == null) false else if (a1.size_text > a2.size_text) true else false			
		 case ("cbbLnk") if ascendingSort => (a1: AOSPInfoEntity, a2: AOSPInfoEntity) => a1.cbb < a2.cbb
          case ("cbbLnk") => (a1: AOSPInfoEntity, a2: AOSPInfoEntity) => a1.cbb > a2.cbb
          
          case ("asrtLnk") if ascendingSort => (a1: AOSPInfoEntity, a2: AOSPInfoEntity) => 
             if (a1.project == null) false else if (a2.project == null) true else if (a1.project < a2.project) true else false
          case ("asrtLnk") => (a1: AOSPInfoEntity, a2: AOSPInfoEntity) => 
            if (a1.project == null) true else if (a2.project == null) false else if (a1.project < a2.project) true else false 

          case ("asrtValidLnk") if ascendingSort => (a1: AOSPInfoEntity, a2: AOSPInfoEntity) => 
            if (a1.proValidFrom == null) false else if (a2.proValidFrom == null) true else if (a1.proValidFrom.after(a2.proValidFrom)) true else false
          case ("asrtValidLnk") => (a1: AOSPInfoEntity, a2: AOSPInfoEntity) => 
           if (a1.proValidFrom == null) true else if (a2.proValidFrom == null) false else if (a2.proValidFrom.after(a1.proValidFrom)) true else false 
          
          case ("OSLnk") if ascendingSort => (a1: AOSPInfoEntity, a2: AOSPInfoEntity) => 
              if (a1.OSGroup == null) false else if (a2.OSGroup == null) true else if (a1.OSGroup < a2.OSGroup) true else false
          case ("OSLnk") => (a1: AOSPInfoEntity, a2: AOSPInfoEntity) =>
             if (a1.OSGroup == null) true else if (a2.OSGroup == null) false else if (a1.OSGroup > a2.OSGroup) true else false 

          case ("OSValidLnk") if ascendingSort => (a1: AOSPInfoEntity, a2: AOSPInfoEntity) => 
            if (a1.OSValidFrom == null) false else if (a2.OSValidFrom == null) true else if (a1.OSValidFrom.after(a2.OSValidFrom)) true else false
          case ("OSValidLnk") => (a1: AOSPInfoEntity, a2: AOSPInfoEntity) => 
             if (a1.OSValidFrom == null) true else if (a2.OSValidFrom == null) false else if (a2.OSValidFrom.after(a1.OSValidFrom)) true else false

          case _ => (a1: AOSPInfoEntity, a2: AOSPInfoEntity) => true
        } //end of match

        /** Switch sorting order so that next time sorting will be done the other way round */ 
        ascendingSort = !ascendingSort
        masterList.appendAll(tempLiBuf.sortWith(sortingAlg))
        /** Tell the AJAX request target to render the container anew */ 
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

  /** To create the article list data view*/ 
  var ldv = new ListDataProvider[AOSPInfoEntity](masterList)

  var artListDataView = new DataView[AOSPInfoEntity]("parentTable", ldv) {

    val serialVersionUID = 1L
    var orderSchema = ""
    @Override
    def populateItem(item: Item[AOSPInfoEntity]) {
      /**Reassign the page size, if user changes the page size*/ 
      var isPageChanged = false

      var itemsPerPage = getItemsPerPage
      if (pageSize != itemsPerPage) {
        isPageChanged = true
        pageSize = itemsPerPage.toInt
      } //end of page size change check.

      /**
       * This WebMarkupContainer will hold a master record and all of the detail records
       * this is necessary if one needs to do something which shall effect a master record
       * and all its detail records e.g. even/odd colorscheme
       */
      val wmc = new RowWMC("RowWmc", item)
      wmc.setOutputMarkupId(true)
      item add wmc

      val artInfoEntity = item.getModelObject()
      /**
       * Creating columns for the master record in the article table.
       * dummy columns are necessary, as some columns will have no values in the master record,
       * but it is needed to be able to hide and show the columns.
       */
      orderSchema = if (artInfoEntity.orderSchema != null) artInfoEntity.orderSchema else ""
      wmc.add((new MSLabel("sortNo", VarModel(if(artInfoEntity.sg_no != 0)artInfoEntity.sg_no else ""))).setVisible(linkMap.get("sortNoLnk").get.isVisible))
      wmc.add((new MSLabel("artNr", VarModel(artInfoEntity.artNr))).setVisible(linkMap.get("artNoLnk").get.isVisible))
      wmc.add((new MSLabel("varNr", VarModel(artInfoEntity.varNr))).setVisible(linkMap.get("varNoLnk").get.isVisible))
      wmc.add((new MSLabel("bdleNr", VarModel(artInfoEntity.bdleNr))).setVisible(linkMap.get("bdleLnk").get.isVisible))
      wmc.add((new MSLabel("artSubSysNo", VarModel(if(artInfoEntity.subSysNo==0)"" else artInfoEntity.subSysNo ))).setVisible(linkMap.get("subsysLnk").get.isVisible))

      wmc.add((new MSLabel("artDesc", VarModel(artInfoEntity.art_desc))).setVisible(linkMap.get("artDescLnk").get.isVisible))
      wmc.add((new MSLabel("artSort", VarModel(artInfoEntity.sort_text))).setVisible(linkMap.get("sortTextLnk").get.isVisible))
      wmc.add((new MSLabel("artSize", VarModel(artInfoEntity.size_text))).setVisible(linkMap.get("sizeTextLnk").get.isVisible))
      wmc.add((new MSLabel("cbb", VarModel(artInfoEntity.cbb))).setVisible(linkMap.get("cbbLnk").get.isVisible))
      
      wmc.add((new MSLabel("assortName", VarModel(artInfoEntity.project))).setVisible(linkMap.get("asrtLnk").get.isVisible))
      val proAndProArtValidity = if(!artInfoEntity.projectValidity.equals("") || !artInfoEntity.proArtValidity.equals(""))artInfoEntity.projectValidity + "/ " + artInfoEntity.proArtValidity else ""
      wmc.add((new MSLabel("assortValidity", VarModel(proAndProArtValidity))).setVisible(linkMap.get("asrtValidLnk").get.isVisible))
      wmc.add((new MSLabel("osGroup", VarModel(artInfoEntity.OSGroup + " / " + orderSchema))).setVisible(linkMap.get("OSLnk").get.isVisible))
       val OSAndOSArtValidity = if(!artInfoEntity.OSGroupValidity.equals("") || !artInfoEntity.OSArtValidity.equals(""))artInfoEntity.OSGroupValidity + "/ " + artInfoEntity.OSArtValidity else ""
      wmc.add(new MSLabel("osValidity", VarModel(OSAndOSArtValidity)).setVisible(linkMap.get("OSValidLnk").get.isVisible))
      item add wmc
    } //end of populateItem
  } //end of art list DataView object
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
	(c: AjaxLink[String] with java.io.Serializable) => 
		c.asInstanceOf[MSIndicatingAjaxLink[String]].getMarkup().get(2).asInstanceOf[ComponentTag].getAttribute("key"),
    (c: AjaxLink[String]) => c.isVisible,
    (c: AjaxLink[String], s: Boolean) => {
     /* When the user changes his preferences in the column selector then capture his preferences and store in map.  
     To re render the screen with same columns when user launches the screen next time.  */
     ms.rootSession.captureAndSetUserPreferenceinMap(c,s,this)
     c.setVisible(s)
    },this.getClass.getSimpleName) {


    override protected def onAjaxEvent(target: AjaxRequestTarget): Unit = {
      super.onAjaxEvent(target)
      mainwmc.add(artListDataView)
      target add mainwmc
      // First record in the current page is treated as selected parent this is necessary to jump to first Row after changing to a new page
      target.appendJavaScript("$('input[tabindex=1]').select();")
    } //end of onAjaxEvent 
  } //end of artListPager
  mainwmc.add(artListPager)

}