package net.metrosystems.ufm.ordermaintenance.comp

import scala.annotation.serializable
import org.apache.wicket.markup.html.panel.Panel
import net.metrosystems.ufm.ordermaintenance.OMFilterPanel
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.markup.html.form.Form
import net.metrosystems.base.web.component.wmc.RowWMC
import net.metrosystems.base.web.behavior.TableHighlightBehavior
import net.metrosystems.base.web.component.link.MSIndicatingAjaxSortLink
import org.apache.wicket.markup.repeater.data.DataView
import org.apache.wicket.ajax.AjaxRequestTarget
import net.metrosystems.base.web.behavior.TableClickSelectionBehavior
import org.apache.wicket.markup.repeater.data.ListDataProvider
import org.apache.wicket.markup.repeater.Item
import scala.collection.mutable.ListMap
import org.apache.wicket.ajax.markup.html.AjaxLink
import org.apache.wicket.ajax.AjaxEventBehavior
import scala.collection.mutable.ListBuffer
import net.metrosystems.ufm.ordermaintenance.entity.OMStoreSearchEntity
import scala.collection.JavaConversions.bufferAsJavaList
import org.apache.wicket.model.IModel
import net.metrosystems.base.web.component.label.MSLabel
import net.metrosystems.ufm.orderschema.entity.OSGroupEntity
import net.metrosystems.base.web.model.VarModel
import net.metrosystems.base.web.component.checkbox.MSAjaxCheckBox
import net.metrosystems.base.web.component.textfield.MSRichGenTextField
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.component.MSPagingNavigatorWithSizeControl
import net.metrosystems.base.web.component.link.MSAjaxLink

object OMStoreSearch {
  def apply(id: String, omFilterPanel: OMFilterPanel) = {
    new OMStoreSearch(id, omFilterPanel)
  }
}

@serializable
class OMStoreSearch(id: String, omFilterPanel: OMFilterPanel) extends Panel(id) {
  
  val _masterList = ListBuffer().++=(omFilterPanel.getAllStores)
  val tempLiBuf   = ListBuffer[OMStoreSearchEntity]()
  val searchPageSize = 5
  
  def reloadStores = {
    _masterList.clear
    _masterList ++=(omFilterPanel.getAllStores)
  }
  
  var vSid:String = _ ; var vStName:String = _
  
  val form = new Form("StoreSearchForm")
  form.setOutputMarkupId(true)
  add(form)

  val mainWmc = new WebMarkupContainer("mainwmc")
  mainWmc.setOutputMarkupId(true)
  mainWmc.setOutputMarkupPlaceholderTag(true)
  form.add(mainWmc)
  
  val storeId = new MSRichGenTextField("storeId", VarModel(vSid, vSid_=))
  storeId.setOutputMarkupId(true)
  mainWmc.add(storeId)
  
  val storeName = new MSRichGenTextField("storeName", VarModel(vStName, vStName_=))
  storeName.setOutputMarkupId(true)
  mainWmc.add(storeName)

  /** Responds to doStSearch button of a dialog */
  val doStSearch = MSAjaxLink("doStSearch",
    (target: AjaxRequestTarget) => {
      log.debug("doStSearch clicked")
      doSearch; target.add(mainWmc)
    },
    (target: AjaxRequestTarget) => {
      log.error("Error occurred while doSt search")
    })

  mainWmc.add(doStSearch)
  
  def doSearch() = {
    val searchStName =  if(vStName != null) vStName.replace("%", "") else ""
    log.debug("vSid:" + vSid + "    vStName:" + searchStName)
    tempLiBuf.clear(); tempLiBuf.appendAll(omFilterPanel.getAllStores); _masterList.clear
    
    if (vSid != null && !(vSid.trim().equals(""))) _masterList.appendAll(tempLiBuf.filter(ele => ele.id.toString().equalsIgnoreCase(vSid.trim())).sortBy(_.id).sortBy(_.id))
    if (searchStName != null && !(searchStName.trim().equals(""))) {
      _masterList.size match {
        case x if x > 0 => { _masterList.--=(_masterList.filterNot(_.name.toLowerCase.contains(searchStName.toLowerCase.trim())).sortBy(_.id)) }
        case _ => { _masterList.++=(tempLiBuf.filter(_.name.toLowerCase.contains(searchStName.trim().toLowerCase)).sortBy(_.id)) }
      }
    }
    
    if((vSid == null || vSid.trim().equals("")) && (searchStName == null || searchStName.trim().equals(""))) _masterList.appendAll(tempLiBuf.sortBy(_.id))
    tempLiBuf.clear();
  }//end of doSearch
  
  /* Create table header List */
  var osgLinkMap = ListMap[String, AjaxLink[String] with java.io.Serializable]();
  
  /* Select all check box */
  var isAllSelected = false
  MSAjaxCheckBox("selAllStores", VarModel(isAllSelected,
    (bool: Boolean) => {
      isAllSelected_=(bool);
      _masterList.foreach(_.isSelected_=(isAllSelected))
    }),
    (target: AjaxRequestTarget) => {
      target add mainWmc
      ajaxCBFunct(target)
    },
    mainWmc)
  
  
  mainWmc add createGroupIndicatingAjaxLink("stIdLink", osgLinkMap, classOf[Int])
  mainWmc add createGroupIndicatingAjaxLink("stNameLink", osgLinkMap, classOf[Int])

  /* To handle ajax links click operation */
  def createGroupIndicatingAjaxLink(id: String, linkMap: ListMap[String, AjaxLink[String] with java.io.Serializable], classType: Class[_]) = {
    var ascendingSort = true
    val result = new MSIndicatingAjaxSortLink[String](id, classType) with java.io.Serializable {
      def onClick(target: AjaxRequestTarget) {
        tempLiBuf.clear(); tempLiBuf.appendAll(_masterList)
        _masterList.clear
        var sortingAlg = this.getId() match {
          case ("stIdLink") if ascendingSort => (a1: OMStoreSearchEntity, a2: OMStoreSearchEntity) => if (a1.id < a2.id) true else false   
          case ("stIdLink") => (a1: OMStoreSearchEntity, a2: OMStoreSearchEntity) => if (a1.id > a2.id) true else false 
          case ("stNameLink") if ascendingSort => (a1: OMStoreSearchEntity, a2: OMStoreSearchEntity) => a1.name < a2.name
          case ("stNameLink") => (a1: OMStoreSearchEntity, a2: OMStoreSearchEntity) => a1.name > a2.name
          case _ => (a1: OMStoreSearchEntity, a2: OMStoreSearchEntity) => true
        } //end of match	    

        ascendingSort = !ascendingSort
        _masterList.appendAll(tempLiBuf.sortWith(sortingAlg))
        target.add(mainWmc)
      } //end of onClick
    } //end of MSIndicatingAjaxSortLink
    result.setOutputMarkupId(true)
    linkMap += (id -> result)
    result
  } //end of createIndicatingAjaxLink
  
  /* To set the selected stores, in table*/
 def getSelectedStoresMasterList(isFromFlt: Boolean = false, isFrmFilter: Boolean = false) = {
    val selStIdLi = (omFilterPanel.filterEnty.selStId.split(",").map(_.toInt)).toList
    if (omFilterPanel.filterEnty.isNewDist && omFilterPanel.filterEnty.getDistributionKey) {
      if (isFromFlt) {
        omFilterPanel.doSetSelSts(omFilterPanel.mainpage.allStores.map(_.id).map(_.toString()).toList)
        val selStLi = (omFilterPanel.filterEnty.selStId.split(",").map(_.toInt)).toList
        val res = _masterList.filter(ele => selStLi.contains(ele.id))
        res.foreach(omStSeachEnty => if (selStIdLi.contains(omStSeachEnty.id)) omStSeachEnty.isSelected_=(true) else omStSeachEnty.isSelected_=(false))
        omFilterPanel.filterEnty.selStId_=(selStIdLi.mkString(","))
        _masterList.clear()
        _masterList ++= res

      } else if (isFrmFilter) {
        _masterList.foreach(omStSeachEnty => if (selStIdLi.contains(omStSeachEnty.id)) omStSeachEnty.isSelected_=(true) else omStSeachEnty.isSelected_=(false))
        _masterList
      } else {
        val res = _masterList.filter(ele => selStIdLi.contains(ele.id))
        res.foreach(omStSeachEnty => if (selStIdLi.contains(omStSeachEnty.id)) omStSeachEnty.isSelected_=(true) else omStSeachEnty.isSelected_=(false))
        _masterList.clear()
        _masterList ++= res
      }
    } else {
      _masterList.foreach(omStSeachEnty => if (selStIdLi.contains(omStSeachEnty.id)) omStSeachEnty.isSelected_=(true) else omStSeachEnty.isSelected_=(false))
      _masterList
    }
  }

  def setSelectAllStatus = () => {
    /* If all are selected select all check box has to be selected */
    if (omFilterPanel.filterEnty.isNewDist && omFilterPanel.filterEnty.getDistributionKey) {
      if(omFilterPanel.isFromForm){
        _masterList.filterNot(_.isSelected).headOption match { case Some(x) => isAllSelected = false; case None => isAllSelected = true }
      }else{
      val selStIdLi = (omFilterPanel.filterEnty.selStId.split(",").map(_.toInt)).toList
      val res = _masterList.filter(ele => selStIdLi.contains(ele.id))
      res.foreach(omStSeachEnty => if (selStIdLi.contains(omStSeachEnty.id)) omStSeachEnty.isSelected_=(true) else omStSeachEnty.isSelected_=(false))
      res.filterNot(_.isSelected).headOption match { case Some(x) => isAllSelected = false; case None => isAllSelected = true }
      }
    } else
      _masterList.filterNot(_.isSelected).headOption match { case Some(x) => isAllSelected = false; case None => isAllSelected = true }
  } 

  /* Data provider and Data view for the table */
  var groupLdv = new ListDataProvider[OMStoreSearchEntity](getSelectedStoresMasterList(isFromFlt = omFilterPanel.isFromForm))
  var dataView = prepareGroupDataView(groupLdv)

  mainWmc.add(dataView)
  
   /* To handle the page navigation for the table */
  var storePager = new MSPagingNavigatorWithSizeControl("stSearchPager", dataView, null, true, null, null, null)
  mainWmc.add(storePager)

  mainWmc.add(new TableClickSelectionBehavior("#stSearchTable"))
  mainWmc.add(new TableHighlightBehavior("#stSearchTable"))

  val ajaxCBFunct = (target: AjaxRequestTarget) => {
    omFilterPanel.doSetSelSts(getSelectedStores)
    target.add(omFilterPanel.stIdCompWmc)
  }
  
  /**
   * To get the DataView object based on the given ListDataProvider
   */
  def prepareGroupDataView(ldv: ListDataProvider[OMStoreSearchEntity]): DataView[OMStoreSearchEntity] = {
    var dataView = new DataView[OMStoreSearchEntity]("stTable", ldv) {
      val serialVersionUID = 1L

      @Override
      def populateItem(item: Item[OMStoreSearchEntity]) {
        val wmc = new RowWMC("rowWmc", item)
        val stSearchEnty = item.getModelObject()
        item add wmc

        /* Wicket binding and column binding value object */
        val cbSelect = MSAjaxCheckBox("stSelect", VarModel(stSearchEnty.isSelected, stSearchEnty.isSelected_=), ajaxCBFunct, wmc)
        var lblOSGId = getMSLabel("stId", VarModel(stSearchEnty.id), stSearchEnty) //disID
        var lblOSGName = getMSLabel("stName", VarModel(stSearchEnty.name), stSearchEnty)
        wmc.add(lblOSGId.setVisible(osgLinkMap.get("stIdLink").get.isVisible))
        wmc.add(lblOSGName.setVisible(osgLinkMap.get("stNameLink").get.isVisible))

      }
    } //end of DataView

    dataView setItemsPerPage (searchPageSize)
    dataView
  } //end of creating a DataView 
  
  
  /** To get the getMSLabel */
  def getMSLabel[T](wid: String, model: IModel[T], entity: OMStoreSearchEntity): MSLabel[T] = {
    var msLbl = new MSLabel[T](wid, model) 
    msLbl
  } //getMSLabel
  
  
  def loadTempData = {
    val ent1 = OMStoreSearchEntity(1, "stname1", true)
    val ent2 = OMStoreSearchEntity(2, "stname2", true)
    val ent3 = OMStoreSearchEntity(3, "stname3", true)
    _masterList.appendAll(List(ent1, ent2, ent3))
  }
  
  def getSelectedStores:List[String] = _masterList.filter(_.isSelected).map(_.id.toString()).toList
} //end of OMSDStoreSearch