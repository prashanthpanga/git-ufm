package net.metrosystems.ufm.orderinfo.comp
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
import scala.collection.JavaConversions.bufferAsJavaList
import org.apache.wicket.model.IModel
import net.metrosystems.base.web.component.label.MSLabel
import net.metrosystems.base.web.model.VarModel
import net.metrosystems.base.web.component.checkbox.MSAjaxCheckBox
import net.metrosystems.base.web.component.textfield.MSRichGenTextField
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.component.MSPagingNavigatorWithSizeControl
import net.metrosystems.base.web.component.link.MSAjaxLink
import org.apache.wicket.ajax.{ AjaxEventBehavior, AjaxRequestTarget }
import org.apache.wicket.ajax.form.AjaxFormComponentUpdatingBehavior
import net.metrosystems.ufm.orderinfo.entity.StoreSearchEntity
import net.metrosystems.ufm.orderinfo.OrderInfoScreen
object StoreSearch {
  def apply(id: String, OrderInfoFilterScreen: OrderInfoFilterPanel,mainScreen:OrderInfoScreen) = {
    new StoreSearch(id, OrderInfoFilterScreen,mainScreen)
  }
}
class StoreSearch(id: String, OrderInfoFilterScreen: OrderInfoFilterPanel,mainScreen:OrderInfoScreen) extends Panel(id) {

  val _masterList = ListBuffer().++=(mainScreen.allStores)
  val tempLiBuf = ListBuffer[StoreSearchEntity]()
  val searchPageSize = 5

  def reloadStores = {
    _masterList.clear
    _masterList ++= (mainScreen.allStores)
  }

  var vSid: String = _; var vStName: String = _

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

  storeId.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    override def onUpdate(target: AjaxRequestTarget) {

    }

  })

  val storeName = new MSRichGenTextField("storeName", VarModel(vStName, vStName_=))
  storeName.setOutputMarkupId(true)
  mainWmc.add(storeName)

  storeName.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    override def onUpdate(target: AjaxRequestTarget) {

    }

  })
  /** Responds to doStSearch button of a dialog */
  val doStSearch = MSAjaxLink("doStSearch",
    (target: AjaxRequestTarget) => {
      log.debug("doStSearch clicked")
      doSearch(target);
      target.add(mainWmc)
    },
    (target: AjaxRequestTarget) => {
      log.error("Error occurred while doSt search")
    })

  mainWmc.add(doStSearch)
  def doStClear(target: AjaxRequestTarget){}

  def doSearch(target: AjaxRequestTarget) = {
    val searchStName = if (vStName != null) vStName.replace("%", "") else ""
    log.debug("vSid:" + vSid + "vStName:" + searchStName)
    tempLiBuf.clear(); tempLiBuf.appendAll(mainScreen.allStores); _masterList.clear

    if (vSid != null && !(vSid.trim().equals(""))) 
      {
      _masterList.appendAll(tempLiBuf.filter(ele => ele.id.toString().equalsIgnoreCase(vSid.trim())).sortBy(_.id))
      log.debug("selectedStore: "+_masterList)
      target.add(mainWmc)
      ajaxCBFunct(target)
      }
    if (searchStName != null && !(searchStName.trim().equals(""))) {
      _masterList.size match {
        case x if x > 0 => { _masterList.--=(_masterList.filterNot(_.name.toLowerCase.contains(searchStName.toLowerCase.trim())).sortBy(_.id)) }
        case _          => { _masterList.++=(tempLiBuf.filter(_.name.toLowerCase.contains(searchStName.trim().toLowerCase)).sortBy(_.id)) }
      }
      target.add(mainWmc)
      ajaxCBFunct(target)
    }
    if ((vSid == null || vSid.trim().equals("")) && (searchStName == null || searchStName.trim().equals(""))) 
      {
      _masterList.appendAll(tempLiBuf.sortBy(_.id))
      log.debug("selectedStoreList : "+_masterList)
      target.add(mainWmc)
      ajaxCBFunct(target)
      }
    tempLiBuf.clear();
  } //end of doSearch

  // Create table header List 
  var osgLinkMap = ListMap[String, AjaxLink[String] with java.io.Serializable]();

  //  Select all check box 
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

  //  To handle ajax links click operation 
  def createGroupIndicatingAjaxLink(id: String, linkMap: ListMap[String, AjaxLink[String] with java.io.Serializable], classType: Class[_]) = {
    var ascendingSort = true
    val result = new MSIndicatingAjaxSortLink[String](id, classType) with java.io.Serializable {
      def onClick(target: AjaxRequestTarget) {
        tempLiBuf.clear(); tempLiBuf.appendAll(_masterList)
        _masterList.clear
        var sortingAlg = this.getId() match {
          case ("stIdLink") if ascendingSort => (a1: StoreSearchEntity, a2: StoreSearchEntity) => if (a1.id < a2.id) true else false
          case ("stIdLink") => (a1: StoreSearchEntity, a2: StoreSearchEntity) => if (a1.id > a2.id) true else false
          case ("stNameLink") if ascendingSort => (a1: StoreSearchEntity, a2: StoreSearchEntity) => a1.name < a2.name
          case ("stNameLink") => (a1: StoreSearchEntity, a2: StoreSearchEntity) => a1.name > a2.name
          case _ => (a1: StoreSearchEntity, a2: StoreSearchEntity) => true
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

  //To set the selected stores, in table
  def getSelectedStoresMasterList() = {
    val selStIdLi = (OrderInfoFilterScreen.filterEnty.selStId.split(",").map(_.toInt)).toList
    _masterList.foreach(omStSeachEnty => if (selStIdLi.contains(omStSeachEnty.id)) omStSeachEnty.isSelected_=(true))
    _masterList
  }

  def setSelectAllStatus = () => {
    //  If all are selected select all check box has to be selected 
    _masterList.filterNot(_.isSelected).headOption match { case Some(x) => isAllSelected = false; case None => isAllSelected = true }
  }

  // Data provider and Data view for the table 
  var groupLdv = new ListDataProvider[StoreSearchEntity](getSelectedStoresMasterList)
  var dataView = prepareGroupDataView(groupLdv)

  mainWmc.add(dataView)

  //   To handle the page navigation for the table 
  var storePager = new MSPagingNavigatorWithSizeControl("stSearchPager", dataView, null, true, null, null, null)
  mainWmc.add(storePager)

  mainWmc.add(new TableClickSelectionBehavior("#stSearchTable"))
  mainWmc.add(new TableHighlightBehavior("#stSearchTable"))

  val ajaxCBFunct = (target: AjaxRequestTarget) => {
    OrderInfoFilterScreen.doSetSelSts(getSelectedStores)    
    target.add(OrderInfoFilterScreen.stIdCompWmc)    
     OrderInfoFilterScreen.doSetSelStHids(getSelectedStoresHId)
  }

  /**
   * To get the DataView object based on the given ListDataProvider
   */
  def prepareGroupDataView(ldv: ListDataProvider[StoreSearchEntity]): DataView[StoreSearchEntity] = {
    var dataView = new DataView[StoreSearchEntity]("stTable", ldv) {
      val serialVersionUID = 1L

      @Override
      def populateItem(item: Item[StoreSearchEntity]) {
        val wmc = new RowWMC("rowWmc", item)
        val stSearchEnty = item.getModelObject()
        item add wmc

        //Wicket binding and column binding value object  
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
  def getMSLabel[T](wid: String, model: IModel[T], entity: StoreSearchEntity): MSLabel[T] = {
    var msLbl = new MSLabel[T](wid, model)
    msLbl
  } //getMSLabel

  def loadTempData = {
    val ent1 = StoreSearchEntity(1,1, "stname1", true)
    val ent2 = StoreSearchEntity(2,2, "stname2", true)
    val ent3 = StoreSearchEntity(3,3, "stname3", true)
    _masterList.appendAll(List(ent1, ent2, ent3))
  }

  def getSelectedStores: List[Int] = _masterList.filter(_.isSelected).map(_.id).toList
def getSelectedStoresHId: List[Int] = _masterList.filter(_.isSelected).map(_.hid).toList
}
