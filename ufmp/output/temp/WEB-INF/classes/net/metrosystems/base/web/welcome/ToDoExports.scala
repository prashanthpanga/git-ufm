package net.metrosystems.base.web.welcome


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
import net.metrosystems.base.web.welcome.entity.ToDoProjExpEntity
import net.metrosystems.base.web.welcome.entity.ToDoProjExpGlue
import net.metrosystems.base.web.component.link.MSAjaxLink
import org.apache.wicket.request.mapper.parameter.PageParameters
import net.metrosystems.ufm.stockassignment.StockAssignmentScreen
import net.metrosystems.base.web.RootAppConstants
import java.util.Date
import net.metrosystems.base.web.session.RootSession
import net.metrosystems.ufm.stockassignment.entity.StockAssignFilterEntity
import net.metrosystems.ufm.stockassignment.entity.StockAssignFilterGlue
import scala.collection.mutable.HashMap
import net.metrosystems.base.web.RootApp
import net.metrosystems.ufm.stockassignment.entity.StockAssignParamEntity
import net.metrosystems.ufm.supplierassignment.SAScreen
import net.metrosystems.ufm.common.masterdata.AssortmentEntity

class ToDoExports(id: String,  masterList: ListBuffer[ToDoProjExpEntity], mainPage: Welcome) extends Panel(id) {

  /** Size of the page in page navigator for store order transfer list data view */
  var pageSize = 10
  val _masterList: ListBuffer[ToDoProjExpEntity] = new ListBuffer()
  val projDelDayDcMap = new HashMap[Int, List[StockAssignFilterEntity]]

  /** Temp list will be used for sorting */
  var tempToDoProjLiBuf = ListBuffer[ToDoProjExpEntity]()
  val rootSession = getSession().asInstanceOf[RootSession]
  val dateFormat = rootSession.dateFormat
  val orderDate = new Date()
  var isAutoExpAllowed: Boolean = _
  var pushThrough:Boolean = _
  

  def sortingEntites() {    
    _masterList.clear
    _masterList.++=:(masterList.sortWith((a, b) => (a.expStatus.toInt < b.expStatus.toInt)))
  }
  sortingEntites
  
   val assrtdbList: List[AssortmentEntity] = rootSession.userAssortments
   .filter( ele => ele.assortType == RootAppConstants.BBXD || ele.assortType == RootAppConstants.BBXDAUTO || ele.assortType == RootAppConstants.BBXDDSD||ele.assortType == RootAppConstants.DSD)

  val assortStasList =   rootSession.userAssortments.filter { ele => ele.assortType == RootAppConstants.STAS }
   
  val toDoExportsForm = new Form("toDoExportsForm")
  add(toDoExportsForm)
  toDoExportsForm.setOutputMarkupId(true)

  val mainwmc = new WebMarkupContainer("mainwmc")
  mainwmc.setOutputMarkupId(true)
  toDoExportsForm.add(mainwmc)

  var toDoProjExpEntity: ToDoProjExpEntity = null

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

  mainwmc add createIndicatingAjaxLink("proNameLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("puarLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("flwLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("dcLLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("preCOTLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("portLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("delDayLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("positionsLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("expStatusLnk", linkMap)

  def createIndicatingAjaxLink(id: String, linkMap: LinkedHashMap[String, AjaxLink[String] with java.io.Serializable]) = {
    var ascendingSort = true
    /** A new Link is being created with the sorting mechanism inside the onClick method */
    val msiAjaxLink = new MSIndicatingAjaxLink[String](id) with java.io.Serializable {

      def onClick(target: AjaxRequestTarget) {

        /** Clear the master list */

       // masterList.++=(_masterList.toList)
        tempToDoProjLiBuf.clear(); tempToDoProjLiBuf.appendAll(_masterList.toList); _masterList.clear()

        var sortingAlg = this.getId() match {

          case ("proNameLnk") if ascendingSort => (a1: ToDoProjExpEntity, a2: ToDoProjExpEntity) => if (a1.assortment < a2.assortment) true else false
          case ("proNameLnk") => (a1: ToDoProjExpEntity, a2: ToDoProjExpEntity) => if (a1.assortment > a2.assortment) true else false

          case ("puarLnk") if ascendingSort => (a1: ToDoProjExpEntity, a2: ToDoProjExpEntity) => if (a1.puar < a2.puar) true else false
          case ("puarLnk") => (a1: ToDoProjExpEntity, a2: ToDoProjExpEntity) => if (a1.puar > a2.puar) true else false

          case ("flwLnk") if ascendingSort => (a1: ToDoProjExpEntity, a2: ToDoProjExpEntity) => if (a1.flowType < a2.flowType) true else false
          case ("flwLnk") => (a1: ToDoProjExpEntity, a2: ToDoProjExpEntity) => if (a1.flowType > a2.flowType) true else false

          case ("dcLLnk") if ascendingSort => (a1: ToDoProjExpEntity, a2: ToDoProjExpEntity) => if (a1.dc == null) true else if (a2.dc == null) false else if (a1.dc < a2.dc) true else false
          case ("dcLLnk") => (a1: ToDoProjExpEntity, a2: ToDoProjExpEntity) => if (a1.dc == null) true else if (a2.dc == null) false else if (a1.dc > a2.dc) true else false

          case ("preCOTLnk") if ascendingSort => (a1: ToDoProjExpEntity, a2: ToDoProjExpEntity) => if (a1.cot < a2.cot) true else false
          case ("preCOTLnk") => (a1: ToDoProjExpEntity, a2: ToDoProjExpEntity) => if (a1.cot > a2.cot) true else false

          case ("portLnk") if ascendingSort => (a1: ToDoProjExpEntity, a2: ToDoProjExpEntity) => if (a1.port == null) true else if (a2.port == null) false else if (a1.port < a2.port) true else false
          case ("portLnk") => (a1: ToDoProjExpEntity, a2: ToDoProjExpEntity) => if (a1.port == null) true else if (a2.port == null) false else if (a1.port > a2.port) true else false

          case ("delDayLnk") if ascendingSort => (a1: ToDoProjExpEntity, a2: ToDoProjExpEntity) => a1.delDay.after(a2.delDay)
          case ("delDayLnk") => (a1: ToDoProjExpEntity, a2: ToDoProjExpEntity) => a2.delDay.after(a1.delDay)

          case ("positionsLnk") if ascendingSort => (a1: ToDoProjExpEntity, a2: ToDoProjExpEntity) => if (a1.positions < a2.positions) true else false
          case ("positionsLnk") => (a1: ToDoProjExpEntity, a2: ToDoProjExpEntity) => if (a1.positions > a2.positions) true else false

          case ("expStatusLnk") => (a1: ToDoProjExpEntity, a2: ToDoProjExpEntity) => true

          case _ => (a1: ToDoProjExpEntity, a2: ToDoProjExpEntity) => true
        } //end of match

        /** switch sorting order so that next time sorting will be done the other way round */

        ascendingSort = !ascendingSort
        _masterList.appendAll(tempToDoProjLiBuf.sortWith(sortingAlg))
        
        mainwmc.addOrReplace(projectListDataView)

        /** tell the AJAX request target to render the container anew */
        target.add(mainwmc)
        target.appendJavaScript("$('input[tabindex=1]').select();")
      } //end of onClick
    } //end of MSIndicatingAjaxLink

    //to set user preferred column in panel 
    mainPage.rootSession.setUserPreferedColInPanel(msiAjaxLink, id, this)

    msiAjaxLink.setOutputMarkupId(true)
    linkMap += (id -> msiAjaxLink)
    msiAjaxLink
  } //end of createIndicatingAjaxLink

  /** To create the article list data view */
  var ldv = new ListDataProvider[ToDoProjExpEntity](_masterList)

  var projectListDataView = new DataView[ToDoProjExpEntity]("sotListDataView", ldv) {
    val serialVersionUID = 1L
    //add(new setTabFocusOnLoad())

    @Override
    def populateItem(item: Item[ToDoProjExpEntity]) {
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

      val toDOExportEnty = item.getModelObject()

      /** Here we get each required field from toDOExportEnty and add to wmc*/

      wmc.add(MSAjaxLink("callSAorSTOCPanel", (target: AjaxRequestTarget) => { doShowSAOrSTASScreen(toDOExportEnty) })
        .add(new MSLabel("assort", VarModel(toDOExportEnty.assortment)).setVisible(linkMap.get("proNameLnk").get.isVisible)))

      wmc.add(new MSLabel("puar", VarModel(toDOExportEnty.puar)).setVisible(linkMap.get("puarLnk").get.isVisible))

      wmc.add(new MSLabel("flow", VarModel(toDOExportEnty.flowType)).setVisible(linkMap.get("flwLnk").get.isVisible))
      wmc.add(new MSLabel("dc", VarModel(toDOExportEnty.dc)).setVisible(linkMap.get("dcLLnk").get.isVisible))

      wmc.add(new MSLabel("cot", VarModel(toDOExportEnty.cot)).setVisible(linkMap.get("preCOTLnk").get.isVisible))
      wmc.add(new MSLabel("port", VarModel(if (toDOExportEnty.isAutoExpAllowed == true) toDOExportEnty.port else "")).setVisible(linkMap.get("portLnk").get.isVisible))
	  	  
      wmc.add(new MSLabel("delDay", VarModel(DateUtil.formatDate(toDOExportEnty.delDay))).setVisible(linkMap.get("delDayLnk").get.isVisible))
      wmc.add(new MSLabel("positions", VarModel(toDOExportEnty.positions)).setVisible(linkMap.get("positionsLnk").get.isVisible))

      val trafficLightGap = new TrafficLight("taffLight", getSignalCodeForQuantityGap(toDOExportEnty.expStatus))
      trafficLightGap.setOutputMarkupId(true)
      wmc.add(trafficLightGap.setVisible(linkMap.get("expStatusLnk").get.isVisible))
      item add wmc
    } //end of populateItem
  } //end of sot list DataView object
	/*UFM-524 Usability - Ease up screen handling by saving number of lines user-screen individual*/
  val userPreferedRows=mainPage.rootSession.getUserPreferedRowsInDB(this.getClass.getSimpleName)
  if(userPreferedRows!=0)pageSize=userPreferedRows
  projectListDataView.setItemsPerPage(pageSize)

  def doShowSAOrSTASScreen(toDOExportEnty: ToDoProjExpEntity) {
    val submitParameters: PageParameters = new PageParameters
    submitParameters.set("pid", toDOExportEnty.projecktId.toString())
    submitParameters.set("asrt", if (toDOExportEnty.assortment == null) "" else toDOExportEnty.assortment)
    submitParameters.set("od", dateFormat format orderDate toString)
    submitParameters.set("ddsid", DateUtil.formatDate(toDOExportEnty.delDay))
    submitParameters.set("cut", toDOExportEnty.cutOffTime)
    submitParameters.set("awq", false)
    submitParameters.set("swq", false)
    submitParameters.set("qg", "")
    
    toDOExportEnty.flowType match {
      case "CS" =>
        assortStasList.foreach { ele  => if(ele.assrtName == toDOExportEnty.assortment){isAutoExpAllowed = ele.isAutoExpAllowed;pushThrough = ele.pushThrough } }    
       
        submitParameters.set("paramPUAR", toDOExportEnty.puar)
        submitParameters.set("isFromfilter", "true")
        submitParameters.set("dc", toDOExportEnty.dc)
        submitParameters.set("isAutoExp", isAutoExpAllowed)
		submitParameters.set("pushthrough", pushThrough)
        val filterDataList = getFilterData(toDOExportEnty.projecktId.toInt)
        if (filterDataList != null && filterDataList.size > 0) { projDelDayDcMap.put(filterDataList(0).projektID, filterDataList) }
        submitParameters.set("deldaydc", getDeliveryDayDC(toDOExportEnty.projecktId.toInt, orderDate, DateUtil.formatDate(toDOExportEnty.delDay).toString()))
        val stockAssignParamEnty = StockAssignParamEntity(toDOExportEnty.puar, toDOExportEnty.projecktId.toInt, toDOExportEnty.assortment, toDOExportEnty.dc.toString())
        stockAssignParamEnty.orderDay = orderDate; stockAssignParamEnty.deliveryDaySID = DateUtil.formatDate(toDOExportEnty.delDay).toString()
        stockAssignParamEnty.cutOffTime = toDOExportEnty.cutOffTime
        rootSession.setAttribute("UserAssortment", stockAssignParamEnty)
        mainPage.setResponsePage(classOf[StockAssignmentScreen], submitParameters)
        //BackToSTAS
        rootSession.stockAssignmentSearchCriteria=submitParameters
      case "BBxD" =>
        val selProOption = assrtdbList.filter(elePro => elePro.projektID.equals(toDOExportEnty.projecktId.toInt)).headOption
        selProOption match {
          case Some(x) =>
            submitParameters.set("periodFrom", if (x.validFrom == null) "" else dateFormat format x.validFrom toString)
            submitParameters.set("periodTo", if (x.validUntil == null) "" else dateFormat format x.validUntil toString)
            submitParameters.set("status", if (x.status == null) "" else x.status)
            submitParameters.set("assortType", x.assortType)
            submitParameters.set("isSplitAllowed", x.isSplitAllowed)
          case None =>
        }
        submitParameters.set("stgrpname",  "")
        submitParameters.set("puar", toDOExportEnty.puar)
        submitParameters.set("isDashBoard", "true")
        submitParameters.set("isFromFilter", "true")
        submitParameters.set("dddc", "")
        mainPage.setResponsePage(classOf[SAScreen], submitParameters)
      case _ =>
    }

  }

  //end of createDataView  
  mainwmc.add(projectListDataView)
  mainwmc.add(new TableClickSelectionBehavior("#pageList1"))
  mainwmc.add(new TableHighlightBehavior("#pageList1"))

  /** Adding the sot list pager */
  var sotListPager = new MSPagingNavigatorWithSizeControl("pager", projectListDataView, linkMap.values.toList, false,
    (c: AjaxLink[String] with java.io.Serializable) => c.getId(),
    (c: AjaxLink[String]) => c.isVisible(), (c: AjaxLink[String], s: Boolean) => {
      /* When the user changes his preferences in the column selector then capture his preferences and store in map.  
    To re render the screen with same columns when user launches the screen next time.*/
      mainPage.rootSession.captureAndSetUserPreferenceinMap(c, s, this)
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
   * To get the delivery day dc.
   */
  def getDeliveryDayDC(projecktId: Int, orderDay: Date, deliveryDaySID: String): String = {
    var result = ""
    try {
      val filterEntyOptionLi = projDelDayDcMap.get(projecktId)
      if (filterEntyOptionLi != None) {
        var filterEntyLi = filterEntyOptionLi.get
        val li = filterEntyLi.filter(ele => {
          ele.projektID == projecktId &&
            DateUtil.isSameDay(ele.orderDay, orderDay) &&
            DateUtil.isSameDay(ele.deliveryDaySID, DateUtil.getDate(deliveryDaySID))
        })
        if (li.size > 0) result = dateFormat format li(0).deliveryDayDC toString
      } //end of none check.
    } catch {
      case _: Throwable => { log.debug("Unable to get the delivery day dc") }
    }
    result
  } //end of getDeliveryDayDC

  /**
   *  Returns a list of stock assign entities
   */
  def getFilterData(intProduktid: Int, cutOffTime: String = "1+2"): List[StockAssignFilterEntity] = {
    new StockAssignFilterGlue().loadAll(RootAppConstants.STAS, DateUtil.toSqlDate(), intProduktid, cutOffTime)
  }

  /**
   * For any initialization operations.
   */
  def doInitialize = {
    if (_masterList.size > 0) {
      toDoProjExpEntity = _masterList.head
    }
  }

  /**
   * To get the traffic light signal related code to the quantity gap.
   */
  def getSignalCodeForQuantityGap(param: String): Byte = param match {
    case "1" => 2 //red
    case "2" => 8 //yellow
    case _ => 1 //green
  }

}

