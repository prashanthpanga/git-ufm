package net.metrosystems.ufm.supplierassignment.comp

import net.metrosystems.ufm.supplierassignment.entity.SAAddStOrdGlue
import net.metrosystems.base.util.UFMLogger.log
import org.apache.wicket.model.ResourceModel
import net.metrosystems.base.web.component.MSModalWindow
import net.metrosystems.base.web.component.wmc.MSWebMarkupContainer
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.ajax.form.AjaxFormValidatingBehavior
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.markup.html.panel.Panel
import net.metrosystems.base.web.component.util.MSCompSettings
import net.metrosystems.ufm.supplierassignment.entity.SAAddStOrdRsltEntity
import net.metrosystems.base.web.component.wmc.RowWMC
import org.apache.wicket.ajax.markup.html.form.AjaxSubmitLink
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.markup.repeater.data.DataView
import org.apache.wicket.ajax.markup.html.AjaxLink
import scala.collection.mutable.ListBuffer
import net.metrosystems.base.web.component.link.MSIndicatingAjaxLink
import net.metrosystems.base.web.component.MSPagingNavigatorWithSizeControl
import org.apache.wicket.markup.repeater.data.ListDataProvider
import net.metrosystems.base.web.component.checkbox.MSAjaxCheckBox
import scala.collection.JavaConversions.bufferAsJavaList
import org.apache.wicket.markup.repeater.Item
import scala.collection.mutable.ListMap
import net.metrosystems.base.web.component.label.MSLabel
import net.metrosystems.base.web.model.VarModel
import java.util.Date
import net.metrosystems.base.util.DateUtil
import net.metrosystems.ufm.supplierassignment.entity.SAOrderEntity
import net.metrosystems.base.util.StateChange
import net.metrosystems.base.util.StateChangeType
import net.metrosystems.ufm.supplierassignment.entity.SAStoreEntity
import net.metrosystems.base.web.RootAppConstants
import scala.collection.mutable.HashMap
import net.metrosystems.ufm.common.util.UFMUtils
import net.metrosystems.base.web.component.link.MSAjaxSubmitLink
import net.metrosystems.base.web.component.link.MSAjaxLink
import net.metrosystems.base.web.session.RootSession
import org.apache.wicket.request.mapper.parameter.PageParameters
import net.metrosystems.ufm.ordermaintenance.entity.OMUtilGlue
import net.metrosystems.ufm.ordermaintenance.OMScreen
import net.metrosystems.ufm.ordermaintenance.entity.OMFilterEntity

class SAAddStOrdPanel(id: String, modal: MSModalWindow, var masterList: ListBuffer[SAAddStOrdRsltEntity], var parent: SADCPanel) extends Panel(id) {

  var isStOrdBlockVisible = (masterList.size > 0)
  var addStOrdGlue: SAAddStOrdGlue = null
  val title = new ResourceModel("saAddStOrdTitle").getObject().trim()
  /**switching visibility of supplier result block, creating form, form components and adding them to it*/
  modal.setTitle(title)
  setOutputMarkupId(true)
  val selStOrdEntities = ListBuffer[SAAddStOrdRsltEntity]()
  var pageSize = 10

  var doCallNextButton = false

  var _masterList = ListBuffer[SAAddStOrdRsltEntity]()
  //Sort the master list suppliers in ascending order 
  _masterList.++=:(masterList.sortWith((a, b) => (a.stOrdNo < b.stOrdNo)))

  def getDoCallNextButton() = doCallNextButton

  /*create form, sGWmc and add their components to them*/
  val stOrdForm = new Form("stOrdForm")
  add(stOrdForm)
  stOrdForm.setOutputMarkupId(true)

  val stOrdRsltWmc = new WebMarkupContainer("stOrdRsltWmc")
  stOrdRsltWmc.setOutputMarkupId(true)
  stOrdForm.add(stOrdRsltWmc)

  // create Header Information
  var linkMap = ListMap[String, MSIndicatingAjaxLink[String] with java.io.Serializable]()

  stOrdRsltWmc add createIndicatingAjaxLink("stOrdNoLnk", linkMap)
  stOrdRsltWmc add createIndicatingAjaxLink("delDayLnk", linkMap)
  stOrdRsltWmc add createIndicatingAjaxLink("supNameLnk", linkMap)
  stOrdRsltWmc add createIndicatingAjaxLink("ordQtyLnk", linkMap)
  stOrdRsltWmc add createIndicatingAjaxLink("goodsRecLnk", linkMap)
  stOrdRsltWmc add createIndicatingAjaxLink("distQtyLnk", linkMap)
  stOrdRsltWmc add createIndicatingAjaxLink("remQtyLnk", linkMap)

  var isAllSelected = false
  MSAjaxCheckBox("headcheck", VarModel(isAllSelected,
    (bool: Boolean) => {
      isAllSelected_=(bool);
      _masterList.foreach(_.selected_=(isAllSelected))
    }),

    (target: AjaxRequestTarget) => {
      log.debug("headcheck" + isAllSelected)
      (isAllSelected) match {
        case true => _masterList.foreach(enty => if (!selStOrdEntities.contains(enty)) selStOrdEntities.+=(enty))
        case false => selStOrdEntities.clear
      }
      target add stOrdRsltWmc
    },
    stOrdRsltWmc)

  def createIndicatingAjaxLink(id: String, linkMap: ListMap[String, MSIndicatingAjaxLink[String] with java.io.Serializable]) = {

    /**
     * The ascendingSort variable stores the sorting order and switches to the other value after a
     * sorting has been done.
     */
    var ascendingSort = true
    // A new Link is being created with the sorting mechanism inside the onClick method 
    val msiAjaxLink = new MSIndicatingAjaxLink[String](id) with java.io.Serializable {
      def onClick(target: AjaxRequestTarget) {
        /*  Clear the master list */
        masterList.clear
        masterList.++=(_masterList.toList);
        _masterList.clear();
        var sortingAlg = this.getId() match {
          case ("stOrdNoLnk") if ascendingSort => (a1: SAAddStOrdRsltEntity, a2: SAAddStOrdRsltEntity) => if (a1.stOrdNo < a2.stOrdNo) true else false
          case ("stOrdNoLnk") => (a1: SAAddStOrdRsltEntity, a2: SAAddStOrdRsltEntity) => if (a1.stOrdNo > a2.stOrdNo) true else false
          case ("delDayLnk") if ascendingSort => (a1: SAAddStOrdRsltEntity, a2: SAAddStOrdRsltEntity) => if (a1.delDate.before(a2.delDate)) true else false
          case ("delDayLnk") => (a1: SAAddStOrdRsltEntity, a2: SAAddStOrdRsltEntity) => if (a1.delDate.after(a2.delDate)) true else false
          case ("supNameLnk") if ascendingSort => (a1: SAAddStOrdRsltEntity, a2: SAAddStOrdRsltEntity) => if (a1.supName < a2.supName) true else false
          case ("supNameLnk") => (a1: SAAddStOrdRsltEntity, a2: SAAddStOrdRsltEntity) => if (a1.supName > a2.supName) true else false
          case ("ordQtyLnk") if ascendingSort => (a1: SAAddStOrdRsltEntity, a2: SAAddStOrdRsltEntity) => if (a1.ordQty < a2.ordQty) true else false
          case ("ordQtyLnk") => (a1: SAAddStOrdRsltEntity, a2: SAAddStOrdRsltEntity) => if (a1.ordQty > a2.ordQty) true else false
          case ("goodsRecLnk") if ascendingSort => (a1: SAAddStOrdRsltEntity, a2: SAAddStOrdRsltEntity) => if (a1.goodsRec < a2.goodsRec) true else false
          case ("goodsRecLnk") => (a1: SAAddStOrdRsltEntity, a2: SAAddStOrdRsltEntity) => if (a1.goodsRec > a2.goodsRec) true else false
          case ("distQtyLnk") if ascendingSort => (a1: SAAddStOrdRsltEntity, a2: SAAddStOrdRsltEntity) => if (a1.distQty < a2.distQty) true else false
          case ("distQtyLnk") => (a1: SAAddStOrdRsltEntity, a2: SAAddStOrdRsltEntity) => if (a1.distQty > a2.distQty) true else false
          case ("remQtyLnk") if ascendingSort => (a1: SAAddStOrdRsltEntity, a2: SAAddStOrdRsltEntity) => if (a1.remQty < a2.remQty) true else false
          case ("remQtyLnk") => (a1: SAAddStOrdRsltEntity, a2: SAAddStOrdRsltEntity) => if (a1.remQty > a2.remQty) true else false
          case _ => (a1: SAAddStOrdRsltEntity, a2: SAAddStOrdRsltEntity) => true
        } //end of match
        //switch sorting order so that next time sorting will be done the other way round 
        ascendingSort = !ascendingSort
        _masterList.appendAll(masterList.sortWith(sortingAlg))
        // tell the AJAX request target to render the container anew 
        target.add(stOrdRsltWmc)
        target.appendJavaScript("$('input[tabindex=1]').select();")
      } //end of onClick
    } //end of MSIndicatingAjaxLink
    msiAjaxLink.setOutputMarkupId(true)
    linkMap += (id -> msiAjaxLink)
    msiAjaxLink
  } //end of createIndicatingAjaxLink

  var sasdCaption = new MSLabel("SASDCaption", VarModel(parent.getModelTitle()))
  stOrdRsltWmc add sasdCaption

  //start of list data provider and sup data view
  var ldv = new ListDataProvider[SAAddStOrdRsltEntity](_masterList)

  val stOrdDataView = new DataView[SAAddStOrdRsltEntity]("stOrdDataView", ldv) {
    val serialVersionUID = 1L
    @Override
    def populateItem(entity: Item[SAAddStOrdRsltEntity]) {
      //Reassign the page size, if user changes the page size 
      var isPageChanged = false
      var itemsPerPage = getItemsPerPage
      if (pageSize != itemsPerPage) {
        isPageChanged = true
        pageSize = itemsPerPage.toInt
      } //end of page size change check.
      val rowWmc = new RowWMC("rowWmc", entity)
      rowWmc.setOutputMarkupId(true)
      val stOrdRsltEnty = entity.getModelObject()

      MSAjaxCheckBox("check", VarModel(stOrdRsltEnty.selected, stOrdRsltEnty.selected_=), (target: AjaxRequestTarget) =>
        {
          if (!selStOrdEntities.contains(stOrdRsltEnty) && stOrdRsltEnty.selected)
            selStOrdEntities.+=(stOrdRsltEnty)
          if (selStOrdEntities.size > 0 && selStOrdEntities.contains(stOrdRsltEnty) && !stOrdRsltEnty.selected)
            selStOrdEntities.-=(stOrdRsltEnty)
        }, rowWmc)
        rowWmc.add(MSAjaxLink("omStockLink",
          (target: AjaxRequestTarget) => {
          val  selectedOrderEntity:SAAddStOrdRsltEntity = entity.getModelObject()
          callToOmStockScreen(target, selectedOrderEntity)
          },
          (target: AjaxRequestTarget) => {
            target.appendJavaScript("$.unblockUI();")
          }
        ).add(MSLabel("stOrdNo", VarModel(stOrdRsltEnty.stOrdNo.toString()))))
      rowWmc add (MSLabel("delDay", VarModel(parent.mainPage.sdf.format(stOrdRsltEnty.delDate))))
      rowWmc add (MSLabel("supName", VarModel(stOrdRsltEnty.supName)))
      rowWmc add (MSLabel("ordQty", VarModel(stOrdRsltEnty.ordQty.toString())))
      rowWmc add (MSLabel("goodsRec", VarModel(if(stOrdRsltEnty.goodsRec.equals(Float.NaN)) "" else stOrdRsltEnty.goodsRec)))
      rowWmc add (MSLabel("distQty", VarModel(stOrdRsltEnty.distQty.toString())))
      rowWmc add (MSLabel("remQty", VarModel(stOrdRsltEnty.remQty.toString())))

      entity add rowWmc
    }
  }
  
  
  /**
   * To show  Order Details in OM Stock Order  
   */
  def callToOmStockScreen(target: AjaxRequestTarget, entity:SAAddStOrdRsltEntity) {
    try {
      /* To remove the existing feedback msg if any */
      log.debug("OMSO Screen from SA Screen Clicked")
      var filterEnty = OMFilterEntity(0, "", "", "",null, null,null, entity.stOrdNo.toString(),"","","","","","","")
       filterEnty = (new OMUtilGlue().getOmFiltList(filterEnty))
      var submitParameters: PageParameters = new PageParameters
      submitParameters.set("paramPUAR", filterEnty.puar)
      submitParameters.set("paramAssortment", filterEnty.assortment)   
      submitParameters.set("paramOrderType", RootAppConstants.STOC_TYP_UI)
      submitParameters.set("paramArtNos", parent.getArtileListPanel.selectedArticle.artNr)
      submitParameters.set("paramSubSysNr", parent.getArtileListPanel.selectedArticle.subSys)
      submitParameters.set("paramDc",  filterEnty.dcNo)
      submitParameters.set("paramOrdNos",filterEnty.ordNos) 
      submitParameters.set("cut",  parent.selFilterEnty.cutOffTime)
      submitParameters.set("qg",  parent.selFilterEnty.quantityGap)
      submitParameters.set("sgno",  parent.selFilterEnty.sgNo)
      submitParameters.set("artno",  parent.selFilterEnty.artNo)
      submitParameters.set("subsysno",  parent.selFilterEnty.subSysNo)
      submitParameters.set("artdesc",  parent.selFilterEnty.artDesc)
      submitParameters.set("paramMerchGrp",  parent.selFilterEnty.merGroupId)
      submitParameters.set("supp",  parent.selFilterEnty.supp)
      submitParameters.set("paramOrdNos",filterEnty.ordNos)  
      submitParameters.set("isSAFilter", true )
      submitParameters.set("tranBegin", RootAppConstants.TRANS_BEGIN)
      submitParameters.set("tranEnd", RootAppConstants.TRANS_END)
      submitParameters.set("od", parent.getMainPage.rootSession.dateFormat format parent.selFilterEnty.orderDay toString)
      submitParameters.set("ddsid", parent.selFilterEnty.deliveryDaySID)
      submitParameters.set("paramOrderDay", parent.getMainPage.rootSession.dateFormat format filterEnty.ordDay toString)
      submitParameters.set("paramDelDayFrom", parent.getMainPage.rootSession.dateFormat format filterEnty.delDayFrom toString)
      submitParameters.set("paramDelDayUntil", parent.getMainPage.rootSession.dateFormat format filterEnty.delDayFrom toString)
      submitParameters.set("periodFrom", parent.getMainPage.rootSession.dateFormat format parent.selFilterEnty.proValidFrom toString)
      submitParameters.set("periodTo", parent.getMainPage.rootSession.dateFormat format parent.selFilterEnty.proValidUntill toString)
      submitParameters.set("pid", parent.selFilterEnty.projektID)
      submitParameters.set("status", parent.selFilterEnty.status)
      submitParameters.set("assortType", parent.selFilterEnty.assortType)
      submitParameters.set("stgrpname",parent.selFilterEnty.storeGroupName)
      submitParameters.set("paramstoreGroupId", (if(parent.selFilterEnty.storeGroupID.isDefined)parent.selFilterEnty.storeGroupID else 0))
      submitParameters.set("pageNo",parent.getMainPage.saArtList.artListDataView.getCurrentPage )
      //submitParameters.set("deldaydc", parent.getMainPage.rootSession.dateFormat format parent.selectedDCEntity.dcDelDate toString ) 
      submitParameters.set("deldaydc", if(parent.selFilterEnty.deliveryDayDC == null)"" else parent.getMainPage.rootSession.dateFormat format parent.selectedDCEntity.dcDelDate toString )
    //To differentiate whether it is from main screen or from filter 
    log.info("submitparameter In Supplier Assignemnt Screen  while navigate to OMSOScreen   screen: " + submitParameters)
     val url = urlFor(classOf[OMScreen], submitParameters)
         target.appendJavaScript("window.location='" + url + "';")

    } catch {
      case e: Throwable => log.error("OMSOScreen  Launch Is Failed:" ,e)
    }
  } //end of OMSO Screen 

  
  
      /*UFM-524 Usability - Ease up screen handling by saving number of lines user-screen individual*/
  val userPreferedRows=getSession().asInstanceOf[RootSession].getUserPreferedRowsInDB(this.getClass.getSimpleName)
  if(userPreferedRows!=0)pageSize=userPreferedRows
  stOrdDataView.setItemsPerPage(pageSize)
  stOrdRsltWmc.add(stOrdDataView)

  /** Adding the supplier list pager */
  var stOrdListPager = new MSPagingNavigatorWithSizeControl("pager", stOrdDataView, linkMap.values.toList, true,
    (c: AjaxLink[String] with java.io.Serializable) => c.getId(),
    (c: AjaxLink[String]) => c.isVisible,
    (c: AjaxLink[String], s: Boolean) => c.setVisible(s),this.getClass.getSimpleName) {

    override protected def onAjaxEvent(target: AjaxRequestTarget): Unit = {
      super.onAjaxEvent(target)
      /* Set the proper parent once the page is changed.*/
      //doInitialize
      if (pageSize > 10) target.appendJavaScript("Wicket.Window.get().content.style.height = '450px';")
      target.appendJavaScript("Wicket.Window.get().center();")
      stOrdRsltWmc.add(stOrdDataView)
      target add stOrdRsltWmc
    } //end of onAjaxEvent 
  }

  stOrdListPager.colSelectLnk.setVisibilityAllowed(false)
  stOrdRsltWmc.add(stOrdListPager)

  stOrdRsltWmc.add(MSLabel("stOrdQty", VarModel(parent.selectedDCEntity._wishQuantity.toString)))
  stOrdRsltWmc.add(MSLabel("calcStock", VarModel(_masterList.foldLeft(0f)(_ + _.remQty).toString)))

  /** OK button of a modal window */
  var okSubmitLink = MSAjaxSubmitLink("ok", stOrdForm,
    // if no Values are transfered, check if form processing was done - 
    // and have in Mind that F7/F8 use AJAX  (no form processing by default!) 
    (target: AjaxRequestTarget, form: Form[_]) => {

      /** Stock orders locking is commented as result of the discussion made with customer on 09.04.2014 */
      // if (isEmptyList(target,selStOrdEntities) && isOrdsLocked(target,selStOrdEntities) ) {
      if (isEmptyList(target, selStOrdEntities)) {
        //the below selSupEntities property has to be accessed by SAArtPanel in order to get selected suppliers for the selected SAArtPanel article
        var selDCEnty = parent.getArtileListPanel.selectedArticle.dcList.filter(_.dcNo == parent.selectedDCEntity.dcNo).head
        val mesgs = ListBuffer[String]()
        /* These two variable are used to assign ord qty equal to wish qty. */
        val storeQty = selDCEnty.wishQuantity; var distQty = selDCEnty.stores.foldLeft(0f)(_ + _.sumStocQty)
        /*This variable holds no of non-fixed stores in DC*/
        val nonFixedStores = selDCEnty.stores.filter(!_.fixed).size
        /* Capture the selected entities, and update the remQty of DC (and article) */
        val selOrderLi = ListBuffer[SAOrderEntity]()
        val msgs = ListBuffer[String]()
        val moq = parent.selectedDCEntity.dcMoq; val orderFactor = parent.selectedDCEntity.dcOrderFactor
        selStOrdEntities.foreach(enty => {
          val nwOrdEnty = SAOrderEntity()
          nwOrdEnty.changeType = StateChangeType.ADD
          var stActQty = if (!enty.goodsRec.equals(Float.NaN)) (enty.goodsRec - enty.distQty) else (enty.ordQty - enty.distQty)
          val needToAssign = storeQty - distQty
          if (needToAssign > 0 && stActQty >= needToAssign) stActQty = needToAssign
          var assignedQty = 0f; stActQty = math.round(stActQty * 100.0f) / 100.0f
          val res = math.round(UFMUtils.getRounded2MOQNew(stActQty, moq, orderFactor) * 100.0f) / 100.0f
          if (orderFactor) { if (res <= stActQty) assignedQty = res else assignedQty = res - moq }
          else { if (stActQty >= moq) assignedQty = stActQty else assignedQty = 0f }
          if (storeQty > 0) distQty = distQty + assignedQty
          if (assignedQty > 0) {
            nwOrdEnty.orderNo_=(enty.stOrdNo.toString); nwOrdEnty.orderQuantity_=(assignedQty); nwOrdEnty.goodsReceivedQuantity_=(enty.goodsRec)
            nwOrdEnty.remainingQuantity_=(enty.remQty); nwOrdEnty.dbStockQuantity_=(0); nwOrdEnty.tid_lief_=(enty.tid_lief); nwOrdEnty.tempRemainingQuantity_=(enty.remQty - assignedQty)
            nwOrdEnty.orderType_=("STOC"); nwOrdEnty.levelMode_=(RootAppConstants.DC)
            selOrderLi.append(nwOrdEnty)
          } else
            msgs.+=("The selected Stock Order:" + enty.stOrdNo + " has less quantity than DC MOQ")
        })

        val ordsNtAdded = ListBuffer[SAOrderEntity]()
        selOrderLi.foreach(existOrdEnty => {
          if (!isOrderExists(selDCEnty.stockList, existOrdEnty.orderNo.toInt)) {
            /* add selected order to  store */
            ordsNtAdded.+=(existOrdEnty)
          } else msgs.+=("The selected order " + existOrdEnty.orderNo + " is already added")
        })

        if (ordsNtAdded.size > 0) {
          /** To set the state change type of a selected article */
          parent.getArtileListPanel.selectedArticle.setChangeType(StateChangeType.UPDATE)
          /** Recalculate the calculation fields of an article entity */
          ordsNtAdded.foreach(saOrd => {
            selDCEnty.stockList.+=(saOrd)
            addListToStores(selDCEnty.stores, saOrd)
            val allStock = selDCEnty.stores.flatMap(_.stockList)
            selDCEnty.stkOrdMap_=(HashMap(allStock.groupBy(_.orderNo).toSeq: _*))
            /*Check if any store is available for distribution
             * If stores are available then call CalcRoutine otherwise assigned qty to be ZERO */
            if (nonFixedStores > 0) {
              parent.getArtileListPanel.doRunCalcRoutine(target, RootAppConstants.DC, saOrd, null, selDCEnty.dcNo)
            } else {
              saOrd.orderQuantity_=(0f); saOrd.tempRemainingQuantity_=(saOrd.remainingQuantity)
              parent.getArtileListPanel.populateChildRecords(target, parent.getArtileListPanel.selectedArticle)
            }

          })
          /** Stock orders locking is commented as result of the discussion made with customer on 09.04.2014 */
          // parent.mainPage.getSACUDGlue.lockStockOrders(ordsNtAdded,parent.getArtileListPanel.selectedArticle.proArtId, UFMUtils.trim(parent.mainPage.selFLEnty.userID, 12))

          
          parent.mainPage.buttonPanel.setArtDcSaveBtnStatus(true, target)
          parent.mainPage.buttonPanel.setStoreSaveBtnStatus(true, target)
          target.add(parent.mainPage.feedbackPanel)
          target.appendJavaScript("$('#dcList > tbody > tr').removeClass('selected');")
          target.appendJavaScript("$('#dcList > tbody:nth-of-type("+ parent.currArtOnPaginatorIndex +") ').find('tr:first').addClass('selected');")
        }
        msgs.foreach(msg => parent.mainPage.showInfoMsg(msg, target))
        selStOrdEntities.clear; masterList.foreach(_.selected_=(false))
        parent.mainPage.modal.close(target)
      }

      parent.mainPage.saArtList.tabIndex = parent.mainPage.saArtList._masterList.size + 1
    },
    (target: AjaxRequestTarget, form: Form[_]) => {})
  stOrdForm.add(okSubmitLink)

  /**
   * To know whether the given order number is exists in a given list.
   */
  def isOrderExists(lbStockOrderEnty: ListBuffer[SAOrderEntity], orderNo: Int) = lbStockOrderEnty.filter(_.orderNo.toInt == orderNo).size > 0

  def addListToStores(stores: ListBuffer[SAStoreEntity], ordAdded: SAOrderEntity) = {
    stores.foreach(st => {
      val enty = SAOrderEntity()
      enty.orderType_=(ordAdded.orderType)
      enty.sid_=(st.sid)
      enty.storeHlfd_=(st.storeHierLfd)
      enty.levelMode_=(RootAppConstants.STORE)
      enty._orderQuantity_=(0)
      enty.tid_lief_=(ordAdded.tid_lief)
      enty.orderNo_=(ordAdded.orderNo)
      enty.changeType = StateChangeType.ADD
      st.stockList.+=(enty)
      st.setChangeType(StateChangeType.UPDATE)
    })
  }

  /** Cancel button of a modal window */
  val lnk = MSAjaxLink("cancel",
    (target: AjaxRequestTarget) => {
      parent.mainPage.saArtList.tabIndex = parent.mainPage.saArtList._masterList.size + 1
      onAbort(target)
    },
    (target: AjaxRequestTarget) => {
      onAbort(target)
    })
  stOrdForm.add(lnk)

  /**
   * Will respond for dialog abort.
   */
  def onAbort = (target: AjaxRequestTarget) => {
    log.trace("...called onAbort")
    parent.mainPage.removeMsg(target)
    parent.mainPage.modal.close(target)
  } //end of onAbort

  
  def isOrdsLocked(target: AjaxRequestTarget, stOrdsList: ListBuffer[SAAddStOrdRsltEntity]): Boolean = {
    var ordNums = ""
    stOrdsList.foreach(stOrd => {
      if (stOrd.lockBy != null && !stOrd.lockBy.equals(UFMUtils.trim(parent.mainPage.selFLEnty.userID, 12))) ordNums = ordNums + stOrd.stOrdNo + ","
    })
    if (ordNums.size > 1) { parent.mainPage.showErrorMsg(parent.mainPage.getKeyValue("ordersLoced", HashMap("ordNr" -> ordNums.dropRight(1))), target); false }
    else true
  }
  def isEmptyList(target: AjaxRequestTarget, stOrdsList: ListBuffer[SAAddStOrdRsltEntity]): Boolean = {
    if (stOrdsList.isEmpty) { parent.mainPage.showErrorMsg(parent.mainPage.getKeyVal("ReqAtLeastOneStOrd"), target); false }
    else true
  }

  def doInitialize = {
    try {
      /*if (_masterList.size > 0 && selSupEnty == null) {
        selSupEnty_=(parent.selSupEnty); log.debug("set proper selection object" + selSupEnty)
        //supRadioGrp.setModelObject(selSupEnty)
      }*/ //end of size check.

    } catch {
      case e: Exception => log.error(" set supplier Selection failed:" ,e)
    }
  } //end of doInitialize

}