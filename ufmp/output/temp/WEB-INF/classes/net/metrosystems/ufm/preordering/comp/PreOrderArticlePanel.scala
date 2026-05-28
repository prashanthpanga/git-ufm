package net.metrosystems.ufm.preordering.comp

import net.metrosystems.ufm.preordering.PreOrderingScreen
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
import net.metrosystems.ufm.preordering.entity.PreOrderSelFilterEntity
import net.metrosystems.ufm.preordering.PreOrderingScreen
import scala.collection.JavaConversions.bufferAsJavaList
import scala.collection.mutable.ListBuffer
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.extensions.ajax.markup.html.modal.ModalWindow
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.markup.html.panel.Panel
import org.apache.wicket.markup.repeater.data.ListDataProvider
import net.metrosystems.ufm.ordermaintenance.OMScreen
import net.metrosystems.ufm.ordermaintenance.xdock.entity.OMXDArticleEntity
import net.metrosystems.ufm.orderimport.entity.OIHolidayEntity
import net.metrosystems.base.web.component.image.TrafficLight
import org.apache.wicket.markup.repeater.data.DataView
import net.metrosystems.base.util.DateUtil
import java.sql.Timestamp
import org.apache.wicket.markup.repeater.Item
import net.metrosystems.base.web.component.wmc.MessageWmc
import net.metrosystems.base.web.component.label.MSLabel
import net.metrosystems.base.web.model.VarModel
import net.metrosystems.base.web.component.textfield.MSRichDateTextField
import net.metrosystems.base.web.component.link.MSAjaxSubmitLink
import net.metrosystems.base.web.component.link.MSAjaxLink
import net.metrosystems.ufm.ordermaintenance.entity.OMFilterEntity
import org.apache.wicket.request.mapper.parameter.PageParameters
import org.apache.wicket.ajax.form.AjaxFormComponentUpdatingBehavior
import net.metrosystems.base.web.component.util.MSCompSettings
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.RootWebpage
import net.metrosystems.ufm.orderimport.entity.OIFilterEntity
import net.metrosystems.ufm.orderimport.entity.OIEntity
import net.metrosystems.ufm.orderimport.OIScreen
import net.metrosystems.ufm.orderimport.entity.OICUDGlue
import net.metrosystems.ufm.orderimport.entity.OIReadGlue
import net.metrosystems.ufm.orderimport.entity.OIInfoEntity
import net.metrosystems.ufm.orderimport.entity.OIHolidayEntity
import org.apache.wicket.markup.html.panel.Panel
import org.apache.wicket.extensions.ajax.markup.html.modal.ModalWindow
import net.metrosystems.ufm.ordermaintenance.OMScreen
import net.metrosystems.ufm.ordermaintenance.OMFilterPanel
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.markup.html.basic.Label
import org.apache.wicket.ajax.AjaxRequestTarget
import net.metrosystems.base.util.DateUtil
import net.metrosystems.base.web.component.link.MSAjaxSubmitLink
import net.metrosystems.base.web.component.link.MSAjaxLink
import net.metrosystems.base.web.component.util.MSCompSettings
import scala.collection.mutable.ListBuffer
import scala.collection.JavaConversions._
import scala.collection.mutable.ListBuffer
import scala.collection.mutable.ListMap
import org.apache.wicket.markup.repeater.data.ListDataProvider
import net.metrosystems.base.web.component.link.MSIndicatingAjaxLink
import net.metrosystems.base.web.component.radio.MSAjaxRadioButton
import net.metrosystems.base.web.component.radio.MSAjaxRadioGroup
import org.apache.wicket.markup.repeater.data.DataView
import net.metrosystems.base.web.component.wmc.RowWMC
import org.apache.wicket.markup.repeater.Item
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.component.label.MSLabel
import net.metrosystems.base.web.component.MSPagingNavigatorWithSizeControl
import org.apache.wicket.ajax.markup.html.AjaxLink
import org.apache.wicket.ajax.AjaxEventBehavior
import net.metrosystems.base.web.RootAppConstants
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.markup.html.panel.EmptyPanel
import org.apache.wicket.markup.html.panel.Panel
import net.metrosystems.base.web.component.textfield.MSRichGenTextField
import net.metrosystems.base.web.component.dropdown.MSDropDownChoice
import net.metrosystems.ufm.common.masterdata.AssortmentEntity
import net.metrosystems.base.web.session.RootSession
import java.util.Date
import net.metrosystems.base.util.DateUtil
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.RootApp
import net.metrosystems.base.web.RootAppConstants
import org.apache.wicket.request.resource.ContextRelativeResource
import org.apache.wicket.markup.html.image.Image
import net.metrosystems.ufm.preordering.entity.PreOrderEntity
import net.metrosystems.base.web.component.checkbox.MSAjaxCheckBox
import org.apache.wicket.model.IModel
import org.apache.wicket.markup.html.link.Link
import net.metrosystems.base.web.component.util.{ MSCompSettings, MSCompVisibility }
import net.metrosystems.base.web.component.link.{ MSLink, MSAjaxLink }
import net.metrosystems.ufm.preordering.entity.PreOrderArticleEntity
import net.metrosystems.base.web.component.textfield.MSRichCurrTextField
import org.apache.wicket.util.visit.IVisitor
import net.metrosystems.base.web.component.textfield.CurrencyPatternFieldValidator
import net.metrosystems.base.web.component.link.MSAjaxLink
import org.apache.wicket.AttributeModifier
import org.apache.wicket.ajax.AbstractDefaultAjaxBehavior
import org.apache.wicket.util.visit.IVisitor
import org.apache.wicket.util.visit.IVisit
import org.apache.wicket.markup.html.panel.FeedbackPanel
import scala.math.BigDecimal

class PreOrderArticlePanel(id: String, projPnl: PreOrderPanel, _masterList: ListBuffer[PreOrderArticleEntity],var  projEntity: PreOrderEntity, ms: PreOrderingScreen) extends Panel(id) {

  var currArtListPage = 1
  var choiceList = List("OS", "FIXED")
  var pageSize = 9
  var showData = false
  var tabIndex = 1
  var canEditOrd = false

  /**Enable or Disable the order panle*/
  def isEditable = {
    canEditOrd = if (ms.buttonPanel.enableExportStatus || DateUtil.isPastDate(ms.selFLEnty.orderDay) || !ms.isFullAccess) false else true
  }
  val form = new Form("form")
  form.setOutputMarkupId(true)
  form.setOutputMarkupPlaceholderTag(true)
  add(form)

  val MDList = ms.getpreOrdertGlue.getMDArticleList4Art(projEntity)

  lazy  val list4stores= ms.getpreOrdertGlue.getSTGFlatInfo4Pre()
  
  var isAllSelected = false

  /**main list*/
  var masterList = ListBuffer[PreOrderArticleEntity]()
  var tempList = ListBuffer[PreOrderArticleEntity]()
  masterList.++=(_masterList.map(ele => {
    ele.puar = projEntity.puar
    ele.store_sales_from = projEntity.store_sales_from
    ele.store_sales_to = projEntity.store_sales_to
    ele.store_capture_from = projEntity.store_capure_from
    ele.store_capture_to = projEntity.store_capture_to
    ele.storeGroupName=if(list4stores.filter { mele => mele.stgId==ele.storeGroupID.getOrElse(0) }.isEmpty) "" else list4stores.filter { mele => mele.stgId==ele.storeGroupID.getOrElse(0) }.head.StgName

    MDList.filter(_.avg == ele.avg).nonEmpty match {
      case true => {
        val mdArt = MDList.filter(_.avg == ele.avg).head
        ele.artDesc = mdArt.articleDescription
        ele.pro_art_xd_id=mdArt.projektartikelId
        ele.assortType=mdArt.additionalArtInfo.assortType
      }
      case false => //Do nothing 
    }
    ele
  }).sortWith((a, b) => (a.artNo < b.artNo)))

  /** Temp list will be used for sorting */
  var tempProArtLiBuf = ListBuffer[PreOrderArticleEntity]()
  if (!masterList.isEmpty) {
    showData = true

  }

  var selectedRow: PreOrderArticleEntity = null

  var linkMap = LinkedHashMap[String, MSIndicatingAjaxLink[String] with java.io.Serializable]();

  var ldv = new ListDataProvider[PreOrderEntity](List(projEntity))
  
  val stockDcDataView = new DataView[PreOrderEntity]("storeList", ldv) {
    val serialVersionUID = 1L
    @Override
    def populateItem(entity: Item[PreOrderEntity]) {
      //Reassign the page size, if user changes the page size 
      var isPageChanged = false
      var itemsPerPage = getItemsPerPage
      if (pageSize != itemsPerPage) {
        isPageChanged = true
        pageSize = itemsPerPage.toInt
      } //end of page size change check.
      val rowWmc = new RowWMC("wmc2", entity)
      rowWmc.setOutputMarkupId(true)
      val supRsltEnty = entity.getModelObject()

      var salesFromDelDate = MSRichDateTextField("salesFromDelDatetxt", VarModel(supRsltEnty.store_sales_from, supRsltEnty.store_sales_from_=))(MSCompSettings(() => true, () => false))

      salesFromDelDate.add(new AjaxFormComponentUpdatingBehavior("onchange") {
        override def onUpdate(target: AjaxRequestTarget) {
          ms.buttonPanel.enableEditProjStatus = true
          ms.buttonPanel.enableEditProjStatus = true
          target.add(ms.buttonPanel)

        }
      })
      rowWmc.add(salesFromDelDate)

      var salesToDelDate = MSRichDateTextField("salesToDelDatetxt", VarModel(supRsltEnty.store_sales_to, supRsltEnty.store_sales_to_=))(MSCompSettings(() => true, () => false))

      salesToDelDate.add(new AjaxFormComponentUpdatingBehavior("onchange") {
        override def onUpdate(target: AjaxRequestTarget) {
          ms.buttonPanel.enableEditProjStatus = true
          target.add(ms.buttonPanel)
        }
      })
      rowWmc.add(salesToDelDate)

      var storeFromDelDate = MSRichDateTextField("storeFromDelDatetxt", VarModel(supRsltEnty.store_capure_from, supRsltEnty.store_capture_from_=))(MSCompSettings(() => true, () => false))
      rowWmc.add(storeFromDelDate) //osCalDelDaybodytxt
      storeFromDelDate.add(new AjaxFormComponentUpdatingBehavior("onchange") {
        override def onUpdate(target: AjaxRequestTarget) {
          ms.buttonPanel.enableEditProjStatus = true
          target.add(ms.buttonPanel)

        }
      })

      var storeToDelDate = MSRichDateTextField("storeToDelDatetxt", VarModel(supRsltEnty.store_capture_to, supRsltEnty.store_capture_to_=))(MSCompSettings(() => true, () => false))
      rowWmc.add(storeToDelDate)
      storeToDelDate.add(new AjaxFormComponentUpdatingBehavior("onchange") {
        override def onUpdate(target: AjaxRequestTarget) {
          ms.buttonPanel.enableEditProjStatus = true
          target.add(ms.buttonPanel)
        }
      })
      rowWmc add (MSLabel("number", VarModel(supRsltEnty.curr_weak.toString())))

      val assorcot2MSCSettings = (MSCompSettings(() => true, () => false))
      val ascotTime2 = MSRichGenTextField("cot", VarModel(supRsltEnty.cot.toString, supRsltEnty.cot_=), classOf[String], rowWmc)(assorcot2MSCSettings)

      ascotTime2.add(new AjaxFormComponentUpdatingBehavior("onchange") {
        override def onUpdate(target: AjaxRequestTarget) {
          ms.buttonPanel.enableEditProjStatus = true
          target.add(ms.buttonPanel)
        }
      })
      rowWmc add (MSLabel("description", VarModel(supRsltEnty.sales_desc)))

      val puarMSCSettings = (MSCompSettings(() => true, () => false))
      val puar = MSDropDownChoice("orderedOs", VarModel(supRsltEnty.del_day_calc_type, supRsltEnty.del_day_calc_type_=), choiceList, rowWmc, false)(puarMSCSettings)
      rowWmc.add(puar)

      puar.add(new AjaxFormComponentUpdatingBehavior("onchange") {
        override def onUpdate(target: AjaxRequestTarget) {
          ms.buttonPanel.enableEditProjStatus = true
          target.add(ms.buttonPanel)
        }
      })

      var repLnk = new Link("idlink") {
        override def onClick() {

        }
        override def onConfigure() {
          super.onConfigure()
          this.setVisible(true)
        }
      }
      repLnk.add(MSLabel("id", VarModel(supRsltEnty.preOrderId.toString())))
      repLnk.add(new AjaxEventBehavior("onmouseout") {
        def onEvent(target: AjaxRequestTarget) {
        }
      })
      repLnk.setOutputMarkupId(true)
      repLnk.setOutputMarkupPlaceholderTag(true)
      rowWmc.add(repLnk)
      rowWmc add (MSLabel("status", VarModel(supRsltEnty.status.toString())))

      entity add rowWmc
    }
  }

  form.add(stockDcDataView)

  val mainwmc = new WebMarkupContainer("mainwmc") {
    override protected def onConfigure() = {
      setVisibilityAllowed(showData)
    }
  } //end of showDataWmc    

  mainwmc.setOutputMarkupId(true)
  form.add(mainwmc)

  mainwmc add createIndicatingAjaxLink("artnoLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("varnoLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("bundleNoLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("articleDescriptionLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("artBucLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("preSpecialPriceLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("preBuyingPriceLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("preTargetQtyLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("maxLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("commentLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("supNoLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("storesLnk", linkMap)
  
  var maxsettings = MSCompSettings(()=>linkMap.get("maxLnk").get.isVisible, ()=>projEntity.isEnable)
  val headCheck1 = MSAjaxCheckBox("aheadcheck", VarModel(isAllSelected, (bool: Boolean) =>
    {
      isAllSelected_=(bool);
      
      masterList.foreach(_.selected_=(isAllSelected))
    }), (target: AjaxRequestTarget) => {
        ms.removeMsg(target)
      
      if(masterList.head.selected==false){
          
          ms.buttonPanel.enableDelProjStatus=false

          target.add(ms.buttonPanel)
          target.add(mainwmc)
        }
        else {

        ms.buttonPanel.enableDelProjStatus=true

          target.add(ms.buttonPanel)
          target.add(mainwmc)

        }
    log.debug("headcheck" + isAllSelected); //chkB4SelChkBx(target); 
    target add mainwmc
  }, mainwmc)(MSCompSettings(() => true, () => projEntity.isEnable))

  /** To create the article list data view */
  var artldv = new ListDataProvider[PreOrderArticleEntity](masterList)

  var proArtListDataView = new DataView[PreOrderArticleEntity]("proArtList", artldv) {
    val serialVersionUID = 1L
    add(new setTabFocusOnLoad())

    @Override
    def populateItem(item: Item[PreOrderArticleEntity]) {
      /**Reassign the page size, if user changes the page size */
      var isPageChanged = false
      var itemsPerPage = getItemsPerPage
      if (pageSize != itemsPerPage) {
        isPageChanged = true
        pageSize = itemsPerPage.toInt
      }

      /** To capture the selected row/object in the data view */
      item.add(new AjaxEventBehavior("onclick") {
        def onEvent(target: AjaxRequestTarget) {
          selectedRow = item.getModelObject()
          target.appendJavaScript("$('tr.selected').css('font-weight' , 'bold');")
          target.appendJavaScript("$('tr:not(.selected)').css('font-weight' , 'normal');")
          target.add(ms.btnPanel.wmc)
        }
      })

      /**
       * This WebMarkupContainer will hold a master record and all of the detail records
       * this is necessary if one needs to do something which shall effect a master record
       * and all its detail records e.g. even/odd colorscheme
       */

      val rowWmc = new RowWMC("wmc", item)
      rowWmc.setOutputMarkupId(true)
      val supRsltEnty = item.getModelObject()

      MSAjaxCheckBox("acheck", VarModel(supRsltEnty.selected, supRsltEnty.selected_=), (target: AjaxRequestTarget) => {
          ms.removeMsg(target)
          if(masterList.filter { art =>art.selected }.length==0){
          ms.buttonPanel.enableDelProjStatus=false
          target.add(ms.buttonPanel)
          target.add(mainwmc)
        }
        else {
        ms.buttonPanel.enableDelProjStatus=true
          target.add(ms.buttonPanel)
          target.add(mainwmc)
        }
      }, rowWmc)(MSCompSettings(() => true, () => projEntity.isEnable))

      rowWmc.add(new MSLabel("artNo", VarModel(supRsltEnty.artNo)).setVisible(linkMap.get("artnoLnk").get.isVisible))
      rowWmc.add(new MSLabel("varnr", VarModel(supRsltEnty.varNo)).setVisible(linkMap.get("varnoLnk").get.isVisible))
      rowWmc.add(new MSLabel("bundleNr", VarModel(supRsltEnty.gebiNo)).setVisible(linkMap.get("bundleNoLnk").get.isVisible))

      rowWmc.add(new MSLabel("artDesc", VarModel(supRsltEnty.artDesc)).setVisible(linkMap.get("articleDescriptionLnk").get.isVisible))

      def doAddSupFunc = (target: AjaxRequestTarget) => {

        ms.callModalPanelArt(target, supRsltEnty)

      }
      var priMSCSettings = (MSCompSettings(() => true, () => true))
      val buyingPriceTxt = textBox("BuyingPRTxt", VarModel(supRsltEnty.buyingPrice, supRsltEnty.buyingPrice_=), classOf[BigDecimal], (MSCompSettings(() => linkMap.get("preBuyingPriceLnk").get.isVisible, () => projEntity.isEnable)), supRsltEnty, item)
      rowWmc.add(buyingPriceTxt)

      var priMSCSettings1 = (MSCompSettings(() => true, () => true))
      val priceTxt = textBox("SpecialPRTxt", VarModel(supRsltEnty.specialPrice, supRsltEnty.specialPrice_=), classOf[BigDecimal], (MSCompSettings(() => linkMap.get("preSpecialPriceLnk").get.isVisible, () => projEntity.isEnable)), supRsltEnty, item)
      rowWmc.add(priceTxt)

      val TargetTxt = textBox("TargetTxt", VarModel(supRsltEnty.targetQty, supRsltEnty.targetQty_=), classOf[BigDecimal], (MSCompSettings(() => linkMap.get("preTargetQtyLnk").get.isVisible, () => projEntity.isEnable)), supRsltEnty, item)
      rowWmc.add(TargetTxt)
      
      val max = MSAjaxCheckBox("MaxTxt", VarModel(supRsltEnty.maxCheck, supRsltEnty.maxCheck_=),
          (target: AjaxRequestTarget) => {
          ms.removeMsg(target)
        ms.buttonPanel.enableEditProjStatus_=(true)
        ms.buttonPanel.enableSaveStatus_=(true);
        ms.buttonPanel.isRefreshEnable = (true);
        ms.buttonPanel.isPublishEnable=(true);
          target.add(ms.buttonPanel)
          target.add(mainwmc)  
      }, rowWmc){maxsettings}
      
   if(supRsltEnty.comment==null)supRsltEnty.comment_=("")
      var proName = MSRichGenTextField[String]("commentTxt", VarModel(supRsltEnty.comment, supRsltEnty.comment_=), rowWmc)(MSCompSettings(() => linkMap.get("commentLnk").get.isVisible, () => projEntity.isEnable))
      proName.add(new AttributeModifier("tabindex", tabIndex + ""))
      tabIndex = tabIndex + 1
      proName.setOutputMarkupId(true)
      proName.add(new AjaxFormComponentUpdatingBehavior("onchange") {
        override def onUpdate(target: AjaxRequestTarget) {
          ms.buttonPanel.enableEditProjStatus = true
          target.add(ms.buttonPanel)
        }
      })
      if (item.getIndex() + 1 == pageSize) {
        tabIndex = 0
        val javaScript =
          " if(event.keyCode == 9){ " +
            abstrBehave.getCallbackScript() +
            " } "

        proName.add(new AttributeModifier("onkeydown", VarModel(javaScript)))
      }

      var supNo = if (supRsltEnty.supNo == 0) "" else supRsltEnty.supNo.toString()
      rowWmc add (MSLabel("suppNo", VarModel(supNo)).setVisible(linkMap.get("supNoLnk").get.isVisible))

      val addSupDisable = MSAjaxLink("addSupDisable", doDisableFunc, doErrorFunc, rowWmc)(MSCompSettings(() => ms.isHistoryData, () => false))
      val addSup = MSAjaxLink("addSup", doAddSupFunc, doErrorFunc, rowWmc)(MSCompSettings(() => true, () => projEntity.isEnable))
      rowWmc add (MSLabel("returns", VarModel(supRsltEnty.BUC.toString())).setVisible(linkMap.get("artBucLnk").get.isVisible))
      
      val stores=if(supRsltEnty.storeGroupName!=null && !supRsltEnty.storeGroupName.equals(""))supRsltEnty.storeGroupName else "ALL"
      rowWmc.add(new MSLabel("stores", VarModel(stores)).setVisible(linkMap.get("storesLnk").get.isVisible))
      item add rowWmc

    }
  }

  proArtListDataView.setOutputMarkupId(true)
  /*UFM-524 Usability - Ease up screen handling by saving number of lines user-screen individual*/
  val userPreferedRows=ms.rootSession.getUserPreferedRowsInDB(this.getClass.getSimpleName)
  if(userPreferedRows!=0)pageSize=userPreferedRows
  proArtListDataView.setItemsPerPage(pageSize)
  proArtListDataView.add(new TableClickSelectionBehavior("#pageList1"))
  proArtListDataView.add(new TableHighlightBehavior("#pageList1"))
  mainwmc.add(proArtListDataView)

  /** Adding the supplier list pager */
  var supListPager = new MSPagingNavigatorWithSizeControl("pager", proArtListDataView, linkMap.values.toList, true,
    (c: AjaxLink[String] with java.io.Serializable) => c.getId(),
    (c: AjaxLink[String]) => c.isVisible,
    (c: AjaxLink[String], s: Boolean) => c.setVisible(s),this.getClass.getSimpleName) {

    override protected def onAjaxEvent(target: AjaxRequestTarget): Unit = {
      super.onAjaxEvent(target)
      //doInitialize
      mainwmc.add(proArtListDataView)
      form.add(mainwmc)
      target add form
    } //end of onAjaxEvent 
  };

  supListPager.colSelectLnk.setVisibilityAllowed(true)
  mainwmc.add(supListPager)
  val abstrBehave = new AbstractDefaultAjaxBehavior() {
    override def respond(target: AjaxRequestTarget) {
      log.debug("called AbstactDefaultBehavior ... ")
      target.appendJavaScript("$('input[name=next]').click();")
    }
  }
  add(abstrBehave)

  val doDisableFunc = (target: AjaxRequestTarget) => { log.debug("This link is disabled") }

  val doErrorFunc = (target: AjaxRequestTarget) => { log.debug("********Error occurred***********") }
  /*launch the Add Supplier dialog*/

  /**
   *  This method creates an ajax enabled input field
   */
  def textBox[T](markupid: String, model: IModel[BigDecimal], cls: java.lang.Class[T], settings: MSCompSettings, dsdEty: PreOrderArticleEntity, item: Item[PreOrderArticleEntity]): MSRichCurrTextField = {
    var textField: MSRichCurrTextField = null
    var decimals = 4

    if (markupid.equals("SpecialPRTxt")) {
      decimals = if (RootApp.countryBasedOnDB.equalsIgnoreCase("IN")) 2 else 4

      textField = MSRichCurrTextField(markupid, VarModel(dsdEty.specialPrice, dsdEty.specialPrice_=), decimals)(settings)
      textField.add(new AttributeModifier("tabindex", tabIndex + ""))
      textField.add(new CurrencyPatternFieldValidator())
      textField.add(new AjaxEventBehavior("onBlur") {
        def onEvent(target: AjaxRequestTarget) {
          target.getPage().visitChildren(classOf[FeedbackPanel], new IVisitor[FeedbackPanel, Void]() {
            override def component(component: FeedbackPanel, visit: IVisit[Void]) {
              if (component.isVisibleInHierarchy() && component.anyMessage()) {
                target.appendJavaScript("document.activeElement.id.select();")
                target.appendJavaScript("$(this).focus();")
                target.add(component);
              }
            }
          })

        }
      })
    } else if (markupid.equals("BuyingPRTxt")) {

      decimals = if (RootApp.countryBasedOnDB.equalsIgnoreCase("IN")) 2 else 4

      textField = MSRichCurrTextField(markupid, VarModel(dsdEty.buyingPrice, dsdEty.buyingPrice_=), decimals)(settings)
      textField.add(new AttributeModifier("tabindex", tabIndex + ""))
      textField.add(new CurrencyPatternFieldValidator())
      textField.add(new AjaxEventBehavior("onBlur") {
        def onEvent(target: AjaxRequestTarget) {
          target.getPage().visitChildren(classOf[FeedbackPanel], new IVisitor[FeedbackPanel, Void]() {
            override def component(component: FeedbackPanel, visit: IVisit[Void]) {
              if (component.isVisibleInHierarchy() && component.anyMessage()) {

                target.appendJavaScript("document.activeElement.id.select();")
                target.appendJavaScript("$(this).focus();")
                target.add(component);
              }
            }
          })

        }
      })

    } else if (markupid.equals("TargetTxt")) {
      textField = MSRichCurrTextField(markupid, VarModel(dsdEty.targetQty, dsdEty.targetQty_=), 2)(settings)
      textField.add(new AttributeModifier("tabindex", tabIndex + ""))
      tabIndex = tabIndex + 1
    }

    textField.add(new AjaxFormComponentUpdatingBehavior("onchange") {
      def onUpdate(target: AjaxRequestTarget) {
          ms.removeMsg(target)
        /** implementing moq factor for the entered grQty */
        if (dsdEty.targetQty < 0) dsdEty.targetQty_=(0)
        target.add(textField)
        if (!dsdEty.ArtStatus.equals("NEW")) {
          if (dsdEty.buyingPrice > 0) {
            dsdEty.ArtStatus = "ADD"
          }
          if (dsdEty.specialPrice > 0) {
            dsdEty.ArtStatus = "ADD"
          }
        }
        /** implementing moq factor for the entered grQty */
        ms.buttonPanel.enableEditProjStatus_=(true)
        ms.buttonPanel.enableSaveStatus_=(true);
        ms.buttonPanel.isRefreshEnable = (true);
        ms.buttonPanel.isPublishEnable=(true);
        
        
           
        if((projEntity.store_capture_to.after(new Date))){
          ms.buttonPanel.isPublishEnable=true
          if(DateUtil.isSameDay(projEntity.store_capture_to, new Date))
          {
           if( DateUtil.isCotTimeReached4xportDSD(projEntity.cot)){
              ms.buttonPanel.isPublishEnable=false
           }
           else{
             ms.buttonPanel.isPublishEnable=true
           }
          }       
        }
        else  if(DateUtil.isSameDay(projEntity.store_capture_to, new Date)){
          
          
           if( DateUtil.isCotTimeReached4xportDSD(projEntity.cot)){
              ms.buttonPanel.isPublishEnable=false
           }
           else{
             ms.buttonPanel.isPublishEnable=true
           }
          
        } else 
        ms.buttonPanel.isPublishEnable=false
      
          
        target.add(ms.buttonPanel.wmc)
        ms.removeMsg(target)
      } //end of onUpdate
    })

    //QC41922: Row selection and highlighting on Tabbing through fields    
    val js = "{$('table').find('.selected').removeClass('selected');$(this).parent().parent().addClass('selected');$(this).select(); }"
    textField.add(new AttributeModifier("onfocus", VarModel(js)))

    textField
  } //end of textField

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
        tempList.clear(); tempList.appendAll(masterList); masterList.clear()

        /** Sorting shall be done for any of the other columns First clear the current list*/

        var sortingAlg = this.getId() match {
          /*artNR number sorting*/
          case ("artnoLnk") if ascendingSort => (a1: PreOrderArticleEntity, a2: PreOrderArticleEntity) => if (a1.artNo < a2.artNo) true else false
          case ("artnoLnk") => (a1: PreOrderArticleEntity, a2: PreOrderArticleEntity) => if (a1.artNo > a2.artNo) true else false

          /*var number sorting*/
          case ("varnoLnk") if ascendingSort => (a1: PreOrderArticleEntity, a2: PreOrderArticleEntity) => if (a1.varNo < a2.varNo) true else false
          case ("varnoLnk") => (a1: PreOrderArticleEntity, a2: PreOrderArticleEntity) => if (a1.varNo > a2.varNo) true else false
          /*artNR number sorting*/
          case ("bundleNoLnk") if ascendingSort => (a1: PreOrderArticleEntity, a2: PreOrderArticleEntity) => if (a1.gebiNo < a2.gebiNo) true else false
          case ("bundleNoLnk") => (a1: PreOrderArticleEntity, a2: PreOrderArticleEntity) => if (a1.gebiNo > a2.gebiNo) true else false
          /*var number sorting*/
          case ("PretoCLnk") if ascendingSort => (a1: PreOrderArticleEntity, a2: PreOrderArticleEntity) => a1.store_capture_to.after(a2.store_capture_to)
          case ("PretoCLnk") => (a1: PreOrderArticleEntity, a2: PreOrderArticleEntity) => a2.store_capture_to.after(a1.store_capture_to)

          case ("articleDescriptionLnk") if ascendingSort => (a1: PreOrderArticleEntity, a2: PreOrderArticleEntity) => if (a1.artDesc < a2.artDesc) true else false
          case ("articleDescriptionLnk") => (a1: PreOrderArticleEntity, a2: PreOrderArticleEntity) => if (a1.artDesc > a2.artDesc) true else false

          case ("preSpecialPriceLnk") if ascendingSort => (a1: PreOrderArticleEntity, a2: PreOrderArticleEntity) => if (a1.specialPrice < a2.specialPrice) true else false
          case ("preSpecialPriceLnk") => (a1: PreOrderArticleEntity, a2: PreOrderArticleEntity) => if (a1.specialPrice > a2.specialPrice) true else false

          case ("preBuyingPriceLnk") if ascendingSort => (a1: PreOrderArticleEntity, a2: PreOrderArticleEntity) => if (a1.buyingPrice < a2.buyingPrice) true else false
          case ("preBuyingPriceLnk") => (a1: PreOrderArticleEntity, a2: PreOrderArticleEntity) => if (a1.buyingPrice > a2.buyingPrice) true else false

          case ("preTargetQtyLnk") if ascendingSort => (a1: PreOrderArticleEntity, a2: PreOrderArticleEntity) => if (a1.targetQty < a2.targetQty) true else false
          case ("preTargetQtyLnk") => (a1: PreOrderArticleEntity, a2: PreOrderArticleEntity) => if (a1.targetQty > a2.targetQty) true else false
         
          case ("maxLnk") if ascendingSort => (a1: PreOrderArticleEntity, a2: PreOrderArticleEntity) => a1.maxCheck.compareTo(a2.maxCheck) < 0
          case ("maxLnk") => (a1: PreOrderArticleEntity, a2: PreOrderArticleEntity) => a1.maxCheck.compareTo(a2.maxCheck) > 0
          
          case ("artBucLnk") if ascendingSort => (a1: PreOrderArticleEntity, a2: PreOrderArticleEntity) => if (a1.BUC < a2.BUC) true else false
          case ("artBucLnk") => (a1: PreOrderArticleEntity, a2: PreOrderArticleEntity) => if (a1.BUC > a2.BUC) true else false

          case ("commentLnk") if ascendingSort => (a1: PreOrderArticleEntity, a2: PreOrderArticleEntity) => if (a1.comment < a2.comment) true else false
          case ("commentLnk") => (a1: PreOrderArticleEntity, a2: PreOrderArticleEntity) => if (a1.comment > a2.comment) true else false
          case ("supNoLnk") if ascendingSort => (a1: PreOrderArticleEntity, a2: PreOrderArticleEntity) => if (a1.supNo < a2.supNo) true else false
          case ("supNoLnk") => (a1: PreOrderArticleEntity, a2: PreOrderArticleEntity) => if (a1.supNo > a2.supNo) true else false
          case ("storesLnk") if ascendingSort => (a1: PreOrderArticleEntity, a2: PreOrderArticleEntity) => if (a1.storeGroupName < a2.storeGroupName) true else false
          case ("storesLnk") => (a1: PreOrderArticleEntity, a2: PreOrderArticleEntity) => if (a1.storeGroupName > a2.storeGroupName) true else false
          

          case _ => (a1: PreOrderArticleEntity, a2: PreOrderArticleEntity) => true
        } //end of match

        //switch sorting order so that next time sorting will be done the other way round 
        ascendingSort = !ascendingSort
        masterList.appendAll(tempList.sortWith(sortingAlg))

        // tell the AJAX request target to render the container anew 
        target.add(mainwmc)
        target.appendJavaScript("$('input[tabindex=1]').select();")
      } //end of onClick
    } //end of MSIndicatingAjaxLink

    //to set user preferred column in panel 
    ms.rootSession.setUserPreferedColInPanel(msiAjaxLink, id, this)

    msiAjaxLink.setOutputMarkupId(true)
    linkMap += (id -> msiAjaxLink)
    msiAjaxLink
  } //end of createIndicatingAjaxLink

}