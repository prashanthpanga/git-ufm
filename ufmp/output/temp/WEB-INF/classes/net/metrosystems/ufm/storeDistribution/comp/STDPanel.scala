package net.metrosystems.ufm.storeDistribution.comp

import net.metrosystems.ufm.storeDistribution.entity.STDPanelEntityP
import org.apache.wicket.markup.html.panel.Panel
import net.metrosystems.ufm.storeDistribution.STDScreen
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.markup.html.WebMarkupContainer
import scala.collection.mutable.LinkedHashMap
import net.metrosystems.base.web.component.link.MSIndicatingAjaxLink
import scala.collection.mutable.ListBuffer
import scala.collection.JavaConverters._
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.markup.repeater.data.ListDataProvider
import org.apache.wicket.markup.repeater.Item
import org.apache.wicket.markup.repeater.data.DataView
import org.apache.wicket.ajax.AjaxEventBehavior
import net.metrosystems.base.web.component.wmc.RowWMC
import net.metrosystems.base.web.component.label.MSLabel
import net.metrosystems.base.web.model.VarModel
import net.metrosystems.base.web.component.util.MSCompSettings
import org.apache.wicket.model.IModel
import net.metrosystems.base.web.component.textfield.MSRichCurrTextField
import net.metrosystems.base.web.RootApp
import org.apache.wicket.AttributeModifier
import net.metrosystems.base.web.component.textfield.CurrencyPatternFieldValidator
import org.apache.wicket.markup.html.panel.FeedbackPanel
import org.apache.wicket.util.visit.IVisitor
import org.apache.wicket.util.visit.IVisit
import org.apache.wicket.ajax.form.AjaxFormComponentUpdatingBehavior
import scala.collection.mutable.LinkedHashMap
import scala.collection.mutable.ListBuffer
import scala.collection.JavaConverters._
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.ajax.markup.html.AjaxLink
import org.apache.wicket.markup.ComponentTag
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.markup.html.panel.Panel
import org.apache.wicket.markup.repeater.Item
import org.apache.wicket.markup.repeater.data.DataView
import org.apache.wicket.markup.repeater.data.ListDataProvider
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.behavior.TableClickSelectionBehavior
import net.metrosystems.base.web.behavior.TableHighlightBehavior
import net.metrosystems.base.web.component.MSPagingNavigatorWithSizeControl
import net.metrosystems.base.web.component.checkbox.MSCheckBox
import net.metrosystems.base.web.component.label.MSLabel
import net.metrosystems.base.web.component.link.MSIndicatingAjaxLink
import net.metrosystems.base.web.component.util.MSCompSettings
import net.metrosystems.base.web.component.wmc.RowWMC
import net.metrosystems.base.web.model.VarModel
import net.metrosystems.ufm.StoreExclusion.StoreExclusionScreen
import net.metrosystems.ufm.StoreExclusion.entity.StoreMaintEntity
import org.apache.wicket.ajax.AjaxEventBehavior
import net.metrosystems.base.web.component.checkbox.MSAjaxCheckBox
import org.apache.wicket.behavior.AttributeAppender
import net.metrosystems.base.util.StateChangeType
import net.metrosystems.ufm.storeDistribution.entity.STDPanelEntityP
import net.metrosystems.base.web.component.textfield.MSRichGenTextField
import org.apache.wicket.model.Model

class STDPanel(id: String, var storeList: List[STDPanelEntityP], selEntity: STDPanelEntityP, mainPage: STDScreen) extends Panel(id) {

  var tabIndex = 1
  if (selEntity != null) storeList.map { ele => ele.puar = selEntity.puar }

  var masterList = new ListBuffer[STDPanelEntityP]()
  var x: java.util.List[STDPanelEntityP] = (asJavaListConverter(masterList)).asJava

  var currArtIndex = -1
  var selectedRow: STDPanelEntityP = null

  var currArtListPage = 1
  /** Size of the page in page navigator for article list data view */
  var pageSize = 20

  sortingEntities
  //doInitialize
  def sortingEntities() = {
    masterList.clear()
    masterList.++=:(storeList)
    /**sorting the articles based on quantity*/
  } //end of sortingEntities

  /**
   * To Get Color Code Based On Margin Value
   */
  def getColorCode(share: Float) = {
    (share < 1.00) match {
      case true => getRedAttModifier
      case _    => getBlackAttModifier
    }
  } //end of getColorCode()

  /**
   * To set the black color font.
   */
  def getBlackAttModifier(): AttributeModifier = {
    var style = "color:black;"
    return new AttributeModifier("style", new Model[String](style))
  } //end of getBlackAttModifier

  /**
   * To set the red color font.
   */
  def getRedAttModifier(): AttributeModifier = {
    var style = "background-color:#FCB9B9; color:Red;"
    return new AttributeModifier("style", new Model[String](style))
  } //end of getRedAttModifier

  val form = new Form("storeLsForm")
  add(form)
  form.setOutputMarkupId(true)

  val mainwmc = new WebMarkupContainer("mainwmc")
  mainwmc.setOutputMarkupId(true)
  form.add(mainwmc)

  var linkMap = LinkedHashMap[String, MSIndicatingAjaxLink[String] with java.io.Serializable]()

  mainwmc add createIndicatingAjaxLink("grpBkzLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("grpStoreDescLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("shareLink", linkMap)
  mainwmc add createIndicatingAjaxLink("percentageLink", linkMap)

  var tempLiBuf = ListBuffer[STDPanelEntityP]()

  def createIndicatingAjaxLink(id: String, linkMap: LinkedHashMap[String, MSIndicatingAjaxLink[String] with java.io.Serializable]) = {
    /**
     * The ascendingSort variable stores the sorting order and switches to the other value after a
     * sorting has been done.
     */
    var ascendingSort = false

    // A new Link is being created with the sorting mechanism inside the onClick method 
    val msiAjaxLink = new MSIndicatingAjaxLink[String](id) with java.io.Serializable {
      def onClick(target: AjaxRequestTarget) {

        tempLiBuf.clear(); tempLiBuf.appendAll(masterList); masterList.clear()

        var sortingAlg = this.getId() match {

          case ("grpBkzLnk") if ascendingSort => (a1: STDPanelEntityP, a2: STDPanelEntityP) => if (a1.StoreInfoEntity.storeid < a2.StoreInfoEntity.storeid) true else false
          case ("grpBkzLnk") => (a1: STDPanelEntityP, a2: STDPanelEntityP) => if (a1.StoreInfoEntity.storeid > a2.StoreInfoEntity.storeid) true else false

          case ("grpStoreDescLnk") if ascendingSort => (a1: STDPanelEntityP, a2: STDPanelEntityP) => if (a1.StoreInfoEntity.store_desc < a2.StoreInfoEntity.store_desc) true else false
          case ("grpStoreDescLnk") => (a1: STDPanelEntityP, a2: STDPanelEntityP) => if (a1.StoreInfoEntity.store_desc > a2.StoreInfoEntity.store_desc) true else false

          case ("shareLink") if ascendingSort => (a1: STDPanelEntityP, a2: STDPanelEntityP) => if (a1.StoreInfoEntity.share < a2.StoreInfoEntity.share) true else false
          case ("shareLink") => (a1: STDPanelEntityP, a2: STDPanelEntityP) => if (a1.StoreInfoEntity.share > a2.StoreInfoEntity.share) true else false

          case ("percentageLink") if ascendingSort => (a1: STDPanelEntityP, a2: STDPanelEntityP) => if (a1.StoreInfoEntity.percentage < a2.StoreInfoEntity.percentage) true else false
          case ("percentageLink") => (a1: STDPanelEntityP, a2: STDPanelEntityP) => if (a1.StoreInfoEntity.percentage > a2.StoreInfoEntity.percentage) true else false

        } //end of match

        /**switch sorting order so that next time sorting will be done the other way round */
        ascendingSort = !ascendingSort
        masterList.appendAll(tempLiBuf.sortWith(sortingAlg))

        /** tell the AJAX request target to render the container anew */
        target.add(mainwmc)
        target.appendJavaScript("$('input[tabindex=1]').select();")
      } //end of onClick

    } //end of MSIndicatingAjaxLink
    msiAjaxLink.setOutputMarkupId(true)
    linkMap += (id -> msiAjaxLink)
    msiAjaxLink
  } //end of createIndicatingAjaxLink

  var ldv = new ListDataProvider[STDPanelEntityP](x)

  var stListDataView = new DataView[STDPanelEntityP]("storeList", ldv) {
    val serialVersionUID = 1L

    @Override
    def populateItem(item: Item[STDPanelEntityP]) {
      /**Reassign the page size, if user changes the page size */
      var isPageChanged = false
      var itemsPerPage = getItemsPerPage
      if (pageSize != itemsPerPage) {
        isPageChanged = true
        pageSize = itemsPerPage.toInt
      } //end of page size change check.

      /** To capture the selected row/object in the data view */
      item.add(new AjaxEventBehavior("onclick") {
        def onEvent(target: AjaxRequestTarget) {
          selectedRow = item.getModelObject()
          target.add(mainPage.btnPanel.artWmc)

        }
      })

      /**
       * This WebMarkupContainer will hold a master record and all of the detail records
       * this is necessary if one needs to do something which shall effect a master record
       * and all its detail records e.g. even/odd colorscheme
       */

      val wmc = new RowWMC("wmc", item, () => {
        val absoluteIndex = masterList.indexOf(selectedRow)
        val relIndex = absoluteIndex % (getItemsPerPage())
        relIndex.toInt
      })
      var temp = 0f
      wmc.setOutputMarkupId(true)
      item add wmc

      val stEnty = item.getModelObject()

      wmc add (MSLabel("grpBkz", VarModel(stEnty.StoreInfoEntity.storeid.toString())))

      wmc add (new MSLabel("grpStoreDesc", VarModel(stEnty.StoreInfoEntity.store_desc)).setVisible(linkMap.get("grpStoreDescLnk").get.isVisible))

      wmc add (new MSLabel("storePercentage", VarModel(stEnty.StoreInfoEntity.percentage)).setVisible(linkMap.get("percentageLink").get.isVisible))

      var vModelQty1 = VarModel(stEnty.StoreInfoEntity.share, stEnty.StoreInfoEntity.share_=)
      var shareqty = createTextField("storeShare", vModelQty1, wmc, stEnty, item)
      wmc.add(shareqty.add(getColorCode(stEnty.StoreInfoEntity.share)))

      item add wmc
      item.setOutputMarkupId(true)

    } //end of populateItem
  }
  /*UFM-524 Usability - Ease up screen handling by saving number of lines user-screen individual*/
  val userPreferedRows=mainPage.rootSession.getUserPreferedRowsInDB(this.getClass.getSimpleName)
  if(userPreferedRows!=0)pageSize=userPreferedRows
  stListDataView.setItemsPerPage(pageSize)

  //end of createDataView  
  mainwmc.add(stListDataView)

  mainwmc.add(new TableClickSelectionBehavior("#pageList"))
  mainwmc.add(new TableHighlightBehavior("#pageList"))

  
  
  var pager = new MSPagingNavigatorWithSizeControl("pager", stListDataView, linkMap.values.toList, false,
    (c: AjaxLink[String] with java.io.Serializable) => c.asInstanceOf[MSIndicatingAjaxLink[String]].getMarkup().get(2).asInstanceOf[ComponentTag].getAttribute("key"),
    (c: AjaxLink[String]) => c.isVisible,
    (c: AjaxLink[String], s: Boolean) => {
      /* When the user changes his preferences in the column selector then capture his preferences and store in map.  
       To re render the screen with same columns when user launches the screen next time. */
      //     ms.rootSession.captureAndSetUserPreferenceinMap(c,s,this)
      c.setVisible(s)
    },this.getClass.getSimpleName) {

    override protected def onAjaxEvent(target: AjaxRequestTarget): Unit = {
      super.onAjaxEvent(target)
      //            mainwmc.add(stListDataView)
                  doInitialize
      target add mainwmc
      // First record in the current page is treated as selected parent this is necessary to jump to first Row after changing to a new page
      target.appendJavaScript("$('input[tabindex=1]').select();")
    } //end of onAjaxEvent 
  } //end of artListPager
  pager.colSelectLnk.setVisible(false)
  mainwmc.add(pager)


  /**
   *  This method creates an ajax enabled input field
   *
   *
   */
  def createTextField[T](markupid: String, model: IModel[T], container: WebMarkupContainer, sqae: STDPanelEntityP, item: Item[STDPanelEntityP]): MSRichGenTextField[T] = {
    var decimals = 2
    val textField = MSRichGenTextField(markupid, model, container)
    textField.add(new AttributeModifier("tabindex", tabIndex + ""))
    // textField.add(new CurrencyPatternFieldValidator())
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

    textField.add(new AjaxFormComponentUpdatingBehavior("onchange") {
      def onUpdate(target: AjaxRequestTarget) {
        mainPage.removeMsg(target)

        sqae.changeType = StateChangeType.UPDATE
        mainPage.buttonPanel.setSaveButtonStatus(true, target)
        target.add(textField)
        mainPage.removeMsg(target)
      } //end of onUpdate
    })

    //QC41922: Row selection and highlighting on Tabbing through fields    
    val js = "{$('table').find('.selected').removeClass('selected');$(this).parent().parent().addClass('selected');$(this).select(); }"
    textField.add(new AttributeModifier("onfocus", VarModel(js)))

    textField
  }

  def doInitialize = {
    (masterList.size > 0) match {
      case true => selectedRow = masterList.head
      case _    => /* Nothing to do */
    }

  }

}