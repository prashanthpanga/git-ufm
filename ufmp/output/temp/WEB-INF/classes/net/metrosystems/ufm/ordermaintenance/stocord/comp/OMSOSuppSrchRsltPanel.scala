package net.metrosystems.ufm.ordermaintenance.stocord.comp


import net.metrosystems.ufm.ordermaintenance.entity.{OMFilterEntity, SuppResultEntity}
import net.metrosystems.ufm.dsd.DSDOrdScreen
import org.apache.wicket.markup.html.panel.Panel
import net.metrosystems.base.web.component.wmc.RowWMC
import org.apache.wicket.markup.html.form.RadioGroup
import org.apache.wicket.markup.html.form.Radio
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.markup.repeater.data.DataView
import scala.collection.JavaConversions.bufferAsJavaList
import org.apache.wicket.ajax.AjaxRequestTarget
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.component.link.MSIndicatingAjaxLink
import net.metrosystems.base.web.component.MSPagingNavigatorWithSizeControl
import org.apache.wicket.markup.repeater.data.ListDataProvider
import org.apache.wicket.markup.html.form.Form
import net.metrosystems.base.web.component.link.MSAjaxLink
import org.apache.wicket.markup.repeater.Item
import scala.collection.mutable.ListBuffer
import scala.collection.mutable.ListMap
import org.apache.wicket.ajax.markup.html.AjaxLink
import org.apache.wicket.model.Model
import net.metrosystems.base.web.component.label.MSLabel
import org.apache.wicket.ajax.AjaxEventBehavior
import net.metrosystems.base.web.model.VarModel
import net.metrosystems.base.web.component.radio.MSAjaxRadioButton
import net.metrosystems.base.web.component.radio.MSAjaxRadioGroup
import net.metrosystems.ufm.ordermaintenance.OMScreen
import net.metrosystems.ufm.preordering.PreOrderingScreen

class OMSOSuppSrchRsltPanel(id: String, var masterList: List[SuppResultEntity], parent: OMSOSuppSearchPanel, ms: OMScreen,grandPa:OMSOBasePanel) extends Panel(id) {

/*initializations*/
  var selSupEnty: SuppResultEntity = null
  var pageSize = 5

  var doCallNextButton = false

  var _masterList = ListBuffer[SuppResultEntity]()
  //Sort the master list suppliers in ascending order 
  _masterList.++=:(masterList.sortWith((a, b) => (a.supNo < b.supNo)))

  def getDoCallNextButton() = doCallNextButton
  
  selSupEnty=if(parent.fltrEnty.suppNo!=0 )_masterList.filter { supp => supp.supNo==parent.fltrEnty.suppNo.toInt }.head else null
  if (selSupEnty != null) {
    setSelectedParentObject(selSupEnty)
    selSupEnty.selected_=(true)
    // target.add( ms.yellowPanel.modalpanel.osBtnwmc)
  }
  /*create form, sGWmc and add their components to them*/
  val supResultForm = new Form("supResultForm")
  this add (supResultForm)
  supResultForm.setOutputMarkupId(true)

  val supRsltWmc = new WebMarkupContainer("supRsltWmc")
  supRsltWmc.setOutputMarkupId(true)
  supResultForm.add(supRsltWmc)

  // create Header Information
  var linkMap = ListMap[String, MSIndicatingAjaxLink[String] with java.io.Serializable]();
  supRsltWmc add createIndicatingAjaxLink("supNoLnk", linkMap)
  supRsltWmc add createIndicatingAjaxLink("supNameLnk", linkMap)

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
        masterList = Nil; masterList.++=(_masterList.toList);
        _masterList.clear();
        var sortingAlg = this.getId() match {
          case ("supNoLnk") if ascendingSort => (a1: SuppResultEntity, a2: SuppResultEntity) => if (a1.supNo < a2.supNo) true else false
          case ("supNoLnk") => (a1: SuppResultEntity, a2: SuppResultEntity) => if (a1.supNo > a2.supNo) true else false
          case ("supNameLnk") if ascendingSort => (a1: SuppResultEntity, a2: SuppResultEntity) => if (a1.supName < a2.supName) true else false
          case ("supNameLnk") => (a1: SuppResultEntity, a2: SuppResultEntity) => if (a1.supName > a2.supName) true else false
          case _ => (a1: SuppResultEntity, a2: SuppResultEntity) => true
        } //end of match
        //switch sorting order so that next time sorting will be done the other way round 
        ascendingSort = !ascendingSort
        _masterList.appendAll(masterList.sortWith(sortingAlg))
        // tell the AJAX request target to render the container anew 
        target.add(supRsltWmc)
        target.appendJavaScript("$('input[tabindex=1]').select();")
      } //end of onClick
    } //end of MSIndicatingAjaxLink
    msiAjaxLink.setOutputMarkupId(true)
    linkMap += (id -> msiAjaxLink)
    msiAjaxLink
  } //end of createIndicatingAjaxLink

  var supRadioGrp = MSAjaxRadioGroup[SuppResultEntity]("supRadioGrp", VarModel(selSupEnty, (sup: SuppResultEntity) => {
    selSupEnty = (sup)
  }), (target: AjaxRequestTarget) => {}, supRsltWmc)
  supRadioGrp.setRenderBodyOnly(false)
  supRadioGrp.setOutputMarkupId(true)

  supRsltWmc add (supRadioGrp)

  //start of list data provider and sup data view
  var ldv = new ListDataProvider[SuppResultEntity](_masterList)

  val supDataView = new DataView[SuppResultEntity]("supDataView", ldv) {
    val serialVersionUID = 1L
    @Override
    def populateItem(entity: Item[SuppResultEntity]) {
      //Reassign the page size, if user changes the page size 
      var isPageChanged = false
      var itemsPerPage = getItemsPerPage
      if (pageSize != itemsPerPage) {
        isPageChanged = true
        pageSize = itemsPerPage.toInt
      } //end of page size change check.
      val rowWmc = new RowWMC("rowWmc", entity)
      rowWmc.setOutputMarkupId(true)
      val supRsltEnty = entity.getModelObject()

      val supRadioBtn = MSAjaxRadioButton[SuppResultEntity]("supRadioBtn", VarModel(supRsltEnty, (sup: SuppResultEntity) => {
        selSupEnty = (sup)
      }), (target: AjaxRequestTarget) => {}, supRadioGrp)

      supRadioBtn.add(new AjaxEventBehavior("onchange") {
        def onEvent(target: AjaxRequestTarget): Unit = {
          log.info("Selected supplier is ..." + supRsltEnty.toString())
          setSelectedParentObject(supRsltEnty)
          if (selSupEnty != null) {
           
            parent.changeSup(selSupEnty, target)
            selSupEnty.selected_=(true)
           // target.add( ms.yellowPanel.modalpanel.osBtnwmc)
          }
        }
      })
      rowWmc add (supRadioBtn)
      rowWmc add (MSLabel("supNo", VarModel(supRsltEnty.supNo.toString())))
      rowWmc add (MSLabel("supName", VarModel(supRsltEnty.supName, supRsltEnty.supName_=)))
      entity add rowWmc
    }
  }
  supDataView.setItemsPerPage(pageSize)
  supRadioGrp.add(supDataView)

  /** Adding the supplier list pager */
  var supListPager = new MSPagingNavigatorWithSizeControl("pager", supDataView, linkMap.values.toList, true,
    (c: AjaxLink[String] with java.io.Serializable) => c.getId(),
    (c: AjaxLink[String]) => c.isVisible,
    (c: AjaxLink[String], s: Boolean) => c.setVisible(s)) {

    override protected def onAjaxEvent(target: AjaxRequestTarget): Unit = {
      super.onAjaxEvent(target)
      /* Set the proper parent once the page is changed.*/
      doInitialize
      supRadioGrp.add(supDataView)
      target add supRsltWmc
    } //end of onAjaxEvent 
  };

  supListPager.colSelectLnk.setVisibilityAllowed(false)
  supRadioGrp.add(supListPager)

  
  /**
   * Open the model dialog to create a new schedule
   */
  val addProject = MSAjaxLink("ok",
    (target: AjaxRequestTarget) => {
   //   log.info("Submit entity in project add panel : " + tempEnty + "with Mode : " + launch_mode)
      /*launch_mode match {
        case ms.MODE_NEW => doAddNewProject(target)
       // case ms.MODE_EDIT => doEditProject(target)
        //  case ms.MODE_CHNG_PER => doChangePeriod(target)
        //case ms.MODE_COPY => doCopyProject(target)
        case _ => log.debug("Requested launch_mode in ProjectAddPanel is not supported")
      }*/
      
      println(parent.fltrEnty.suppNo)
       ms.soBtnPnl.enableSaveStatus_=(true)
      target.add(ms.soPnl.ordWmc)
      target.add(ms.soPnl.artWmc)
      target.add(ms.soBtnPnl.wmc)
       ms.modal.close(target)
    },
    (target: AjaxRequestTarget) => {}, supResultForm)
  
   /**
   * Open the model dialog to edit a schedule
   */
  MSAjaxLink("cancel",
    (target: AjaxRequestTarget)=> { onAbort(target) },
    (target: AjaxRequestTarget)=> { onAbort(target) },
    supResultForm ) 

  def onAbort = (target: AjaxRequestTarget) => {
    log.trace("...called onAbort")
   // tempEnty = tempEnty
    
    parent.fltrEnty.suppNo_=(0)
     
      println(parent.fltrEnty.suppNo)
       ms.soBtnPnl.enableSaveStatus_=(false)
      target.add(ms.soPnl.ordWmc)
      target.add(ms.soPnl.artWmc)
      target.add(ms.soBtnPnl.wmc)
    target.add(ms.feedbackPanel)
   ms.modal.close(target)
  }
  def doInitialize = {
    try {
      if (_masterList.size > 0 && selSupEnty == null) {
        selSupEnty_=(parent.selSupEnty); log.debug("set proper selection object" + selSupEnty)
        supRadioGrp.setModelObject(selSupEnty)
      } //end of size check.

    } catch {
      case e: Exception => log.error(" set supplier Selection failed:" ,e)
    }
  } //end of doInitialize

  /**
   * sets the selected supplier
   */

  def setSelectedParentObject(selVO: SuppResultEntity): Unit = { parent.setSupplierResultEntity(selVO); selSupEnty = selVO ;parent.fltrEnty.suppNo_=(selVO.supNo) 
  /*if(parent.fltrEnty.ArtStatus!="NEW"){
    parent.fltrEnty.ArtStatus="ADD"
  }*/
    
  }

}