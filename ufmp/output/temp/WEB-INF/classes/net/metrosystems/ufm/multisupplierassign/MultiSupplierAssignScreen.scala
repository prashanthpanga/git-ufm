package net.metrosystems.ufm.multisupplierassign

import org.apache.wicket.request.mapper.parameter.PageParameters
import net.metrosystems.base.util.DateUtil
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.RootApp
import net.metrosystems.base.web.RootWebpage
import net.metrosystems.base.web.session.RootSession
import net.metrosystems.ufm.multisupplierassign.entity.MultiSupplierAssignSelFilterEntity
import net.metrosystems.ufm.multisupplierassign.comp.MultiSupplierAssignYellowPanel
import org.apache.wicket.markup.html.image.Image
import org.apache.wicket.request.resource.ContextRelativeResource
import net.metrosystems.ufm.multisupplierassign.entity.MultiSupplierAssignSelFilterEntity
import org.apache.wicket.markup.html.WebMarkupContainer
import net.metrosystems.ufm.multisupplierassign.entity.MultiSupplierAssignEntity
import org.apache.wicket.markup.repeater.RepeatingView
import scala.collection.mutable.ListBuffer
import scala.collection.JavaConversions._
import net.metrosystems.ufm.multisupplierassign.entity.MultiSupplierEntity
import net.metrosystems.base.web.model.VarModel
import net.metrosystems.ufm.multisupplierassign.comp.MultiSupplierAssignArtPanel
import org.apache.wicket.ajax.AjaxRequestTarget
import java.sql.SQLException
import scala.collection.JavaConversions.bufferAsJavaList
import net.metrosystems.ufm.multisupplierassign.entity.MultiSupplierAssignGlue
import net.metrosystems.ufm.common.masterdata.AssortmentEntity
import scala.collection.mutable.HashMap
import net.metrosystems.ufm.multisupplierassign.entity.MultiSupplierAssignSelFilterEntity


class MultiSupplierAssignScreen(val pageParameters: PageParameters = new PageParameters()) extends RootWebpage(pageParameters) {

 def pageCaption: String = getKeyVal("menu_multi_supplier_assign")
  def content(): String = { "Multi Supplier Assign Screen" }
 var filterImg = false
  
 var SuppAssignArtDcsuppList = List[MultiSupplierAssignEntity]()
 var tempFltrEnty: MultiSupplierAssignSelFilterEntity = null
  var tempModalFltrEnty: MultiSupplierAssignEntity = null
  val assrtProdutMap = new HashMap[String, Int]
 /** Get the list of available Assortments  w.r.t user rights from the database */
  val assrtdbList: List[AssortmentEntity] = rootSession.userAssortments
  
   lazy val pageParams = loadPageParams
   
    for (assortment <- assrtdbList) {
    assrtProdutMap += (assortment.assrtName) -> assortment.projektID
  } //end of assortment list 

  def loadPageParams = {
     /** Initial values (puar and valid from) assigned to PMYellow panel */
      val eksg = rootSession.getEksg()
      rootPageParameters.set("paramPUAR", if (!pageParameters.get("paramPUAR").isNull()) pageParameters.get("paramPUAR").toString() else eksg)
      rootPageParameters.set("paramAssortment", if (!pageParameters.get("paramAssortment").isNull()) pageParameters.get("paramAssortment").toString() else "")
      rootPageParameters.set("paramArtNos", if (!pageParameters.get("paramArtNos").isNull()) pageParameters.get("paramArtNos").toString() else "")
      rootPageParameters.set("paramDcNo", if (!pageParameters.get("paramDcNum").isNull()) pageParameters.get("paramDcNum").toString() else "")
      rootPageParameters.set("paramMultiSupps", if (!pageParameters.get("prmMultiSuppsCheck").isNull()) pageParameters.get("prmMultiSuppsCheck").toBoolean() else true)
      rootPageParameters.set("paramOnlyZero", if (!pageParameters.get("prmZeroQtyCheck").isNull()) pageParameters.get("prmZeroQtyCheck").toBoolean() else false)
         
    rootPageParameters
  } //end of determinePageParam 
  
 val session = getSession().asInstanceOf[RootSession]
 var suppAssignGlue = new MultiSupplierAssignGlue()
 
  val df = rootSession.dateFormat
  
  /** To decide whether the search results need to be shown or not */
  var showData = false;
 
  /** Yellow Panel --Button Panel and Empty image */
  var yelPanel: MultiSupplierAssignYellowPanel = null
  def yellowPanel = getYellowPanel
  def getYellowPanel(): MultiSupplierAssignYellowPanel = {
    if (yelPanel == null) { yelPanel = new MultiSupplierAssignYellowPanel("yellowPanel", pageParams, this) }
    yelPanel
  } //end getYellowpanel
  
   var btnPanel: MultiSupplierAssignButtonPanel = null
  def buttonPanel = getButtonPanel
  def getButtonPanel: MultiSupplierAssignButtonPanel = {
    if (btnPanel == null) { btnPanel = new MultiSupplierAssignButtonPanel("buttonPanel", this) }
    btnPanel
  } //end getButtonPanel
  
   val img = new Image("empty", new ContextRelativeResource("/img/emptySet.png"))
  img.setVisible(!showData)
  this.add(img)
  
  

  /**create Glue object with selected filter entity*/

  /**
   * Switch webmarkupcontainer's On/Off
   */
  def setVisibilityStatus(): Unit = {
    if (lbPFArtList.size == 0) {
     
      this.showData = false
      img.setVisible(true)
    } else {
      this.showData = true
      img.setVisible(false)
    }
  } //end of setVisibilityStatus
   
   /**
   * To get the filter entity
   */
  def getSelFilterEntity(): Option[MultiSupplierAssignSelFilterEntity] = {
    var entity: Option[MultiSupplierAssignSelFilterEntity] = None
    /** main filter criteria */
    var prmPuar = pageParameters.get("paramPUAR").toString()
    var prmAssortment = pageParameters.get("paramAssortment").toString()
    var prmArtNo = pageParameters.get("paramArtNos").toString()
    var prmDcNum = pageParameters.get("paramDcNum").toString()
    var prmArtDesc = pageParameters.get("paramArtDesc").toString()
    var prmMultiSuppCheck = pageParameters.get("prmMultiSuppsCheck").toBoolean()
     var prmZeroQtyCheck = pageParameters.get("prmZeroQtyCheck").toBoolean()
    
    /** create filter panel with selected data */
    entity = Some(MultiSupplierAssignSelFilterEntity(
      if (prmPuar != null) prmPuar.toInt else 0,
      prmAssortment,
      prmArtNo,
      prmArtDesc,
      prmDcNum,
      prmMultiSuppCheck,
      prmZeroQtyCheck
      ))
    /**set user name*/
    //      entity.get.userID_=(getUserName())
    //set the update bubp value in isBubpToCB
    entity
  } //end of getFilterEntity

  val selFLEnty = getSelFilterEntity
        
  var lbPFArtList=ListBuffer[MultiSupplierAssignEntity]()
  
  /**Get the selected filter data information*/
  getSelFlEntyInfo()

  def getSelFlEntyInfo(): Unit = {
    val isFromFilter = pageParameters.get("isFromFilter").toString
    if (isFromFilter != null && isFromFilter.equals("true")) {
      try {
        var proId=0
        var filtertedAssort  =List[AssortmentEntity]()
        lbPFArtList.clear()
         if (selFLEnty.get.assortment!=null && !selFLEnty.get.assortment.equals(""))  proId= assrtProdutMap.get(selFLEnty.get.assortment).get  
         if(RootApp.isSTASTypeCheck.equalsIgnoreCase("J")){
          filtertedAssort=assrtdbList.filter(ele=> (ele.puar == selFLEnty.get.puar)).filter(ele => (ele.assortType==0 || ele.assortType==1 || ele.assortType==2 || ele.assortType==3))
         }
         else{
          filtertedAssort=assrtdbList.filter(ele=> (ele.puar == selFLEnty.get.puar)).filter(ele => (ele.assortType==0 || ele.assortType==1 || ele.assortType==3))
         }
          lbPFArtList = suppAssignGlue.doLoadAllArtSuppDc(selFLEnty.get,proId,filtertedAssort)
       
      } catch {
        case se: SQLException =>
          log.error("Loading article is failed :" , se)
          lbPFArtList = ListBuffer[MultiSupplierAssignEntity]()
        case e: Exception =>
          log.error(" Loading article is failed :" ,e)
          lbPFArtList = ListBuffer[MultiSupplierAssignEntity]()
          showMsg("Please wait, while the Multi supplier asignment is Loading...", "error")
      }
    }
  }
  
  
   def doSync(target: AjaxRequestTarget) {
     try{
       var result=1
       var masterListTodel= ListBuffer[MultiSupplierAssignEntity]()
      var userId = getSession().asInstanceOf[RootSession].userId
      if (userId.length() > 12) {
        userId = userId.substring(0, 12)
      }
     //* getting of articles which to be deleted when user made percentage to zero from 100/
     val filteredMasterList= suppArtPanel._masterList.filter(ele=> (ele.totalPercentVal>0 && ele.stateChange==true))
     filteredMasterList.foreach(ele=>{
       var sum=0
       ele.suppList.foreach { ele => sum += ele.percentage.toInt }
       if(ele.totalPercentVal>0 && sum==0) masterListTodel+=ele
       
     })     
   
     //* articles which percentages are changed /
     val masterList= suppArtPanel._masterList.filter(ele=> (ele.roundStatus==true && ele.stateChange==true))
     
     if (masterList.size > 0) {
      result = suppAssignGlue.doSaveOrUpdate(masterList, userId)
      }
      if (masterListTodel.size > 0) {
       masterListTodel.foreach(suppele=>{
         
         result = suppAssignGlue.deleteParentChildRecordSuppEnty(suppele, userId)
      
       }) 
      }
     result match {
          case 0  => {log.info("MultiSupplierAssignment saved/updated successfully ")
                      showInfoMsg(getKeyVal("supplierPercentageAssignmentsuccess"), target)
                     }
          case -1 => showErrorMsg("Save is aborted", target)
          case _  => {log.info("no changes to Orders for saved/update ")
            showInfoMsg(getKeyVal("nochangesToSave"), target)
          }
        } // end of match
      suppArtPanel._masterList.foreach(a =>  {
      a.stateChange=false
      a.roundStatus=false
      a.suppList.foreach(ele=>
      {
        ele.updateStatus=false
      })
    })
    doRefresh(target)
  }
     catch {
      case e: Exception => {
        log.error(" doSave() save failed ", e)
        showErrorMsg("Save Operation Aborted " + e, target)

      }
    }
   }
 
  val showDataWmc = new WebMarkupContainer("showDataWmc") {
    override protected def onConfigure() = {
      setVisibilityAllowed(showData)
    }
  } //end of showDataWmc  def   
  showDataWmc.setOutputMarkupId(true)
  showDataWmc.setOutputMarkupPlaceholderTag(true)
 
  var suppArtPanel: MultiSupplierAssignArtPanel = getSupplierAssignArtPanel

  def getSupplierAssignArtPanel: MultiSupplierAssignArtPanel = {
    if (lbPFArtList != null && !lbPFArtList.isEmpty) {
      suppArtPanel = new MultiSupplierAssignArtPanel("suppAssignArtPanel", lbPFArtList, this)
      suppArtPanel.selectedRow = suppArtPanel._masterList.head
    showDataWmc.add(suppArtPanel)
     buttonPanel.isBtnPanelVisiable = true
    } 
    suppArtPanel
  }
 
  //change the visibility
  setVisibilityStatus
  
  /**
   * updates order panel and yellow panel
   * called when save button is clicked on button panel
   */
   def doRefresh(target: AjaxRequestTarget) = {
    log.info("multi supplier called doRefresh() method......")
    removeMsg(target)
     var proId=0
     var filtertedAssort  =List[AssortmentEntity]()
     lbPFArtList.clear()
     if (selFLEnty.get.assortment!=null && !selFLEnty.get.assortment.equals(""))  proId= assrtProdutMap.get(selFLEnty.get.assortment).get
     if(RootApp.isSTASTypeCheck.equalsIgnoreCase("J")){
     filtertedAssort=assrtdbList.filter(ele=> (ele.puar == selFLEnty.get.puar)).filter(ele => (ele.assortType==0 ||  ele.assortType==1 || ele.assortType==2 || ele.assortType==3))
     }
     else{
     filtertedAssort=assrtdbList.filter(ele=> (ele.puar == selFLEnty.get.puar)).filter(ele => (ele.assortType==0 || ele.assortType==1 || ele.assortType==3))
     }
     lbPFArtList = suppAssignGlue.doLoadAllArtSuppDc(selFLEnty.get,proId,filtertedAssort)
     if (!lbPFArtList.isEmpty) {
      if (suppArtPanel._masterList!=null) suppArtPanel._masterList.clear()
       lbPFArtList.foreach(ele=>{
       ele.getSignalCodeForPerCentCheck()
       if(ele.traficLightequal100 == true){
         val supWithQuantity = ele.suppList.filter(ele => ele.percentage>0.00).sortWith((x, y) => x.percentage > y.percentage) 
         val supWithOutQuantity = ele.suppList.filter(ele => ele.percentage ==0.00).sortBy(_.supNo )
         ele.suppList.clear()
         ele.suppList ++=(supWithQuantity++=supWithOutQuantity)
       }else{
        ele.suppList= ele.suppList.sortBy(_.supNo)
        } 
     })
     lbPFArtList= lbPFArtList.sortBy { ele =>( ele.artNr,ele.varNr,ele.gebiNr,ele.dcNr)}
     suppArtPanel._masterList.++=(lbPFArtList.sortBy(!_.traficLightequal100==true))
     suppArtPanel.selectedArticle = suppArtPanel._masterList.head
      target.add(suppArtPanel.mainwmc)
      //display the record information message     
    }
    setVisibilityStatus
  } //end of doRefresh
  
def showMsg(msg: String, msgType: String): Unit = {
    msgType match {
      case "info" => info(msg)
      case "error" => error(msg)
      case _ => "Not supported type"
    } //end of match
    add(feedbackPanel)
  } //end of showMsg 
  
  
   /**
   * To do the initial operations of a page
   */
  override def onInitialize() {
    log.info("entering onInitialize()")
    super.onInitialize()
    this add showDataWmc
    log.info("leaving onInitialize()")
  } //end of onInitialize
}