  package net.metrosystems.ufm.storeDistribution
import net.metrosystems.base.web.RootWebpage
import net.metrosystems.base.web.session.RootSession
import net.metrosystems.ufm.storeDistribution.comp.STDYellowPanel
import org.apache.wicket.request.mapper.parameter.PageParameters
import net.metrosystems.ufm.common.masterdata.AssortmentEntity
import org.apache.wicket.request.resource.ContextRelativeResource
import org.apache.wicket.markup.html.image.Image
import org.apache.wicket.markup.html.WebMarkupContainer
import scala.collection.mutable.ListBuffer
import net.metrosystems.ufm.storeDistribution.entity.STDPanelEntity
import net.metrosystems.ufm.common.masterdata.StoreInfoGlue
import net.metrosystems.base.web.RootApp
import net.metrosystems.ufm.orderinfo.entity.StoreSearchEntity
import net.metrosystems.ufm.storeDistribution.comp.STDPanel
import net.metrosystems.ufm.storeDistribution.entity.STDFilterEntity
import net.metrosystems.ufm.common.masterdata.StoreInfoEntity
import net.metrosystems.ufm.storeDistribution.entity.STDPanelEntityP
import org.apache.wicket.ajax.AjaxRequestTarget
import net.metrosystems.ufm.storeDistribution.entity.STDGlue
import net.metrosystems.ufm.storeDistribution.entity.STDOPerations
import net.metrosystems.ufm.common.util.UFMUtils
import net.metrosystems.ufm.storeDistribution.entity.STDPanelEntityP
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.RootAppConstants


class STDScreen(val pageParameters: PageParameters = new PageParameters()) extends RootWebpage(pageParameters) {

  def pageCaption: String = { getKeyVal("mainmenu_store_Distribution") } 
  def content(): String = { getKeyVal("mainmenu_store_Distribution") }

  
  /**To capture session and get list of assortments**/
  val session = getSession().asInstanceOf[RootSession]
  
  /** To decide whether the search results need to be shown or not */
  var isStoreListVisible = false
  
  val assrtdbList: List[AssortmentEntity] = session.userAssortments
  
  /* *//**Get the store information in the form Hash map ,store id and store name*//*
  var storeInfo = ListMap(rootSession.userStoresInfo.toSeq.sortBy(_._1).reverse: _*)*/
  
  var FromFilter = false
  
 val operation = new STDOPerations(this)
 
   
 val storeInfoList = (stInfoEnty: StoreInfoEntity) => STDPanelEntityP(115,STDPanelEntity(stInfoEnty.stNr,stInfoEnty.stName,stInfoEnty.stHierLfd,1,0,0))
   
  var storeInfoGlue: StoreInfoGlue = new StoreInfoGlue()

 /** Getting All the store list from storeInfoGlue/proxyMD....  **/
  var allStores: ListBuffer[STDPanelEntityP] = null;
  if (true) { 
    allStores = (ListBuffer().++=:(RootApp.proxyMD.getStoreInfoMap().values.toList.map(ele => storeInfoList(ele)))).sortBy(_.StoreInfoEntity.storeid) }
  else { 
    allStores = (ListBuffer().++=:(storeInfoGlue.getAllStoresInfoMap().values.toList.map(ele => storeInfoList(ele)))).sortBy(_.StoreInfoEntity.storeid) }
  
 
  
  /** Yellow Panel --Button Panel and Empty image */
  var yelPanel: STDYellowPanel = null
  def yellowPanel = getYellowPanel
  def getYellowPanel(): STDYellowPanel = {
    if (yelPanel == null) { yelPanel = new STDYellowPanel("yellowPanel", pageParams, this) }
    yelPanel
  } //end getYellowpanel
  
  
  /**Button  Panel creation**/
  var btnPanel: STDButtonPanel = null
  def buttonPanel = getButtonPanel
  def getButtonPanel: STDButtonPanel = {
    if (btnPanel == null) { btnPanel = new STDButtonPanel("buttonPanel", this) }
    btnPanel
  } //end getButtonPanel
  
  
  
  
  /**
   * Switch webmarkupcontainer's On/Off
   */
  def setVisibilityStatus(): Unit = {
     if (pageParams.get("isFromFilter").isNull){
         isStoreListVisible=false
      img.setVisible(true)
    showDataWmc.setVisible(false)
     }else{
       isStoreListVisible=true
       img.setVisible(false)
    showDataWmc.setVisible(true)
     }
  }

  
  /**
   * The lazy val is initialized on demand when first time they are used.
   * The pageParams variable calls determinePageParam method to set all the
   * parameters that are needed for Stock Assignment. If determinePageParam
   * is defined as variable it will not be available to pass it to yellow panel
   * so it is defined as a method
   */
  
  lazy val pageParams = loadPageParams

  def loadPageParams = {
    
    var isFromFilter = if(!pageParameters.get("isFromFilter").isNull() && !pageParameters.get("isFromFilter").equals("")) pageParameters.get("isFromFilter").toString
    if (isFromFilter != null && isFromFilter.equals("true")) {
       val puar = pageParameters.get("paramPUAR").toString()

       pageParameters
      
    }else{
      if (!pageParameters.get("paramPUAR").isNull) { rootPageParameters.set("paramPUAR", pageParameters.get("paramPUAR").toString) }
    else {val selPuarOpt = rootSession.capture.get(rootSession.sel_puar)
    val selPuar = (selPuarOpt != None) match { case true => checkEksg(selPuarOpt.get.asInstanceOf[Int]); case false => rootSession.getEksg() }
    val saPuarSet = assrtdbList.sortWith((a, b) => a.puar < b.puar).groupBy(_.puar).keySet
    rootPageParameters.set("paramPUAR", saPuarSet.contains(selPuar) match {
      case true => selPuar
      case _    => if (saPuarSet.size >= 1) saPuarSet.head else 0
    })}
    }
    if (!pageParameters.get("paramPUAR").isNull) { rootPageParameters.set("paramPUAR", pageParameters.get("paramPUAR").toString) }
    else {val selPuarOpt = rootSession.capture.get(rootSession.sel_puar)
    val selPuar = (selPuarOpt != None) match { case true => checkEksg(selPuarOpt.get.asInstanceOf[Int]); case false => rootSession.getEksg() }
    val saPuarSet = assrtdbList.sortWith((a, b) => a.puar < b.puar).groupBy(_.puar).keySet
    rootPageParameters.set("paramPUAR", saPuarSet.contains(selPuar) match {
      case true => selPuar
      case _    => if (saPuarSet.size >= 1) saPuarSet.head else 0
    })}

  }
  
  /** To Display Pie image when the screen is launched first time ....  **/
   val img = new Image("empty", new ContextRelativeResource("/img/emptySet.png"))
  img.setVisible(!isStoreListVisible)
  img.setOutputMarkupId(true)
  img.setOutputMarkupPlaceholderTag(true)
  this.add(img)
  
  
  
  
 
   /**
   * creating the DIV Blocks, so one can address the Storegroup Block
   */
  val showDataWmc = new WebMarkupContainer("DataWmc") {
    override protected def onConfigure() = {
      setVisibilityAllowed(isStoreListVisible)
    }
  } 
  showDataWmc.setOutputMarkupId(true)
  showDataWmc.setOutputMarkupPlaceholderTag(true)
  this add showDataWmc
  
  
  //change the visibility 
  setVisibilityStatus
  
  
  
  /**
   * To get the filter entity
   */ 
  
  def getSelFilterEntity(): STDPanelEntityP = {
    var entity: STDFilterEntity = null
    var entity1:STDPanelEntityP = null
    val isFromFilter = pageParams.get("isFromFilter").toString
    if ((isFromFilter != null && isFromFilter.equals("true"))) {
      val paramPUAR = pageParams.get("paramPUAR").toString()
      /** create filter panel with selected data */
      entity = STDFilterEntity(paramPUAR.toInt)
      entity1=new STDPanelEntityP(entity.puar,null)
      entity1    
  }
    entity1
  }
  
  var selFLEnty = getSelFilterEntity()
  
  val storeGlue = new STDGlue(getLoggedInUserID())
  
  var dbSaveList = getDbList(selFLEnty,allStores)
 
 
 var finaldBList = getFinalDbList(dbSaveList,allStores)
  /** Calculating share value percentage....  **/
  if (finaldBList.size > 0) {
    log.debug("Calculating share value percentage is  triggered")
    log.info(s"${RootAppConstants.TRANS_BEGIN} Calculating share value percentage process started")
    val sumOfAllStShare = finaldBList.filter(_.StoreInfoEntity.share > 0).foldLeft(0f)(_ + _.StoreInfoEntity.share)
    finaldBList.filter(_.StoreInfoEntity.share > 0).foreach(eleSt => {
      eleSt.StoreInfoEntity.percentage = UFMUtils.RoundFloat(((eleSt.StoreInfoEntity.share / sumOfAllStShare) * 100), 2) 
    })
    val percentageCount = finaldBList.filter(_.StoreInfoEntity.percentage > 0).foldLeft(0f)(_ + _.StoreInfoEntity.percentage)
    val oneHundread:Float=100
    val highestValue =finaldBList.map(ele => ele.StoreInfoEntity.percentage).max
    val shareValue = finaldBList.map(ele => ele.StoreInfoEntity.share).max
    if( shareValue > 1.00){
    if(percentageCount < 100.00){   
      val negativeCount = oneHundread - percentageCount
       finaldBList.foreach{ele =>
         if(ele.StoreInfoEntity.percentage== highestValue)
           ele.StoreInfoEntity.percentage= ele.StoreInfoEntity.percentage + negativeCount }
    }else{
      val extraValue = percentageCount-oneHundread
      finaldBList.foreach{ele =>
         if(ele.StoreInfoEntity.percentage== highestValue)
           ele.StoreInfoEntity.percentage= ele.StoreInfoEntity.percentage -  extraValue }
      
    }
    }
    log.info(s"${RootAppConstants.TRANS_END} Calculating share value percentage process ended")
  }
  
  var storePanel: STDPanel = getStorePanel

  def getStorePanel: STDPanel = {
    if (finaldBList != null && !finaldBList.isEmpty) {
      storePanel = new STDPanel("storePanel", finaldBList.toList,selFLEnty, this)
      showDataWmc.add(storePanel)
    }else{
      storePanel = new STDPanel("storePanel", allStores.toList,selFLEnty, this)
      showDataWmc.add(storePanel)
    }
    storePanel
  } //end of 
 
 
  /** Adding and Removing of Stores based on proxyMD Store_ids....  **/
   def getFinalDbList(dbList:ListBuffer[STDPanelEntityP],allStores: ListBuffer[STDPanelEntityP]):ListBuffer[STDPanelEntityP]={
    log.debug("Adding and Removing of Stores based on proxyMD Store_ids  is  triggered")
    log.info(s"${RootAppConstants.TRANS_BEGIN} Adding and Removing of Stores based on proxyMD Stores process started")
    var commonList = new ListBuffer[STDPanelEntityP]()
    var delList = new ListBuffer[STDPanelEntityP]()
   val hierlfd=allStores.map(ele => ele.StoreInfoEntity.hier_lfd)
    if(dbList != null && !dbList.isEmpty){ dbList.foreach { dBele => 
      if(hierlfd.contains(dBele.StoreInfoEntity.hier_lfd))
        commonList.append(dBele)
       else{
         delList.append(dBele)
       }
      }   
    }
    dbList.clear()
    dbList.appendAll(commonList)
    if(!delList.isEmpty && delList != null ){
      val result = storeGlue.deleteStore(delList)
    }
    val dbHierlfd = dbList.groupBy { ele => ele.StoreInfoEntity.hier_lfd}
     val finalList = allStores.filterNot { el =>  dbHierlfd.contains(el.StoreInfoEntity.hier_lfd)}
     dbList.appendAll(finalList)
     log.info(s"${RootAppConstants.TRANS_END} Adding and Removing of Stores based on proxyMD Stores process ended")
     dbList.sortBy(_.StoreInfoEntity.storeid)  
  }  
  
   /** Getting All the store_ids based on purchase area from Db....  **/
  def getDbList(selFLEnty:STDPanelEntityP,allStores: ListBuffer[STDPanelEntityP]):ListBuffer[STDPanelEntityP]={
    if (selFLEnty!= null){ 
    log.debug("Getting all  store_ids based on purchase area from Db is  triggered")
    log.info(s"${RootAppConstants.TRANS_BEGIN} Getting all selected store_ids based on purchase area from Db process started")
      val (dbList,flag) = storeGlue.getStoreRecords(selFLEnty.puar)
      allStores.map(ele => ele.puar = selFLEnty.puar)
       if (!dbList.isEmpty && dbList != null) {
      dbList.foreach(lst => {
        allStores.foreach(stid =>
          if (stid.StoreInfoEntity.hier_lfd == lst.StoreInfoEntity.hier_lfd){
            lst.StoreInfoEntity.storeid = stid.StoreInfoEntity.storeid
            lst.StoreInfoEntity.store_desc = stid.StoreInfoEntity.store_desc
          }
            )
            
      })
    }
    log.info(s"${RootAppConstants.TRANS_END} Getting all selected store_ids based on purchase area from Database process ended") 
      dbList
    }else {ListBuffer.empty}
     
  }
  
  

  
}