package net.metrosystems.ufm.preorderstore

import scala.collection.mutable.ListBuffer
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.markup.html.image.Image
import org.apache.wicket.request.mapper.parameter.PageParameters
import org.apache.wicket.request.resource.ContextRelativeResource
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.RootWebpage
import net.metrosystems.base.web.session.RootSession
import net.metrosystems.ufm.common.masterdata.AssortmentEntity
import net.metrosystems.ufm.preorderstore.comp.PreOrderStoreArtPanel
import net.metrosystems.ufm.preorderstore.comp.PreOrderStoreButtonPanel
import net.metrosystems.ufm.preorderstore.comp.PreOrderStoreYellowPanel
import net.metrosystems.ufm.preorderstore.entity.PreOrderStoreArtikelEntity
import net.metrosystems.ufm.preorderstore.entity.PreOrderStoreGlue
import net.metrosystems.ufm.preorderstore.entity.PreOrderStoreFilterEntity
import java.sql.SQLException
import net.metrosystems.ufm.common.util.UFMUtils
import net.metrosystems.ufm.preorderstore.comp.PreOrderStoreDefinitionPanel
import net.metrosystems.ufm.preorderstore.entity.PreOrderStoreDefinitionEntity
import net.metrosystems.base.util.DateUtil
import java.util.Date
import net.metrosystems.base.web.RootAppConstants
import net.metrosystems.base.web.component.wmc.MSWebMarkupContainer
import net.metrosystems.base.web.component.util.MSCompSettings
import org.apache.wicket.ajax.AjaxRequestTarget

class PreOrderStoreScreen(val pageParameters: PageParameters = new PageParameters()) extends RootWebpage(pageParameters) {

  var isDefBlockVisible = false
  var isArtBlcokVisible = false
  var isAtrtOrderable = false
  var status = ""
  var isSelectedDef: PreOrderStoreDefinitionEntity = null
  val masterList = ListBuffer[PreOrderStoreArtikelEntity]()
  var defLb =  ListBuffer[PreOrderStoreDefinitionEntity]()
  var tranEnd = ""
  var selectedDefTabIndex=0L
  val validation = new PreOrderStoreValidation(this)

  /**To capture session and get list of assortments**/
  val session = getSession().asInstanceOf[RootSession]
  val assrtdbList: List[AssortmentEntity] = session.userAssortments

  /** Yellow Panel creation**/
  def yellowPanel = getYellowPanel()
  def getYellowPanel(yellowPanel: PreOrderStoreYellowPanel = null): PreOrderStoreYellowPanel = {
    (yellowPanel == null) match {
      case true  => new PreOrderStoreYellowPanel("yellowPanel", pageParams, this)
      case false => yellowPanel
    }
  } //end getYellowpanel

  /** Page caption creation**/
  def pageCaption: String = { getKeyVal("mainmenu_preorderstore") }

  /**Button  Panel creation**/
  private var btnPanel: PreOrderStoreButtonPanel = null
  def buttonPanel = getButtonPanel
  def getButtonPanel: PreOrderStoreButtonPanel = {
    if (btnPanel == null) { btnPanel = new PreOrderStoreButtonPanel("buttonPanel", this) }
    btnPanel
  }

  val img = new Image("empty", new ContextRelativeResource("/img/emptySet.png"))
  img.setVisible(!isDefBlockVisible)
  img.setOutputMarkupId(true)
  img.setOutputMarkupPlaceholderTag(true)
  this.add(img)

  /**
   * Switch webmarkupcontainer's On/Off
   */
  def setVisibilityStatus(): Unit = {
    (defLb.size == 0) match {
      case true =>
        isDefBlockVisible = false
        isArtBlcokVisible = false
        img.setVisible(true)
      case false =>
        isDefBlockVisible = true
       img.setVisible(!isDefBlockVisible)
    showDataWmc.setVisible(isDefBlockVisible)
    }
 }

  lazy val pageParams = loadPageParams()

  /*
   * functions takes 0 input parameters
   * It will return a PageParameter Object
   * */
  def loadPageParams = () => {
    (!pageParameters.get("paramPUAR").isNull) match {
      case true => rootPageParameters.set("paramPUAR", pageParameters.get("paramPUAR").toString)
      case false => {
        val selPuarOpt = rootSession.capture.get(rootSession.sel_puar)
        val selPuar = (selPuarOpt != None) match {
          case true  => checkEksg(selPuarOpt.get.asInstanceOf[Int])
          case false => rootSession.getEksg()
        }
        val saPuarSet = assrtdbList.sortWith((a, b) => a.puar < b.puar).groupBy(_.puar).keySet
        rootPageParameters.set("paramPUAR", saPuarSet.contains(selPuar) match {
          case true => selPuar
          case _    => (saPuarSet.size >= 1) match { case true => saPuarSet.head; case false => 0 }
        })
      }
    }
    rootPageParameters.set("paramProName", if (!pageParameters.get("paramProName").isNull()) pageParameters.get("paramProName").toString() else "")
    rootPageParameters.set("pid", if (!pageParameters.get("pid").isNull()) pageParameters.get("pid").toString else "0")
    rootPageParameters.set("paramSID", if (!pageParameters.get("paramSID").isNull) pageParameters.get("paramSID").toString else "")
    rootPageParameters.set("paramCapturePeriod", if (!pageParameters.get("paramCapturePeriod").isNull) pageParameters.get("paramCapturePeriod").toString else "")
    rootPageParameters.set("paramSalesPeriod", if (!pageParameters.get("paramSalesPeriod").isNull) pageParameters.get("paramSalesPeriod").toString else "")
    rootPageParameters.set("paramSalesDesc", if (!pageParameters.get("paramSalesDesc").isNull) pageParameters.get("paramSalesDesc").toString else "")
    
     /* Capture the selected puar and set it to session * */
    val selPuarStrValue = rootPageParameters.get("paramPUAR")
     rootSession.capture.put(rootSession.sel_puar, (selPuarStrValue.isNull()) match {
       case true => rootSession.getEksg(); 
        case false => (selPuarStrValue.toString().toInt) })
        
    /* Capture the selected assortment and set it to session * */
     val selAssortStrValue = rootPageParameters.get("paramAssortment")
     val reqAssortment = (selAssortStrValue.isNull()) match {
        case true => ""
        case false => selAssortStrValue.toString()
      }
      rootSession.capture.put(rootSession.sel_assort, reqAssortment)
    
    rootPageParameters
  }

  /**
   * To get the filter entity
   */
  def getSelFilterEntity(): PreOrderStoreFilterEntity = {
    var filterEnty: PreOrderStoreFilterEntity = null
    val isFromFilter = pageParameters.get("isFromFilter").toString
    if (isFromFilter != null && isFromFilter.equals("true")) {
      val paramPUAR = pageParameters.get("paramPUAR").toString
      val projektID = pageParameters.get("pid").toString
      val paramProName = pageParameters.get("paramProName").toString
      val paramSid = pageParameters.get("paramSID").toString
      val paramCaptPeriod = pageParameters.get("paramCapturePeriod").toString
      val paramSalesPeriod = pageParameters.get("paramSalesPeriod").toString
      var paramSalesDesc = pageParameters.get("paramSalesDesc").toString
      if(paramSalesDesc !=null && !paramSalesDesc.isEmpty()) paramSalesDesc=paramSalesDesc.replace("'","")
      tranEnd = pageParameters.get("tranEnd").toString()
      filterEnty = PreOrderStoreFilterEntity(projektID.toInt,
        paramProName,
        paramPUAR.toInt,
        paramSid,
        paramCaptPeriod,
        paramSalesPeriod,
        paramSalesDesc)

      filterEnty.setUserId_=(UFMUtils.trim(rootSession.userId(), 12))
    }
    filterEnty
  }

  val selFLEnty = getSelFilterEntity()
  private var preOrderStoreGlue: PreOrderStoreGlue = null
  def getPreOrderStoreGlue() = {
    if (preOrderStoreGlue == null) preOrderStoreGlue = new PreOrderStoreGlue(this)
    preOrderStoreGlue
  }
  /* convert string into int without this(: of HH:mm) */
  def StringHHmmToIntHHmm(hhmm: String): Int = {
    val time = Integer.parseInt(hhmm.replace(":", "").substring(0, 4)) // convert string into int without this(: of HH:mm) 
    time
  }
  def setStatusAndEligibility(preOrderDefEnty: PreOrderStoreDefinitionEntity): Unit = {
    try {
      val currentDate = new Date()
      (currentDate.after(preOrderDefEnty.capturePeriodFrom) && (currentDate.before(preOrderDefEnty.capturePeriodTo) || DateUtil.isSameDay(currentDate, preOrderDefEnty.capturePeriodTo))) match {
        case true => {
          DateUtil.isSameDay(currentDate, preOrderDefEnty.capturePeriodTo) match {
            case true  => if (StringHHmmToIntHHmm(DateUtil.getLocalDateTime(DateUtil.dateTimewithSecsFormat.format(new Date().getTime - 0)).substring(0, 5)) < StringHHmmToIntHHmm(preOrderDefEnty.cot + ":00")) {preOrderDefEnty.setDefArticlesOrerable_=(true); preOrderDefEnty.setStatus_=(RootAppConstants.PREORDERCAPTUREOPEN)} else {preOrderDefEnty.setDefArticlesOrerable_=(false); preOrderDefEnty.setStatus_=(RootAppConstants.PREORDERCAPTURECLOSE) }
            case false => preOrderDefEnty.setDefArticlesOrerable_=(true); preOrderDefEnty.setStatus_=(RootAppConstants.OPEN)
          }
        }
        case false => {
          (currentDate.after(preOrderDefEnty.capturePeriodFrom)) match {
            case true => preOrderDefEnty.setStatus_=(RootAppConstants.PREORDERCAPTURECLOSE) 
            case false => preOrderDefEnty.setStatus_=(RootAppConstants.PUBLISH) 
          }
        }
      }
    } catch {
      case se: SQLException =>
        log.error("getPreOrdStoreEntities() is failed :", se)
      case e: Exception =>
        log.error(" getPreOrdStoreEntities() is failed :", e)
    }
  } // end of getPreOrdStoreEntities

  def getStoreDefinitions(selFLEnty: PreOrderStoreFilterEntity): ListBuffer[PreOrderStoreDefinitionEntity] = {
    var storeDefsList = ListBuffer[PreOrderStoreDefinitionEntity]()
    if (selFLEnty != null) {
      storeDefsList = getPreOrderStoreGlue().getPreOrderArtList(selFLEnty)
      val res = sortingEntities(storeDefsList)
      storeDefsList.clear()
      storeDefsList.++=(res)
    }
    storeDefsList
  }
  
 defLb = getStoreDefinitions(selFLEnty)
  var Pid = 0L
 defLb.foreach(ele=>{
   Pid= ele.periodId
 })
 
  /**
   * creating the DIV Blocks, so one can address the Storegroup Block
   */
  val showDataWmc = new WebMarkupContainer("showDataWmc") {
    override protected def onConfigure() = {
      setVisibilityAllowed(isDefBlockVisible)
    }
  } //end of artBlock wmc def   
  showDataWmc.setOutputMarkupId(true)
  showDataWmc.setOutputMarkupPlaceholderTag(true)

  

  /**
   * Definition block
   * */
 /* var storeDefPanel: PreOrderStoreDefinitionPanel = getPreOrderStoreDefPanel

  def getPreOrderStoreDefPanel: PreOrderStoreDefinitionPanel = {
    if (defLb != null && !defLb.isEmpty) {
      storeDefPanel = new PreOrderStoreDefinitionPanel("defpanel", defLb, this)
      storeDefPanel.setOutputMarkupId(true)
      showDataWmc add storeDefPanel
    }
    storeDefPanel
  }*/
  
  val storeDefPanel = new PreOrderStoreDefinitionPanel("defpanel", defLb, this)
  storeDefPanel.setOutputMarkupId(true)
  showDataWmc add storeDefPanel
  
   val artWmc = MSWebMarkupContainer("daWmc")(MSCompSettings(() => isArtBlcokVisible, () => true))
  artWmc.setOutputMarkupId(true)
  artWmc.setOutputMarkupPlaceholderTag(true)
  

   /**
   * Article block
   * */
  var storeArtPanel : PreOrderStoreArtPanel = getStoreArtPanel
  def getStoreArtPanel: PreOrderStoreArtPanel = {
    if (isSelectedDef != null) {
      storeArtPanel = new PreOrderStoreArtPanel("artpanel", isSelectedDef, this)
      storeArtPanel.setOutputMarkupId(true)
      artWmc add storeArtPanel
    }
    storeArtPanel
  }

  
   def getStatusComment(enty :PreOrderStoreDefinitionEntity):String ={
    var comment = ""
    
    enty.getStatus match {
      case "PUB" =>  comment=getKeyVal("PUB")
      case "CAP-OPE" =>  comment=getKeyVal("CAP-OPE")
      case "CAP-CLO" =>  comment=getKeyVal("CAP-CLO")
      case _ => //Nothing 
    }
   comment
  }
  
  setVisibilityStatus
  
    def sortingEntities(definitionList: ListBuffer[PreOrderStoreDefinitionEntity]) = {
    val partionedBufffer = definitionList.partition(ele => ele.getStatus == RootAppConstants.OPEN)
    val openList = partionedBufffer._1.sortWith((a, b) => a.capturePeriodFrom.before(b.capturePeriodFrom) || a.capturePeriodTo.before(b.capturePeriodTo))
    val mixedBuffer = partionedBufffer._2.partition(ele => ele.getStatus == RootAppConstants.PUBLISH)
    val publishList = mixedBuffer._1.sortWith((a, b) => a.capturePeriodFrom.before(b.capturePeriodFrom) || a.capturePeriodTo.before(b.capturePeriodTo))
    val closeList = mixedBuffer._2.sortWith((a, b) => a.capturePeriodFrom.before(b.capturePeriodFrom) || a.capturePeriodTo.before(b.capturePeriodTo))
    (openList ++ publishList ++ closeList)
  }

  /**
   * To do the initial operations of a page
   */
  override def onInitialize() {
    log.info("entering onInitialize()")
    super.onInitialize()
    this add showDataWmc
    this add artWmc
    log.info("leaving onInitialize()")
    if (tranEnd != "" || tranEnd != null) {
      log.info(s"${tranEnd} submitparameters: " + pageParameters)
      pageParameters.remove("tranBegin", RootAppConstants.TRANS_BEGIN)
    }
  } //end of onInitialize

}