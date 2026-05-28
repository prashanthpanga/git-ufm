package net.metrosystems.ufm.generalparameter.comp

import java.lang.Override
import scala.annotation.serializable
import scala.collection.JavaConversions.bufferAsJavaList
import scala.collection.mutable.{HashMap, ListBuffer, ListMap}
import org.apache.wicket.ajax.{AjaxEventBehavior, AjaxRequestTarget}
import org.apache.wicket.ajax.form.{AjaxFormComponentUpdatingBehavior, AjaxFormValidatingBehavior}
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.markup.html.panel.Panel
import org.apache.wicket.markup.repeater.Item
import org.apache.wicket.markup.repeater.data.{DataView, ListDataProvider}
import org.apache.wicket.model.IModel
import net.metrosystems.base.util.StateChangeType
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.behavior.{TableClickSelectionBehavior, TableHighlightBehavior}
import net.metrosystems.base.web.component.{MSModalWindow, MSPagingNavigatorWithSizeControl}
import net.metrosystems.base.web.component.checkbox.MSAjaxCheckBox
import net.metrosystems.base.web.component.label.{MSAjxEditableLabel, MSLabel}
import net.metrosystems.base.web.component.link.{MSAjaxLink, MSIndicatingAjaxSortLink}
import net.metrosystems.base.web.component.textfield.MSRichGenTextField
import net.metrosystems.base.web.component.util.MSCompSettings
import net.metrosystems.base.web.component.wmc.RowWMC
import net.metrosystems.base.web.model.VarModel
import net.metrosystems.ufm.generalparameter.GeneralParameter
import net.metrosystems.ufm.generalparameter.entity.{PuarCutOffTimeEntity, PuarchaseAreaEntity, PurchaseAreaTabGlue, SalesLineTabGlue}
import org.apache.wicket.ajax.markup.html.AjaxLink
import net.metrosystems.base.web.component.util.MSAjaxSettings
import net.metrosystems.base.web.behavior.ConfirmationListener
import net.metrosystems.base.web.component.checkbox.MSCheckBox
import org.apache.wicket.markup.html.form.{Form, TextArea}
import org.apache.wicket.validation.Validatable
import org.apache.wicket.validation.validator.EmailAddressValidator
import net.metrosystems.ufm.generalparameter.entity.PuarchaseAreaEntity
import net.metrosystems.base.web.component.radio.MSAjaxRadioButton
import net.metrosystems.base.web.component.radio.MSAjaxRadioGroup
import net.metrosystems.base.web.RootAppConstants
import net.metrosystems.base.web.RootApp
import org.apache.wicket.AttributeModifier

object PurchaseAreaTabPanel {
  def apply(id: String, loggedInUserId: String, isAdmin: Boolean, parent: GeneralParameter) = {
    new PurchaseAreaTabPanel(id, loggedInUserId, isAdmin, parent)
  }
}

/**
 * PurchaseAreaTabPanel Companion class, which holds all the components
 * related to PurchaseArea parameters.
 */
@serializable
class PurchaseAreaTabPanel(id: String, loggedInUserId: String, isAdmin: Boolean, parent: GeneralParameter) extends Panel(id) with ButtonAction {
  val validate = new Validate(parent)
  val puarGlue = new PurchaseAreaTabGlue(loggedInUserId)
  val slGlue = new SalesLineTabGlue()
  var currPuarPage = 1
  var pageSize = 6
  var feedbackmsg=parent.feedbackPanel

  /* Load the puar combo with initial PUAR values */
  var slInitList: ListBuffer[Int] = new ListBuffer()
  var storeInitList: ListBuffer[Int] = new ListBuffer()

  /* Model list of parent table (parent) */
  var parentList: ListBuffer[PuarchaseAreaEntity] = new ListBuffer()
  /* To load the entity data from the DB */
  getEntityData
  log.debug("Initial data is loaded successfully")

  var sortOrder = false
  
  val purAreaForm = new Form("PruchageAreaTabForm")
  this add (purAreaForm)
  purAreaForm.setOutputMarkupId(true)

  val mainwmc = new WebMarkupContainer("mainwmc")
  mainwmc.setOutputMarkupId(true)
  purAreaForm.add(mainwmc)

  val chaildwmc = new WebMarkupContainer("chaildwmc")
  chaildwmc.setOutputMarkupId(true)
  
     val customizedBuyingPriceWmc = new WebMarkupContainer("customizedBuyingPriceWmc")
     customizedBuyingPriceWmc.setOutputMarkupId(true)
     customizedBuyingPriceWmc.setOutputMarkupPlaceholderTag(true)

     val articleExchangeSearchTypWmc = new WebMarkupContainer("articleExchangeSearchTypWmc")
     articleExchangeSearchTypWmc.setOutputMarkupId(true)
     articleExchangeSearchTypWmc.setOutputMarkupPlaceholderTag(true)
     
     val autoArticleExchangeSearchTypWmc = new WebMarkupContainer("autoArticleExchangeSearchTypWmc")
     autoArticleExchangeSearchTypWmc.setOutputMarkupId(true)
     autoArticleExchangeSearchTypWmc.setOutputMarkupPlaceholderTag(true)
     
     val screenDefaultWmc = new WebMarkupContainer("screenDefaultWmc")
    screenDefaultWmc.setOutputMarkupId(true)
    screenDefaultWmc.setOutputMarkupPlaceholderTag(true)

     val AutoExportDefaultWmc = new WebMarkupContainer("AutoExportDefaultWmc")
    AutoExportDefaultWmc.setOutputMarkupId(true)
    AutoExportDefaultWmc.setOutputMarkupPlaceholderTag(true)
    
    val storeTourFairShareDefaultWmc = new WebMarkupContainer("storeToursFairShareDefaultWmc")
    storeTourFairShareDefaultWmc.setOutputMarkupId(true)
    storeTourFairShareDefaultWmc.setOutputMarkupPlaceholderTag(true)
    
     val screenWmc = new WebMarkupContainer("screenWmc")
    screenWmc.setOutputMarkupId(true)
    screenWmc.setOutputMarkupPlaceholderTag(true)
    
    val mandatoryForStoreWmc = new WebMarkupContainer("mandCode4StoreWmc")
    mandatoryForStoreWmc.setOutputMarkupId(true)
    mandatoryForStoreWmc.setOutputMarkupPlaceholderTag(true)
    
  /* Model list of chaild table (parent) */
  var chaildList: ListBuffer[PuarCutOffTimeEntity] = new ListBuffer()
  /* First parent element is treated as selected one */
  var selectedParent: PuarchaseAreaEntity = null

  /* Set the initial values if required, to any variables */
  doInitialize

  var tempParentLiBuf = new ListBuffer[PuarchaseAreaEntity]
  var tempChaildLiBuf = new ListBuffer[PuarCutOffTimeEntity]

  val modal: MSModalWindow = new MSModalWindow("modal")
  purAreaForm add modal

  var delMap = new HashMap[Int, ListBuffer[Int] with java.io.Serializable]();

  /* Create table header List */
  var linkMap = ListMap[String, AjaxLink[String] with java.io.Serializable]();
  mainwmc add createIndicatingAjaxLink("PUARLink", linkMap, classOf[Int])
  mainwmc add createIndicatingAjaxLink("BUBPToCBLink", linkMap, classOf[Int])
  mainwmc add createIndicatingAjaxLink("BUBPPermLink", linkMap, classOf[Int])
  mainwmc add createIndicatingAjaxLink("SPToMDLink", linkMap, classOf[Int])
  mainwmc add createIndicatingAjaxLink("NFPValidForDCLink", linkMap, classOf[Int])
  mainwmc add createIndicatingAjaxLink("ExcluDEStoreLink", linkMap, classOf[Int])
  mainwmc add createIndicatingAjaxLink("OrderSchemaLink", linkMap, classOf[Int])

  /**
   * Removed from 12.2.00, as there is no need to maintain this parameter for Stock Ordering
   * //mainwmc add createIndicatingAjaxLink("StockOrderPerlTimeLink", linkMap, classOf[Int])
   */

  mainwmc add createIndicatingAjaxLink("CopyPeriodSupplierLink", linkMap, classOf[Int])
  mainwmc add createIndicatingAjaxLink("QuantityValuesLink", linkMap, classOf[Int])
  mainwmc add createIndicatingAjaxLink("considerOnlyGreLink", linkMap, classOf[Int])
  mainwmc add createIndicatingAjaxLink("distributionKeyLnk", linkMap, classOf[Int])
  mainwmc add createIndicatingAjaxLink("considerType4DisplayLink", linkMap, classOf[Int])
  mainwmc add createIndicatingAjaxLink("mdlsPriceLnk", linkMap, classOf[Int])
  mainwmc add createIndicatingAjaxLink("EmailLink", linkMap, classOf[String])
  
  screenWmc add createIndicatingAjaxLink("descCheckLink", linkMap, classOf[Int])
  screenWmc add createIndicatingAjaxLink("sgCheckLink", linkMap, classOf[Int])
  screenWmc add createIndicatingAjaxLink("artnoCheckLink", linkMap, classOf[Int])
  screenWmc add createIndicatingAjaxLink("noCheckLink", linkMap, classOf[Int]) 
  screenWmc add createIndicatingAjaxLink("autosgCheckLink", linkMap, classOf[Int])
  screenWmc add createIndicatingAjaxLink("autoartnoCheckLink", linkMap, classOf[Int])
  screenWmc add createIndicatingAjaxLink("autonoCheckLink", linkMap, classOf[Int])
  screenWmc add createIndicatingAjaxLink("BUBPCheckLink", linkMap, classOf[Int])
  screenWmc add createIndicatingAjaxLink("NBPCheckLink", linkMap, classOf[Int])
  screenWmc add createIndicatingAjaxLink("NNBPCheckLink", linkMap, classOf[Int])
  screenWmc add createIndicatingAjaxLink("EmailCheckLink", linkMap, classOf[Int])
  screenWmc add createIndicatingAjaxLink("FaxCheckLink", linkMap, classOf[Int])
  screenWmc add createIndicatingAjaxLink("PdfCheckLink", linkMap, classOf[Int])
  screenDefaultWmc add createIndicatingAjaxLink("screenDefaultLink", linkMap,classOf[Int])
  screenWmc add createIndicatingAjaxLink("EmailDropLink", linkMap, classOf[Int])
  screenWmc add createIndicatingAjaxLink("FaxDropLink", linkMap, classOf[Int])
  screenWmc add createIndicatingAjaxLink("PdfDropLink", linkMap, classOf[Int])
  AutoExportDefaultWmc add createIndicatingAjaxLink("AutoExportLink", linkMap, classOf[Int])
  articleExchangeSearchTypWmc add createIndicatingAjaxLink("articleExchangeSearchTypLink", linkMap, classOf[String])
  autoArticleExchangeSearchTypWmc add createIndicatingAjaxLink("autoArticleExchangeSearchTypLink", linkMap, classOf[String])
  customizedBuyingPriceWmc add createIndicatingAjaxLink("customizedBuyingPriceLink", linkMap,classOf[String])
  screenWmc add createIndicatingAjaxLink("MandAsstCode4StoreLink", linkMap, classOf[Int])
  storeTourFairShareDefaultWmc add createIndicatingAjaxLink("storeTourLink", linkMap, classOf[Int])
  mainwmc add createIndicatingAjaxLink("storeSplitDistributionLink", linkMap, classOf[Int])
  screenWmc add createIndicatingAjaxLink("storeTour1Link", linkMap, classOf[Int])
  screenWmc add createIndicatingAjaxLink("storeTour2Link", linkMap, classOf[Int])
  screenWmc add createIndicatingAjaxLink("storeTour3Link", linkMap, classOf[Int])
  screenWmc add createIndicatingAjaxLink("storeTour4Link", linkMap, classOf[Int])
  mandatoryForStoreWmc add createIndicatingAjaxLink("mandCode4StoreWmcLink", linkMap,classOf[String])
  screenWmc add createIndicatingAjaxLink("ASSCDCheckLink", linkMap, classOf[Int])
  screenWmc add createIndicatingAjaxLink("ACLCheckLink", linkMap, classOf[Int])
  mainwmc add createIndicatingAjaxLink("SqsRelBtLink", linkMap, classOf[Int])  
  mainwmc add createIndicatingAjaxLink("CFALink", linkMap, classOf[Int])
  mainwmc add createIndicatingAjaxLink("DSDSUPPWhitelistLink", linkMap, classOf[Int]) 
  mainwmc add createIndicatingAjaxLink("updatePriceLink", linkMap, classOf[Int])
  mainwmc add createIndicatingAjaxLink("sqsBoxCapLink", linkMap, classOf[Int])
  mainwmc add createIndicatingAjaxLink("sortFullTextLink", linkMap, classOf[Int])
  mainwmc add createIndicatingAjaxLink("PUARDelButtonLink", linkMap, classOf[Int])
  mainwmc add createIndicatingAjaxLink("shrinkagestocLink", linkMap, classOf[Int])
  mainwmc add createIndicatingAjaxLink("shrinkagepriceLink", linkMap, classOf[Int])

  val holdMdlsExpLnk = createIndicatingAjaxLink("HoldMDLSExpLink", linkMap, classOf[Int])  
  mainwmc add holdMdlsExpLnk
  holdMdlsExpLnk.setVisible(parent.isHoldMDLSExpReq)
  
  mainwmc.add(articleExchangeSearchTypWmc)
  mainwmc.add(autoArticleExchangeSearchTypWmc)
  mainwmc.add(customizedBuyingPriceWmc)
  mainwmc.add(screenDefaultWmc)
  mainwmc.add(AutoExportDefaultWmc)
  mainwmc.add(screenWmc)
  mainwmc.add(storeTourFairShareDefaultWmc)
  mainwmc.add(mandatoryForStoreWmc)
  /* To handle ajax links click operation*/
  def createIndicatingAjaxLink(id: String, linkMap: ListMap[String, AjaxLink[String] with java.io.Serializable], classType: Class[_]) = {
    var ascendingSort = true
    val result = new MSIndicatingAjaxSortLink[String](id, classType) with java.io.Serializable {
      def onClick(target: AjaxRequestTarget) {
        /* Clear and append the existing parent list to temp list*/
        tempParentLiBuf.clear(); tempParentLiBuf.appendAll(parentList)
        parentList.clear
        var sortingAlg = this.getId() match {
          case ("PUARLink") if ascendingSort => (a1: PuarchaseAreaEntity, a2: PuarchaseAreaEntity) => if (a1.puar < a2.puar) true else false
          case ("PUARLink") => (a1: PuarchaseAreaEntity, a2: PuarchaseAreaEntity) => if (a1.puar > a2.puar) true else false
          case ("BUBPToCBLink") if ascendingSort => (a1: PuarchaseAreaEntity, a2: PuarchaseAreaEntity) => a1.bubpToCB.compareTo(a2.bubpToCB) < 0
          case ("BUBPToCBLink") => (a1: PuarchaseAreaEntity, a2: PuarchaseAreaEntity) => a1.bubpToCB.compareTo(a2.bubpToCB) > 0
          case ("BUBPPermLink") if ascendingSort => (a1: PuarchaseAreaEntity, a2: PuarchaseAreaEntity) => a1.getbubpPerm.compareTo(a2.getbubpPerm) < 0
          case ("BUBPPermLink") => (a1: PuarchaseAreaEntity, a2: PuarchaseAreaEntity) => a1.getbubpPerm.compareTo(a2.getbubpPerm) > 0
          case ("SPToMDLink") if ascendingSort => (a1: PuarchaseAreaEntity, a2: PuarchaseAreaEntity) => a1.spToMD.compareTo(a2.spToMD) < 0
          case ("SPToMDLink") => (a1: PuarchaseAreaEntity, a2: PuarchaseAreaEntity) => a1.spToMD.compareTo(a2.spToMD) > 0
          case ("NFPValidForDCLink") if ascendingSort => (a1: PuarchaseAreaEntity, a2: PuarchaseAreaEntity) => a1.nfpValidForDC.compareTo(a2.nfpValidForDC) < 0
          case ("NFPValidForDCLink") => (a1: PuarchaseAreaEntity, a2: PuarchaseAreaEntity) => a1.nfpValidForDC.compareTo(a2.nfpValidForDC) > 0
          case ("ExcluDEStoreLink") if ascendingSort => (a1: PuarchaseAreaEntity, a2: PuarchaseAreaEntity) => a1.excluDCStore.compareTo(a2.excluDCStore) < 0
          case ("ExcluDEStoreLink") => (a1: PuarchaseAreaEntity, a2: PuarchaseAreaEntity) => a1.excluDCStore.compareTo(a2.excluDCStore) > 0
          case ("OrderSchemaLink") if ascendingSort => (a1: PuarchaseAreaEntity, a2: PuarchaseAreaEntity) => a1.orderSchema.compareTo(a2.orderSchema) < 0
          case ("OrderSchemaLink") => (a1: PuarchaseAreaEntity, a2: PuarchaseAreaEntity) => a1.orderSchema.compareTo(a2.orderSchema) > 0

          /**
           * Removed from 12.2.00, as there is no need to maintain this parameter for Stock Ordering
           * case ("StockOrderPerlTimeLink") if ascendingSort => (a1: PuarchaseAreaEntity, a2: PuarchaseAreaEntity) => if (a1.stockOrderPerlTime < a2.stockOrderPerlTime) true else false
           * case ("StockOrderPerlTimeLink") => (a1: PuarchaseAreaEntity, a2: PuarchaseAreaEntity) => if (a1.stockOrderPerlTime > a2.stockOrderPerlTime) true else false
           */

          case ("CopyPeriodSupplierLink") if ascendingSort => (a1: PuarchaseAreaEntity, a2: PuarchaseAreaEntity) => if (a1.copyPeriodSupplier < a2.copyPeriodSupplier) true else false
          case ("CopyPeriodSupplierLink") => (a1: PuarchaseAreaEntity, a2: PuarchaseAreaEntity) => if (a1.copyPeriodSupplier > a2.copyPeriodSupplier) true else false
          case ("QuantityValuesLink") if ascendingSort => (a1: PuarchaseAreaEntity, a2: PuarchaseAreaEntity) => if (a1.quantityValues < a2.quantityValues) true else false
          case ("QuantityValuesLink") => (a1: PuarchaseAreaEntity, a2: PuarchaseAreaEntity) => if (a1.quantityValues > a2.quantityValues) true else false
          case ("HoldMDLSExpLink") if ascendingSort => (a1: PuarchaseAreaEntity, a2: PuarchaseAreaEntity) => a1.holdMdlsExp.compareTo(a2.holdMdlsExp) < 0
          case ("HoldMDLSExpLink") => (a1: PuarchaseAreaEntity, a2: PuarchaseAreaEntity) => a1.holdMdlsExp.compareTo(a2.holdMdlsExp) > 0
          case ("considerOnlyGreLink") if ascendingSort => (a1: PuarchaseAreaEntity, a2: PuarchaseAreaEntity) => a1.considerOnlyGre.compareTo(a2.considerOnlyGre) < 0
          case ("considerOnlyGreLink") => (a1: PuarchaseAreaEntity, a2: PuarchaseAreaEntity) => a1.considerOnlyGre.compareTo(a2.considerOnlyGre) > 0
          case ("distributionKeyLnk") if ascendingSort => (a1: PuarchaseAreaEntity, a2: PuarchaseAreaEntity) => a1.getDistributionKey.compareTo(a2.getDistributionKey) < 0
          case ("distributionKeyLnk") => (a1: PuarchaseAreaEntity, a2: PuarchaseAreaEntity) => a1.getDistributionKey.compareTo(a2.getDistributionKey) > 0
          case ("considerType4DisplayLink") if ascendingSort => (a1: PuarchaseAreaEntity, a2: PuarchaseAreaEntity) => a1.considerType4Display.compareTo(a2.considerType4Display) < 0
          case ("considerType4DisplayLink") => (a1: PuarchaseAreaEntity, a2: PuarchaseAreaEntity) => a1.considerType4Display.compareTo(a2.considerType4Display) > 0
           case ("mdlsPriceLnk") if ascendingSort => (a1: PuarchaseAreaEntity, a2: PuarchaseAreaEntity) => a1.mdlsPrice.compareTo(a2.mdlsPrice) < 0
          case ("mdlsPriceLnk") => (a1: PuarchaseAreaEntity, a2: PuarchaseAreaEntity) => a1.mdlsPrice.compareTo(a2.mdlsPrice) > 0

          case ("EmailLink") if ascendingSort => (a1: PuarchaseAreaEntity, a2: PuarchaseAreaEntity) => {
              if (a1.emailLOV == null) true else if (a2.emailLOV == null) false else if (a1.emailLOV < a2.emailLOV) true else false
            }
            case ("EmailLink") => (a1: PuarchaseAreaEntity, a2: PuarchaseAreaEntity) => {
              if (a1.emailLOV == null) false else if (a2.emailLOV == null) true else if (a1.emailLOV > a2.emailLOV) true else false
            }
            case ("MandAsstCode4StoreLink") if ascendingSort => (a1: PuarchaseAreaEntity, a2: PuarchaseAreaEntity) => {
              if (a1.mandAsstCode4Store == null) true else if (a2.mandAsstCode4Store == null) false else if (a1.mandAsstCode4Store < a2.mandAsstCode4Store) true else false
            }
            case ("MandAsstCode4StoreLink") => (a1: PuarchaseAreaEntity, a2: PuarchaseAreaEntity) => {
              if (a1.mandAsstCode4Store == null) false else if (a2.mandAsstCode4Store == null) true else if (a1.mandAsstCode4Store > a2.mandAsstCode4Store) true else false
            }
            
   
          case ("EmailCheckLink") if ascendingSort => (a1: PuarchaseAreaEntity, a2: PuarchaseAreaEntity) => a1.EmailCheck.compareTo(a2.EmailCheck) < 0
          case ("EmailCheckLink") => (a1: PuarchaseAreaEntity, a2: PuarchaseAreaEntity) => a1.EmailCheck.compareTo(a2.EmailCheck) > 0
 
          case ("FaxCheckLink") if ascendingSort => (a1: PuarchaseAreaEntity, a2: PuarchaseAreaEntity) => a1.FaxCheck.compareTo(a2.FaxCheck) < 0
          case ("FaxCheckLink") => (a1: PuarchaseAreaEntity, a2: PuarchaseAreaEntity) => a1.FaxCheck.compareTo(a2.FaxCheck) > 0

          case ("PdfCheckLink") if ascendingSort => (a1: PuarchaseAreaEntity, a2: PuarchaseAreaEntity) => a1.PdfCheck.compareTo(a2.PdfCheck) < 0
          case ("PdfCheckLink") => (a1: PuarchaseAreaEntity, a2: PuarchaseAreaEntity) => a1.PdfCheck.compareTo(a2.PdfCheck) > 0
 
          case ("EmailDropLink") if ascendingSort => (a1: PuarchaseAreaEntity, a2: PuarchaseAreaEntity) => a1.emailDrop.compareTo(a2.emailDrop) < 0
          case ("EmailDropLink") => (a1: PuarchaseAreaEntity, a2: PuarchaseAreaEntity) => a1.emailDrop.compareTo(a2.emailDrop) > 0
 
          case ("FaxDropLink") if ascendingSort => (a1: PuarchaseAreaEntity, a2: PuarchaseAreaEntity) => a1.FaxDrop.compareTo(a2.FaxDrop) < 0
          case ("FaxDropLink") => (a1: PuarchaseAreaEntity, a2: PuarchaseAreaEntity) => a1.FaxDrop.compareTo(a2.FaxDrop) > 0
 
          case ("PdfDropLink") if ascendingSort => (a1: PuarchaseAreaEntity, a2: PuarchaseAreaEntity) => a1.PdfDrop.compareTo(a2.PdfDrop) < 0
          case ("PdfDropLink") => (a1: PuarchaseAreaEntity, a2: PuarchaseAreaEntity) => a1.PdfDrop.compareTo(a2.PdfDrop) > 0
          
          case ("storeSplitDistributionLink") if ascendingSort => (a1: PuarchaseAreaEntity, a2: PuarchaseAreaEntity) => a1.splitDist.compareTo(a2.splitDist) < 0
          case ("storeSplitDistributionLink") => (a1: PuarchaseAreaEntity, a2: PuarchaseAreaEntity) => a1.splitDist.compareTo(a2.splitDist) > 0
          
          case ("storeTour1Link") if ascendingSort => (a1: PuarchaseAreaEntity, a2: PuarchaseAreaEntity) => a1.storeTour1.compareTo(a2.storeTour1) < 0
          case ("storeTour1Link") => (a1: PuarchaseAreaEntity, a2: PuarchaseAreaEntity) => a1.storeTour1.compareTo(a2.storeTour1) > 0
          
          case ("storeTour2Link") if ascendingSort => (a1: PuarchaseAreaEntity, a2: PuarchaseAreaEntity) => a1.storeTour2.compareTo(a2.storeTour2) < 0
          case ("storeTour2Link") => (a1: PuarchaseAreaEntity, a2: PuarchaseAreaEntity) => a1.storeTour3.compareTo(a2.storeTour3) > 0
          
          case ("storeTour3Link") if ascendingSort => (a1: PuarchaseAreaEntity, a2: PuarchaseAreaEntity) => a1.storeTour3.compareTo(a2.storeTour3) < 0
          case ("storeTour3Link") => (a1: PuarchaseAreaEntity, a2: PuarchaseAreaEntity) => a1.storeTour3.compareTo(a2.storeTour3) > 0
          
          case ("storeTour4Link") if ascendingSort => (a1: PuarchaseAreaEntity, a2: PuarchaseAreaEntity) => a1.storeTour4.compareTo(a2.storeTour4) < 0
          case ("storeTour4Link") => (a1: PuarchaseAreaEntity, a2: PuarchaseAreaEntity) => a1.storeTour4.compareTo(a2.storeTour4) > 0
          
          case ("SqsRelBtLink") if ascendingSort => (a1: PuarchaseAreaEntity, a2: PuarchaseAreaEntity) => a1.sqsReleaseMode.compareTo(a2.sqsReleaseMode) < 0
          case ("SqsRelBtLink") => (a1: PuarchaseAreaEntity, a2: PuarchaseAreaEntity) => a1.sqsReleaseMode.compareTo(a2.sqsReleaseMode) > 0
     
          case ("CFALink") if ascendingSort => (a1: PuarchaseAreaEntity, a2: PuarchaseAreaEntity) => a1.cfaToSg.compareTo(a2.cfaToSg) < 0
          case ("CFALink") => (a1: PuarchaseAreaEntity, a2: PuarchaseAreaEntity) => a1.cfaToSg.compareTo(a2.cfaToSg) > 0
          
          case ("updatePriceLink") if ascendingSort => (a1: PuarchaseAreaEntity, a2: PuarchaseAreaEntity) => a1.updatePrice.compareTo(a2.updatePrice) < 0
          case ("updatePriceLink") => (a1: PuarchaseAreaEntity, a2: PuarchaseAreaEntity) => a1.updatePrice.compareTo(a2.updatePrice) > 0
          
          case ("sqsBoxCapLink") if ascendingSort => (a1: PuarchaseAreaEntity, a2: PuarchaseAreaEntity) => a1.sqsBoxCap.compareTo(a2.sqsBoxCap) < 0
          case ("sqsBoxCapLink") => (a1: PuarchaseAreaEntity, a2: PuarchaseAreaEntity) => a1.sqsBoxCap.compareTo(a2.sqsBoxCap) > 0
          
          case ("sortFullTextLink") if ascendingSort => (a1: PuarchaseAreaEntity, a2: PuarchaseAreaEntity) => {
              if (a1.sortTextCheck == null) true else if (a2.sortTextCheck == null) false else if (a1.sortTextCheck < a2.sortTextCheck) true else false
            }
            case ("sortFullTextLink") => (a1: PuarchaseAreaEntity, a2: PuarchaseAreaEntity) => {
              if (a1.sortTextCheck == null) false else if (a2.sortTextCheck == null) true else if (a1.sortTextCheck > a2.sortTextCheck) true else false
            }
          case ("shrinkagestocLink") if ascendingSort => (a1: PuarchaseAreaEntity, a2: PuarchaseAreaEntity) => {
              if (a1.shrinkageStockType == null) true else if (a2.shrinkageStockType == null) false else if (a1.shrinkageStockType < a2.shrinkageStockType) true else false
            }
            case ("shrinkagestocLink") => (a1: PuarchaseAreaEntity, a2: PuarchaseAreaEntity) => {
              if (a1.shrinkageStockType == null) false else if (a2.shrinkageStockType == null) true else if (a1.shrinkageStockType > a2.shrinkageStockType) true else false
            }
            
            case ("shrinkagepriceLink") if ascendingSort => (a1: PuarchaseAreaEntity, a2: PuarchaseAreaEntity) => {
              if (a1.shrinkagePriceType == null) true else if (a2.shrinkagePriceType == null) false else if (a1.shrinkagePriceType < a2.shrinkagePriceType) true else false
            }
            case ("shrinkagepriceLink") => (a1: PuarchaseAreaEntity, a2: PuarchaseAreaEntity) => {
              if (a1.shrinkagePriceType == null) false else if (a2.shrinkagePriceType == null) true else if (a1.shrinkagePriceType > a2.shrinkagePriceType) true else false
            }
            
          case ("DSDSUPPWhitelistLink") if ascendingSort => (a1: PuarchaseAreaEntity, a2: PuarchaseAreaEntity) => a1.dsdSuppWhitelist.compareTo(a2.dsdSuppWhitelist) < 0
          case ("DSDSUPPWhitelistLink") => (a1: PuarchaseAreaEntity, a2: PuarchaseAreaEntity) => a1.dsdSuppWhitelist.compareTo(a2.dsdSuppWhitelist) > 0

            case _ => (a1: PuarchaseAreaEntity, a2: PuarchaseAreaEntity) => true
        } //end of match

        ascendingSort = !ascendingSort
        parentList.appendAll(tempParentLiBuf.sortWith(sortingAlg))
        target.add(mainwmc)
      } //end of onClick
    } //end of MSIndicatingAjaxSortLink
    result.setOutputMarkupId(true)
    linkMap += (id -> result)
    result
  } //end of createIndicatingAjaxLink

  /* Data provider for the table */
  var ldv = new ListDataProvider[PuarchaseAreaEntity](parentList)
  /* Data view for the table */

  var puarDataView = preparePUARDataView(ldv)

  mainwmc.add(puarDataView)
  /* To handle the page navigation for the table */
  var puarPager = new MSPagingNavigatorWithSizeControl("PUARPAGER", puarDataView, null, true, null, null, null,"puarDataView")
  mainwmc.add(puarPager)
  var selectedItemNo = 0
  def getSelectedItemNo() = selectedItemNo  

  /**
   * To get the DataView object based on the given ListDataProvider
   */
  def preparePUARDataView(ldv: ListDataProvider[PuarchaseAreaEntity]): DataView[PuarchaseAreaEntity] = {
    var puarDataView = new DataView[PuarchaseAreaEntity]("PUARTable", ldv) {
      val serialVersionUID = 1L

      @Override
      def populateItem(item: Item[PuarchaseAreaEntity]) {
        /* Reassign the page size, if user changes the page size*/
        var isPageChanged = false
        var itemsPerPage = getItemsPerPage
        if (pageSize != itemsPerPage) {
          isPageChanged = true
          pageSize = itemsPerPage.toInt
        } //end of page size change check.
        val puarVO = item.getModelObject()
        //#W6S
        val wmc = new RowWMC("wmc", item)
        wmc.setOutputMarkupId(true)
       wmc.setOutputMarkupPlaceholderTag(true)
//        val wmc = new RowWMC("wmc", item, (target: AjaxRequestTarget, item: Item[PuarchaseAreaEntity]) => {}, getSelectedItemNo)
        //#W6E
        item add wmc
        /* To capture the selected row/object in the data view */
        item.add(new AjaxEventBehavior("onclick") {
          def onEvent(target: AjaxRequestTarget) {
            setSelectedParentObject(puarVO)
            populateChildRecords(target, puarVO.cutOffTimes)
          }
        })

        /* Wicket binding and column binding value object */
        wmc.add(new MSLabel("PUAR", VarModel(puarVO.puar)).setVisible(linkMap.get("PUARLink").get.isVisible))

        val ajaxCheckBoxFunct = (target: AjaxRequestTarget) => {
          parent.buttonPanel.setBtnEnabled(true, target)
        }
        val cbBUBPToCB = MSAjaxCheckBox("BUBPToCB", VarModel(puarVO.bubpToCB, puarVO.bubpToCB_=),
          ajaxCheckBoxFunct, wmc)
          
        val cbBUBPPerm = MSAjaxCheckBox("BUBPPerm", VarModel(puarVO.getbubpPerm, puarVO.setbubpPerm_=),
          ajaxCheckBoxFunct, wmc) (MSCompSettings(()=>true,()=>puarVO.bubpToCB))

        /*BUBP Permanent check-box functionality handling based on BUBP to CB value : UFM-457*/
        cbBUBPToCB.add(new AjaxFormComponentUpdatingBehavior("onchange") {
          override def onUpdate(target: AjaxRequestTarget) {
            if (puarVO.bubpToCB == false) { puarVO.setbubpPerm_=(false) }
            target.add(cbBUBPPerm)
          }
        })

        val cbSPToMD = MSAjaxCheckBox("SPToMD", VarModel(puarVO.spToMD, puarVO.spToMD_=),
          ajaxCheckBoxFunct, wmc){ MSCompSettings(()=>linkMap.get("SPToMDLink").get.isVisible, ()=>isAdmin)}

        val cbNFPValForDC = MSAjaxCheckBox("NFPValidForDC", VarModel(puarVO.nfpValidForDC, puarVO.nfpValidForDC_=),
          ajaxCheckBoxFunct, wmc){MSCompSettings(()=>linkMap.get("NFPValidForDCLink").get.isVisible,()=> isAdmin)}

        val cbExDCSotoe = MSAjaxCheckBox("ExcluDEStore", VarModel(puarVO.excluDCStore, puarVO.excluDCStore_=),
          ajaxCheckBoxFunct, wmc){ MSCompSettings(()=>linkMap.get("ExcluDEStoreLink").get.isVisible, ()=>isAdmin)}

        val cbHoldMDLSExp = MSAjaxCheckBox("HoldMDLSExp", VarModel(puarVO.holdMdlsExp, puarVO.holdMdlsExp_=),
          ajaxCheckBoxFunct, wmc){ MSCompSettings(()=>(linkMap.get("HoldMDLSExpLink").get.isVisible && parent.isHoldMDLSExpReq) , ()=>isAdmin)}

        var cbOrderSchema = MSAjaxCheckBox("OrderSchema", VarModel(puarVO.orderSchema, puarVO.orderSchema_=),
          ajaxCheckBoxFunct, wmc){MSCompSettings(()=>linkMap.get("OrderSchemaLink").get.isVisible, ()=>isAdmin)}

        cbOrderSchema.setEnabled(false)
        
         val cbDistributionKey = MSAjaxCheckBox("DistributionKey",  VarModel(puarVO.getDistributionKey, puarVO.setDistributionKey_=),
         ajaxCheckBoxFunct, wmc){MSCompSettings(()=>linkMap.get("distributionKeyLnk").get.isVisible, ()=>isAdmin)}
        
        var cbGreCheck = MSAjaxCheckBox("ConsiderOnlyGre", VarModel(puarVO.considerOnlyGre, puarVO.considerOnlyGre_=),
         ajaxCheckBoxFunct, wmc){MSCompSettings(()=>linkMap.get("considerOnlyGreLink").get.isVisible, ()=>isAdmin)}
        
        var cbType4Display = MSAjaxCheckBox("considerType4Display", VarModel(puarVO.considerType4Display, puarVO.considerType4Display_=),
         ajaxCheckBoxFunct, wmc){MSCompSettings(()=>linkMap.get("considerType4DisplayLink").get.isVisible, ()=>(!RootApp.Type4DisplayCvalue) && isAdmin)}
        
        //var testvar= (!RootApp.Type4DisplayCvalue);
        //cbType4Display.setEnabled(false)
        
          var cbmdlsPriceCheck = MSAjaxCheckBox("mdlsPrice", VarModel(puarVO.mdlsPrice, puarVO.mdlsPrice_=),
         ajaxCheckBoxFunct, wmc){MSCompSettings(()=>linkMap.get("mdlsPriceLnk").get.isVisible, ()=>isAdmin)}
        
        val taEmailLOV: TextArea[String] = getTextArea(wmc, "EmailLOV", VarModel(puarVO.emailLOV, puarVO.emailLOV_=))
       //  wmc.add(taEmailLOV)
        var soptModel = VarModel(puarVO.stockOrderPerlTime, puarVO.stockOrderPerlTime_=)

        /**
         * Removed from 12.2.00, as there is no need to maintain this parameter for Stock Ordering
         * //var sopTime = createTextField("StockOrderPerlTime", soptModel).setVisible(linkMap.get("StockOrderPerlTimeLink").get.isVisible)
         * //wmc.add(sopTime)
         */

        var cpsModel = VarModel(puarVO.copyPeriodSupplier, puarVO.copyPeriodSupplier_=)
        var cpSupplier = createTextField("CopyPeriodSupplier", cpsModel).setVisible(linkMap.get("CopyPeriodSupplierLink").get.isVisible)
        wmc.add(cpSupplier)

        var qvtModel = VarModel(puarVO.quantityValues, puarVO.quantityValues_=)
        var qValues = createTextField("QuantityValues", qvtModel).setVisible(linkMap.get("QuantityValuesLink").get.isVisible)
        wmc.add(qValues)
       if(puarVO.mandAsstCode4Store==null)
         puarVO.mandAsstCode4Store_=("")
         var mandAsstCode4StoreModel = VarModel(puarVO.mandAsstCode4Store, puarVO.mandAsstCode4Store_=)
        var mandAsstCode4Store = createTextField("MandCode4Store", mandAsstCode4StoreModel).setVisible(linkMap.get("MandAsstCode4StoreLink").get.isVisible)
        wmc.add(mandAsstCode4Store)
        wmc.add(renderPuarDelImage("PUARDelButton", item).setVisible(linkMap.get("QuantityValuesLink").get.isVisible))
        setProperParent(isPageChanged)
        
        val screenWmc = new WebMarkupContainer("screenWmc")
        screenWmc.setOutputMarkupId(true)
        screenWmc.setOutputMarkupPlaceholderTag(true)
        
            
    val artikelExchangeSearchTypGroup = MSAjaxRadioGroup("artikelexchangegroup", VarModel(puarVO.articleExchangeSearchTyp, puarVO.articleExchangeSearchTyp_=), { (target: AjaxRequestTarget) => {} }, wmc)
        artikelExchangeSearchTypGroup.setRenderBodyOnly(false)
        artikelExchangeSearchTypGroup.setOutputMarkupId(true)

        val descRadioBtn = MSAjaxRadioButton("desc", VarModel(RootAppConstants.DESC), { (target: AjaxRequestTarget) => {} }, artikelExchangeSearchTypGroup)
        descRadioBtn.setOutputMarkupId(true)
        descRadioBtn.setOutputMarkupPlaceholderTag(true)

        val sgRadioBtn = MSAjaxRadioButton("sg", VarModel(RootAppConstants.SG), { (target: AjaxRequestTarget) => {} }, artikelExchangeSearchTypGroup)
        sgRadioBtn.setOutputMarkupId(true)
        sgRadioBtn.setOutputMarkupPlaceholderTag(true)

        val artNoRadioBtn = MSAjaxRadioButton("artno", VarModel(RootAppConstants.ART_NO), { (target: AjaxRequestTarget) => {} }, artikelExchangeSearchTypGroup)
        artNoRadioBtn.setOutputMarkupId(true)
        artNoRadioBtn.setOutputMarkupPlaceholderTag(true)

        val noRadioBtn = MSAjaxRadioButton("no", VarModel(RootAppConstants.NO), { (target: AjaxRequestTarget) => {} }, artikelExchangeSearchTypGroup)
        noRadioBtn.setOutputMarkupId(true)
        noRadioBtn.setOutputMarkupPlaceholderTag(true)

        descRadioBtn.add(new AjaxEventBehavior("onfocus") {
          def onEvent(target: AjaxRequestTarget): Unit = {
            puarVO.articleExchangeSearchTyp_=(RootAppConstants.DESC)
            parent.buttonPanel.setBtnEnabled(true, target)
            target.add(wmc)
          }
        })

        sgRadioBtn.add(new AjaxEventBehavior("onfocus") {
          def onEvent(target: AjaxRequestTarget): Unit = {
            puarVO.articleExchangeSearchTyp_=(RootAppConstants.SG)
            parent.buttonPanel.setBtnEnabled(true, target)
            target.add(wmc)
          }
        })

        artNoRadioBtn.add(new AjaxEventBehavior("onfocus") {
          def onEvent(target: AjaxRequestTarget): Unit = {
            puarVO.articleExchangeSearchTyp_=(RootAppConstants.ART_NO)
            parent.buttonPanel.setBtnEnabled(true, target)
            target.add(wmc)
          }
        })

        noRadioBtn.add(new AjaxEventBehavior("onfocus") {
          def onEvent(target: AjaxRequestTarget): Unit = {
            puarVO.articleExchangeSearchTyp_=(RootAppConstants.NO)
            parent.buttonPanel.setBtnEnabled(true, target)
            target.add(wmc)
          }
        })
        
        val autoArtikelExchangeSearchTypGroup = MSAjaxRadioGroup("autoArtikelexchangegroup", VarModel(puarVO.autoArticleExchangeSearchTyp, puarVO.autoArticleExchangeSearchType_=), { (target: AjaxRequestTarget) => {} }, wmc)
        autoArtikelExchangeSearchTypGroup.setRenderBodyOnly(false)
        autoArtikelExchangeSearchTypGroup.setOutputMarkupId(true)
        
          val autosgRadioBtn = MSAjaxRadioButton("autosg", VarModel(RootAppConstants.SG), { (target: AjaxRequestTarget) => {} }, autoArtikelExchangeSearchTypGroup)
        autosgRadioBtn.setOutputMarkupId(true)
        autosgRadioBtn.setOutputMarkupPlaceholderTag(true)

        val autoartNoRadioBtn = MSAjaxRadioButton("autoartno", VarModel(RootAppConstants.ART_NO), { (target: AjaxRequestTarget) => {} }, autoArtikelExchangeSearchTypGroup)
        autoartNoRadioBtn.setOutputMarkupId(true)
        autoartNoRadioBtn.setOutputMarkupPlaceholderTag(true)

        val autonoRadioBtn = MSAjaxRadioButton("autono", VarModel(RootAppConstants.NO), { (target: AjaxRequestTarget) => {} }, autoArtikelExchangeSearchTypGroup)
        autonoRadioBtn.setOutputMarkupId(true)
        autonoRadioBtn.setOutputMarkupPlaceholderTag(true)
        
         autosgRadioBtn.add(new AjaxEventBehavior("onfocus") {
          def onEvent(target: AjaxRequestTarget): Unit = {
            puarVO.autoArticleExchangeSearchType_=(RootAppConstants.SG)
            parent.buttonPanel.setBtnEnabled(true, target)
            target.add(wmc)
          }
        })

        autoartNoRadioBtn.add(new AjaxEventBehavior("onfocus") {
          def onEvent(target: AjaxRequestTarget): Unit = {
            puarVO.autoArticleExchangeSearchType_=(RootAppConstants.ART_NO)
            parent.buttonPanel.setBtnEnabled(true, target)
            target.add(wmc)
          }
        })

        autonoRadioBtn.add(new AjaxEventBehavior("onfocus") {
          def onEvent(target: AjaxRequestTarget): Unit = {
            puarVO.autoArticleExchangeSearchType_=(RootAppConstants.NO)
            parent.buttonPanel.setBtnEnabled(true, target)
            target.add(wmc)
          }
        })

        
        val customBuyingPriceRadioBtnGroup = MSAjaxRadioGroup("pricegroup", VarModel(puarVO.isSelect, puarVO.isSelect_=), { (target: AjaxRequestTarget) => {} }, wmc)
      
        val bubpRadioBtn = MSAjaxRadioButton("bubp", VarModel(RootAppConstants.BUBP),  { (target: AjaxRequestTarget) => {} }, customBuyingPriceRadioBtnGroup)
          bubpRadioBtn.setOutputMarkupId(true)
           bubpRadioBtn.setOutputMarkupPlaceholderTag(true)
        val nbpRadioBtn = MSAjaxRadioButton("nbp", VarModel(RootAppConstants.NBP),  { (target: AjaxRequestTarget) => {} }, customBuyingPriceRadioBtnGroup)
         nbpRadioBtn.setOutputMarkupId(true)
            nbpRadioBtn.setOutputMarkupPlaceholderTag(true)
        val nnbpRadioBtn = MSAjaxRadioButton("nnbp", VarModel(RootAppConstants.NNBP),  { (target: AjaxRequestTarget) => {} }, customBuyingPriceRadioBtnGroup)
         nnbpRadioBtn.setOutputMarkupId(true)
         nnbpRadioBtn.setOutputMarkupPlaceholderTag(true)
        bubpRadioBtn.add(new AjaxEventBehavior("onfocus") {
          def onEvent(target: AjaxRequestTarget): Unit = {
            puarVO.isSelect_=(RootAppConstants.BUBP)
              parent.buttonPanel.setBtnEnabled(true, target)
            target.add(wmc)
          }
        })
        
        nbpRadioBtn.add(new AjaxEventBehavior("onfocus") {
          def onEvent(target: AjaxRequestTarget): Unit = {
            puarVO.isSelect_=(RootAppConstants.NBP)
              parent.buttonPanel.setBtnEnabled(true, target)
            target.add(wmc)
          }
        })
        
      
        nnbpRadioBtn.add(new AjaxEventBehavior("onfocus") {
          def onEvent(target: AjaxRequestTarget): Unit = {
            puarVO.isSelect_=(RootAppConstants.NNBP)
              parent.buttonPanel.setBtnEnabled(true, target)
            target.add(wmc)
          }
        })
          customBuyingPriceRadioBtnGroup.setRenderBodyOnly(false)
        customBuyingPriceRadioBtnGroup.setOutputMarkupId(true)
     
        
       /* wmc add priceWmc*/

        
         var EmailCheck = MSAjaxCheckBox("EmailCheck", VarModel(puarVO.EmailCheck, puarVO.EmailCheck_=),
          ajaxCheckBoxFunct, screenWmc){MSCompSettings(()=>linkMap.get("EmailCheckLink").get.isVisible, ()=>isAdmin)}

        EmailCheck.setEnabled(false)
        
        var FaxCheck = MSAjaxCheckBox("FaxCheck", VarModel(puarVO.FaxCheck, puarVO.FaxCheck_=),
          ajaxCheckBoxFunct, screenWmc){MSCompSettings(()=>linkMap.get("FaxCheckLink").get.isVisible, ()=>isAdmin)}

        FaxCheck.setEnabled(false)
         var PdfCheck = MSAjaxCheckBox("PdfCheck", VarModel(puarVO.PdfCheck, puarVO.PdfCheck_=),
          ajaxCheckBoxFunct, screenWmc){MSCompSettings(()=>linkMap.get("PdfCheckLink").get.isVisible, ()=>isAdmin)}

        PdfCheck.setEnabled(false)
        wmc.add(screenWmc)
       
        val AutoExportWmc = new WebMarkupContainer("AutoExportWmc")
        AutoExportWmc.setOutputMarkupId(true)
        AutoExportWmc.setOutputMarkupPlaceholderTag(true)
        
        var emailDrop = MSAjaxCheckBox("emailDrop", VarModel(puarVO.emailDrop, puarVO.emailDrop_=),
          ajaxCheckBoxFunct, AutoExportWmc){MSCompSettings(()=>linkMap.get("EmailDropLink").get.isVisible, ()=>isAdmin)}

        emailDrop.setEnabled(false)
        
             
        /*  var emilDropcheck = new DropDownChoice("emailOperation", VarModel(puarVO.FlowCheck, puarVO.FlowCheck_=), EmailFaxList)
          emilDropcheck.setOutputMarkupId(true)
          emilDropcheck.setNullValid(false)

          wmc.add(emilDropcheck)
         */
        var FaxDrop = MSAjaxCheckBox("FaxDrop", VarModel(puarVO.FaxDrop, puarVO.FaxDrop_=),
          ajaxCheckBoxFunct, AutoExportWmc){MSCompSettings(()=>linkMap.get("FaxDropLink").get.isVisible, ()=>isAdmin)}

        FaxDrop.setEnabled(false)
              
          var PdfDrop = MSAjaxCheckBox("PdfDrop", VarModel(puarVO.PdfDrop, puarVO.PdfDrop_=),
          ajaxCheckBoxFunct, AutoExportWmc){MSCompSettings(()=>linkMap.get("PdfDropLink").get.isVisible, ()=>isAdmin)}

        PdfDrop.setEnabled(false)
        wmc.add(AutoExportWmc)
        
        var storeSplitDistCheck = MSAjaxCheckBox("splitAllow", VarModel(puarVO.splitDist, puarVO.splitDist_=),
         ajaxCheckBoxFunct, wmc){MSCompSettings(()=>linkMap.get("mdlsPriceLnk").get.isVisible, ()=>isAdmin)}
        wmc.add(storeSplitDistCheck)
        
        val storeTourFairShareWmc = new WebMarkupContainer("storeToursfairShareWmc")
        storeTourFairShareWmc.setOutputMarkupId(true)
        storeTourFairShareWmc.setOutputMarkupPlaceholderTag(true)
        wmc.add(storeTourFairShareWmc)
        
        var storeTour1 = MSAjaxCheckBox("storeTour1", VarModel(puarVO.storeTour1, puarVO.storeTour1_=),
          ajaxCheckBoxFunct, storeTourFairShareWmc){MSCompSettings(()=>linkMap.get("storeTour1Link").get.isVisible, ()=>isAdmin)}
        storeTour1.setEnabled(false)

        var storeTour2 = MSAjaxCheckBox("storeTour2", VarModel(puarVO.storeTour2, puarVO.storeTour2_=),
          ajaxCheckBoxFunct, storeTourFairShareWmc){MSCompSettings(()=>linkMap.get("storeTour2Link").get.isVisible, ()=>isAdmin)}
        storeTour2.setEnabled(false)
        
        var storeTour3 = MSAjaxCheckBox("storeTour3", VarModel(puarVO.storeTour3, puarVO.storeTour3_=),
          ajaxCheckBoxFunct, storeTourFairShareWmc){MSCompSettings(()=>linkMap.get("storeTour3Link").get.isVisible, ()=>isAdmin)}
        storeTour3.setEnabled(false)
        
        var storeTour4 = MSAjaxCheckBox("storeTour4", VarModel(puarVO.storeTour4, puarVO.storeTour4_=),
          ajaxCheckBoxFunct, storeTourFairShareWmc){MSCompSettings(()=>linkMap.get("storeTour4Link").get.isVisible, ()=>isAdmin)}
        storeTour4.setEnabled(false)
        
         val mandCodeForStoreBtnGroup = MSAjaxRadioGroup("mand4Store", VarModel(puarVO.mand4StoreType, puarVO.mand4StoreType_=), { (target: AjaxRequestTarget) => {} }, wmc)
         mandCodeForStoreBtnGroup.setRenderBodyOnly(false)
         mandCodeForStoreBtnGroup.setOutputMarkupId(true)
        
         val asscdRadioBtn = MSAjaxRadioButton("asstCd", VarModel(RootAppConstants.ASSCD),  { (target: AjaxRequestTarget) => {} }, mandCodeForStoreBtnGroup)
          asscdRadioBtn.setOutputMarkupId(true)
          asscdRadioBtn.setOutputMarkupPlaceholderTag(true)
          asscdRadioBtn.add(new AjaxEventBehavior("onfocus") {
          def onEvent(target: AjaxRequestTarget): Unit = {
            puarVO.mand4StoreType_=(RootAppConstants.ASSCD)
            parent.buttonPanel.setBtnEnabled(true, target)
            target.add(wmc)
          }
        })
          
         val aclRadioBtn = MSAjaxRadioButton("artCls", VarModel(RootAppConstants.ACL),  { (target: AjaxRequestTarget) => {} }, mandCodeForStoreBtnGroup)
          aclRadioBtn.setOutputMarkupId(true)
          aclRadioBtn.setOutputMarkupPlaceholderTag(true)
          aclRadioBtn.add(new AjaxEventBehavior("onfocus") {
           def onEvent(target: AjaxRequestTarget): Unit = {
            puarVO.mand4StoreType_=(RootAppConstants.ACL)
            parent.buttonPanel.setBtnEnabled(true, target)
            target.add(wmc)
          }
        })
        
       /* if(puarVO.mandValue4Store==null)
         puarVO.mandValue4Store_=("")
         var mandValue4StoreModel = VarModel(puarVO.mandValue4Store, puarVO.mandValue4Store_=)
        var mandValue4Store = createTextField("MandStoreValue", mandValue4StoreModel).setVisible(linkMap.get("MandValuesCheckLink").get.isVisible)
        wmc.add(mandValue4Store)*/
        
         var sqsRelButton = MSAjaxCheckBox("sqsRelBt", VarModel(puarVO.sqsReleaseMode, puarVO.sqsReleaseMode_=),
          ajaxCheckBoxFunct, wmc){MSCompSettings(()=>linkMap.get("SqsRelBtLink").get.isVisible, ()=>isAdmin)}
        sqsRelButton.setEnabled(false)
        
        var cfaToSg = MSAjaxCheckBox("cfasg", VarModel(puarVO.cfaToSg, puarVO.cfaToSg_=),
          ajaxCheckBoxFunct, wmc){MSCompSettings(()=>linkMap.get("CFALink").get.isVisible, ()=>isAdmin)}
        cfaToSg.setEnabled(false)
        
        var dsdSupplirWhitelist = MSAjaxCheckBox("dsdSupplirWhitelist", VarModel(puarVO.dsdSuppWhitelist, puarVO.dsdSuppWhitelist_=),
          ajaxCheckBoxFunct, wmc){MSCompSettings(()=>linkMap.get("DSDSUPPWhitelistLink").get.isVisible, ()=>isAdmin)}
        dsdSupplirWhitelist.setEnabled(false)
        
        var updatePrice = MSAjaxCheckBox("priceUpdateBt", VarModel(puarVO.updatePrice, puarVO.updatePrice_=),
          ajaxCheckBoxFunct, wmc){MSCompSettings(()=>linkMap.get("updatePriceLink").get.isVisible, ()=>isAdmin)}
        updatePrice.setEnabled(false)

        var sqsBoxCap = MSAjaxCheckBox("sqsBoxCapBt", VarModel(puarVO.sqsBoxCap, puarVO.sqsBoxCap_=),
          ajaxCheckBoxFunct, wmc){MSCompSettings(()=>linkMap.get("sqsBoxCapLink").get.isVisible, ()=>isAdmin)}
        sqsBoxCap.setEnabled(false)
        
        if(puarVO.sortTextCheck==null)
        { puarVO.sortTextCheck_=("")}
        var sortFullTextCheckmodel = VarModel(puarVO.sortTextCheck, puarVO.sortTextCheck_=)
        val str="language-process-template-field1-field2-etc"
        var sortFullTextCheck = createTextField("sortFullTextBt", sortFullTextCheckmodel).add(new AttributeModifier("title",str)).setVisible(linkMap.get("sortFullTextLink").get.isVisible)
        wmc.add(sortFullTextCheck)
       
        if(puarVO.shrinkageStockType==null)
        { puarVO.shrinkageStockType_=("")}
        var shrinkageStockTypeCheckmodel = VarModel(puarVO.shrinkageStockType, puarVO.shrinkageStockType_=)
        val strstoc="StocType,StocType,StocType,etc"
        var shrinkageStockTypeCheck = createTextField("shrinkageStockTypeBt", shrinkageStockTypeCheckmodel).add(new AttributeModifier("title",strstoc)).setVisible(linkMap.get("shrinkagestocLink").get.isVisible)
        wmc.add(shrinkageStockTypeCheck)
        
         if(puarVO.shrinkagePriceType==null)
        { puarVO.shrinkagePriceType_=("")}
        var shrinkagePriceTypeCheckmodel = VarModel(puarVO.shrinkagePriceType, puarVO.shrinkagePriceType_=)
        val strprice="PriceType,PriceType,PriceType,etc"
        var shrinkagePriceTypeCheck = createTextField("shrinkagePriceTypeBt", shrinkagePriceTypeCheckmodel).add(new AttributeModifier("title",strprice)).setVisible(linkMap.get("shrinkagepriceLink").get.isVisible)
        wmc.add(shrinkagePriceTypeCheck)
        
      } //end of populateItem			
    } //end of DataView
/*UFM-524 Usability - Ease up screen handling by saving number of lines user-screen individual*/
  val userPreferedRows=parent.rootSession.getUserPreferedRowsInDB("puarDataView")
  if(userPreferedRows!=0)pageSize=userPreferedRows
    puarDataView setItemsPerPage (pageSize)
    puarDataView
  } //end of creating a DataView.
 /**
   * To create the text area component.
   */
  def getTextArea[String](container: WebMarkupContainer, wid: java.lang.String, model: IModel[String]): TextArea[String] = {
    var ta = new TextArea(wid, model)
    ta setOutputMarkupId true
    container add ta
    
    ta.add(new AjaxFormComponentUpdatingBehavior("onchange") {
      def onUpdate(target: AjaxRequestTarget) {
        target.add(ta);
      }
    })

    ta.add(new AjaxFormComponentUpdatingBehavior("onkeydown") {
      def onUpdate(target: AjaxRequestTarget) {
        parent.buttonPanel.setBtnEnabled(true, target) // To enable the buttons 
      }
    })
    ta
  } //end of getTextArea

  /** This method creates an ajax enabled input field */
  def createTextField[T](markupid: String, model: IModel[T]): MSRichGenTextField[T] = {
    val textField = MSRichGenTextField(markupid, model);
    textField.add(new AjaxFormComponentUpdatingBehavior("onchange") {
      def onUpdate(target: AjaxRequestTarget) {
        target.add(textField);
      }
    })

    /* To enable the buttons */
    textField.add(new AjaxFormComponentUpdatingBehavior("onkeydown") {
      def onUpdate(target: AjaxRequestTarget) {
        parent.buttonPanel.setBtnEnabled(true, target)
      }
    })
    
    //mark the SL line as updated in order to re-validate it at save time
    for (cutOffEle <- (selectedParent.cutOffTimes.filter(_.store == None))) {
    	cutOffEle.setChangeType(StateChangeType.UPDATE)
	}

    textField
  } //end of createTextField

  /**
   * To show the respective chaild records of the selected parent.
   */
  def setProperParent(execute: Boolean) = {
    /* Based on the navigation selected, need to capture the selected parent to show the chailds.
		 * When user navigates the page, the header record of that page chailds will be shown.*/
    val selPuarPage = (puarPager.getPageable().getCurrentPage() + 1).toInt

    if (currPuarPage != selPuarPage || execute) {
      currPuarPage = selPuarPage
      var selParentNo = 0

      if (pageSize >= parentList.size) {
        selParentNo = puarPager.getPageable().getCurrentPage().intValue()
      } else {
        selParentNo = ((selPuarPage * pageSize) - pageSize)
      }
      if (selParentNo < 0) selParentNo = 0

      /* To show the first parent record, and its Childs as selected onces.*/
      setSelectedParentObject(parentList.get(selParentNo))
      chaildList.clear()
      chaildList.appendAll(selectedParent.cutOffTimes)
    } //end of page check.
  } //end of doPopulateChaildRecords

  /* To get the number of items per page*/
  def getItemsPerPage: Int = puarDataView.getItemsPerPage().toInt

  /* Create table header List */
  var childLinkMap = ListMap[String, AjaxLink[String] with java.io.Serializable]();

  chaildwmc add createChildIndicatingAjaxLink("SLLink", childLinkMap, classOf[Int])
  chaildwmc add createChildIndicatingAjaxLink("StoreLink", childLinkMap, classOf[Int])
  chaildwmc add createChildIndicatingAjaxLink("CutOffTime1Link", childLinkMap, classOf[Int])
  chaildwmc add createChildIndicatingAjaxLink("CutOffTime2Link", childLinkMap, classOf[Int])
  chaildwmc add createChildIndicatingAjaxLink("OrderTime1Link", childLinkMap, classOf[Int])
  chaildwmc add createChildIndicatingAjaxLink("OrderTime2Link", childLinkMap, classOf[Int])
  chaildwmc add createChildIndicatingAjaxLink("SelfServiceLink", childLinkMap, classOf[Int])
  chaildwmc add createChildIndicatingAjaxLink("stockdeallocation1Link", childLinkMap, classOf[Int])
  chaildwmc add createChildIndicatingAjaxLink("stockdeallocation2Link", childLinkMap, classOf[Int])
  chaildwmc add createChildIndicatingAjaxLink("port1Lnk", childLinkMap, classOf[Int])
  chaildwmc add createChildIndicatingAjaxLink("port2Lnk", childLinkMap, classOf[Int])
  chaildwmc add createChildIndicatingAjaxLink("CutOffDelButtonLink", childLinkMap, classOf[Int])

  /* To handle ajax links click operation*/
  def createChildIndicatingAjaxLink(id: String, linkMap: ListMap[String, AjaxLink[String] with java.io.Serializable], classType: Class[_]) = {
    var cutTimeSort = true
    val result = new MSIndicatingAjaxSortLink[String](id, classType) with java.io.Serializable {
      def onClick(target: AjaxRequestTarget) {

        /* Clear and append the existing parent list to temp list*/
        tempChaildLiBuf.clear(); tempChaildLiBuf.appendAll(chaildList)

        chaildList.clear
        var cutSortAlg = this.getId() match {
          case ("SLLink") if cutTimeSort => (a1: PuarCutOffTimeEntity, a2: PuarCutOffTimeEntity) => if (a1.sl < a2.sl) true else false
          case ("SLLink") => (a1: PuarCutOffTimeEntity, a2: PuarCutOffTimeEntity) => if (a1.sl > a2.sl) true else false

          case ("StoreLink") if cutTimeSort => (a1: PuarCutOffTimeEntity, a2: PuarCutOffTimeEntity) => {
            (a1.store.asInstanceOf[Option[Int]].getOrElse(0) < a2.store.asInstanceOf[Option[Int]].getOrElse(0))
          }
          case ("StoreLink") => (a1: PuarCutOffTimeEntity, a2: PuarCutOffTimeEntity) => {
            (a1.store.asInstanceOf[Option[Int]].getOrElse(0) > a2.store.asInstanceOf[Option[Int]].getOrElse(0))
          }
          case ("CutOffTime1Link") if cutTimeSort => (a1: PuarCutOffTimeEntity, a2: PuarCutOffTimeEntity) => a1.cutOffTime1 < a2.cutOffTime1
          case ("CutOffTime1Link") => (a1: PuarCutOffTimeEntity, a2: PuarCutOffTimeEntity) => a1.cutOffTime1 > a2.cutOffTime1

          case ("CutOffTime2Link") if cutTimeSort => (a1: PuarCutOffTimeEntity, a2: PuarCutOffTimeEntity) => {
            (a1.cutOffTime2.asInstanceOf[Option[String]].getOrElse("") < a2.cutOffTime2.asInstanceOf[Option[String]].getOrElse(""))
          }
          case ("CutOffTime2Link") => (a1: PuarCutOffTimeEntity, a2: PuarCutOffTimeEntity) => {
            (a1.cutOffTime2.asInstanceOf[Option[String]].getOrElse("") > a2.cutOffTime2.asInstanceOf[Option[String]].getOrElse(""))
          }
          
          case ("OrderTime1Link") if cutTimeSort => (a1: PuarCutOffTimeEntity, a2: PuarCutOffTimeEntity) => (a1.selfServiceStartTime.asInstanceOf[Option[String]].getOrElse("") < a2.selfServiceStartTime.asInstanceOf[Option[String]].getOrElse(""))
          case ("OrderTime1Link") => (a1: PuarCutOffTimeEntity, a2: PuarCutOffTimeEntity) => (a1.selfServiceStartTime.asInstanceOf[Option[String]].getOrElse("") > a2.selfServiceStartTime.asInstanceOf[Option[String]].getOrElse(""))
          
          case ("OrderTime2Link") if cutTimeSort => (a1: PuarCutOffTimeEntity, a2: PuarCutOffTimeEntity) => (a1.selfServiceEndTime.asInstanceOf[Option[String]].getOrElse("") < a2.selfServiceEndTime.asInstanceOf[Option[String]].getOrElse(""))
          case ("OrderTime2Link") => (a1: PuarCutOffTimeEntity, a2: PuarCutOffTimeEntity) => (a1.selfServiceEndTime.asInstanceOf[Option[String]].getOrElse("") > a2.selfServiceEndTime.asInstanceOf[Option[String]].getOrElse(""))
          
          case ("stockdeallocation1Link") if cutTimeSort => (a1: PuarCutOffTimeEntity, a2: PuarCutOffTimeEntity) => (a1.stockdeallocationForCOT1.asInstanceOf[Option[String]].getOrElse("") < a2.stockdeallocationForCOT1.asInstanceOf[Option[String]].getOrElse(""))
          case ("stockdeallocation1Link") => (a1: PuarCutOffTimeEntity, a2: PuarCutOffTimeEntity) => (a1.stockdeallocationForCOT1.asInstanceOf[Option[String]].getOrElse("") > a2.stockdeallocationForCOT1.asInstanceOf[Option[String]].getOrElse(""))
          
          case ("stockdeallocation2Link") if cutTimeSort => (a1: PuarCutOffTimeEntity, a2: PuarCutOffTimeEntity) => (a1.stockdeallocationForCOT2PRED.asInstanceOf[Option[String]].getOrElse("") < a2.stockdeallocationForCOT2PRED.asInstanceOf[Option[String]].getOrElse(""))
          case ("stockdeallocation2Link") => (a1: PuarCutOffTimeEntity, a2: PuarCutOffTimeEntity) => (a1.stockdeallocationForCOT2PRED.asInstanceOf[Option[String]].getOrElse("") > a2.stockdeallocationForCOT2PRED.asInstanceOf[Option[String]].getOrElse(""))
         
          
           case ("port1Lnk") if cutTimeSort => (a1: PuarCutOffTimeEntity, a2: PuarCutOffTimeEntity) => (a1.port1.asInstanceOf[Option[String]].getOrElse("") < a2.port1.asInstanceOf[Option[String]].getOrElse(""))
          case ("port1Lnk") => (a1: PuarCutOffTimeEntity, a2: PuarCutOffTimeEntity) => (a1.port1.asInstanceOf[Option[String]].getOrElse("") > a2.port1.asInstanceOf[Option[String]].getOrElse(""))
          
          case ("port2Lnk") if cutTimeSort => (a1: PuarCutOffTimeEntity, a2: PuarCutOffTimeEntity) => (a1.port2.asInstanceOf[Option[String]].getOrElse("") < a2.port2.asInstanceOf[Option[String]].getOrElse(""))
          case ("port2Lnk") => (a1: PuarCutOffTimeEntity, a2: PuarCutOffTimeEntity) => (a1.port2.asInstanceOf[Option[String]].getOrElse("") > a2.port2.asInstanceOf[Option[String]].getOrElse(""))
         
        /*  case ("port1Lnk") if cutTimeSort => (a1: PuarCutOffTimeEntity, a2: PuarCutOffTimeEntity) => a1.port1< a2.port1
          case ("port1Lnk") => (a1: PuarCutOffTimeEntity, a2: PuarCutOffTimeEntity) => a1.port1> a2.port1
          
          case ("port2Lnk") if cutTimeSort => (a1: PuarCutOffTimeEntity, a2: PuarCutOffTimeEntity) => a1.port2 < a2.port2
          case ("port2Lnk") => (a1: PuarCutOffTimeEntity, a2: PuarCutOffTimeEntity) => a1.port2> a2.port2
       */
          case _ => (a1: PuarCutOffTimeEntity, a2: PuarCutOffTimeEntity) => true
        } //end of match

        cutTimeSort = !cutTimeSort
        chaildList.appendAll(tempChaildLiBuf.sortWith(cutSortAlg))

        target.add(chaildwmc)
      } //end of onClick
    } //end of MSIndicatingAjaxSortLink
    result.setOutputMarkupId(true)
    linkMap += (id -> result)
    result
  } //end of createIndicatingAjaxLink

  /* Data provider (model) for the chaild table */
  var ldvChild = new ListDataProvider[PuarCutOffTimeEntity](chaildList)

  /* Data view for the table */
  var cutOffTimeDataView = prepareCutOffTimeDataView(ldvChild)

  chaildwmc.add(cutOffTimeDataView)
  /* To handle the page navigation for the table */
  chaildwmc.add(new MSPagingNavigatorWithSizeControl("CUTOFFPAGER", cutOffTimeDataView, null, true, null, null, null,"cutOffTimeDataView"))
  mainwmc.add(chaildwmc)

  var selectedChildItemNo = 0
  def getSelectedChildItemNo() = selectedChildItemNo  

  /**
   * To get the DataView object based on the given ListDataProvider
   */
  def prepareCutOffTimeDataView(ldv: ListDataProvider[PuarCutOffTimeEntity]): DataView[PuarCutOffTimeEntity] = {
    var cutOffTimeDataView = new DataView[PuarCutOffTimeEntity]("CUTOFFTable", ldv) {
      val serialVersionUID = 1L

      @Override
      def populateItem(item: Item[PuarCutOffTimeEntity]) {
        //      at least for one WMC we have to add the even  
        //#W6S
        val wmc = new RowWMC("wmc", item)
        wmc.setOutputMarkupId(true)
//        val wmc = new RowWMC("wmc", item, (target: AjaxRequestTarget, item: Item[PuarCutOffTimeEntity]) => {}, getSelectedChildItemNo)
        //#W6E
        //        val wmc = new WebMarkupContainer("wmc")
        val cutOffTimeEntity = item.getModelObject()
        //        val evenOddModel = new Model(if (item.getIndex() % 2 == 0) "even" else "odd")
        //        wmc.add(new AttributeModifier("class", true, evenOddModel))
        //        item.setOutputMarkupId(true)
        item add wmc

        /* To capture the selected row/object in the data view 			  
				item.add(new AjaxEventBehavior("onclick") {
					def onEvent(target: AjaxRequestTarget) {					
						setSelectedChildObject(item.getModelObject)
					}				  				 
				})*/

        /* Wicket binding and column binding value object */
        var msaelSl = new MSAjxEditableLabel("SL", VarModel(cutOffTimeEntity.sl, cutOffTimeEntity.sl_=))
        msaelSl.setVisible(childLinkMap.get("SLLink").get.isVisible)
        msaelSl.setEnabled(false)
        wmc.add(msaelSl)

        var storeModel = VarModel(cutOffTimeEntity.store, cutOffTimeEntity.store_=, (s: String) => if(s != null && !s.equals("")) Option(s.toInt) else None)
        var msaelStore = createTextField("Store", storeModel).setVisible(childLinkMap.get("StoreLink").get.isVisible)
        msaelStore.setEnabled(false)
        wmc.add(msaelStore)

        var ct1Model = VarModel(cutOffTimeEntity.cutOffTime1, cutOffTimeEntity.cutOffTime1_=)
        wmc.add(createTextField("CutOffTime1", ct1Model).setVisible(childLinkMap.get("CutOffTime1Link").get.isVisible))

        var ct2Model = VarModel(cutOffTimeEntity.cutOffTime2, cutOffTimeEntity.cutOffTime2_=, (s: String) => if(s != null && !s.equals("")) Option(s.toString) else None)
        var msaelCt2 = createTextField("CutOffTime2", ct2Model).setVisible(childLinkMap.get("CutOffTime2Link").get.isVisible)
        wmc.add(msaelCt2)
        
        var ot1Model = VarModel(cutOffTimeEntity.selfServiceStartTime, cutOffTimeEntity.selfServiceStartTime_=, (s: String) => if(s != null && !s.equals("")) Option(s.toString) else None)
        val ord1 = MSRichGenTextField("OrderTime1", ot1Model)(MSCompSettings(()=>(childLinkMap.get("OrderTime1Link").get.isVisible && cutOffTimeEntity.store == None), ()=>isAdmin))
        ord1.add(new AjaxFormComponentUpdatingBehavior("onchange") {
	      def onUpdate(target: AjaxRequestTarget) {
	        target.add(ord1);
	      }
	    })
	
	    /* To enable the buttons */
	    ord1.add(new AjaxFormComponentUpdatingBehavior("onkeydown") {
	      def onUpdate(target: AjaxRequestTarget) {
	        parent.buttonPanel.setBtnEnabled(true, target)
	      }
	    })
        wmc.add(ord1)
        
        var ot2Model = VarModel(cutOffTimeEntity.selfServiceEndTime, cutOffTimeEntity.selfServiceEndTime_=, (s: String) => if(s != null && !s.equals("")) Option(s.toString) else None)
        val ord2 = MSRichGenTextField("OrderTime2", ot2Model)(MSCompSettings(()=>(childLinkMap.get("OrderTime2Link").get.isVisible && cutOffTimeEntity.store == None), ()=>isAdmin))
        ord2.add(new AjaxFormComponentUpdatingBehavior("onchange") {
	      def onUpdate(target: AjaxRequestTarget) {
	        target.add(ord2);
	      }
	    })
	
	    /* To enable the buttons */
	    ord2.add(new AjaxFormComponentUpdatingBehavior("onkeydown") {
	      def onUpdate(target: AjaxRequestTarget) {
	        parent.buttonPanel.setBtnEnabled(true, target)
	      }
	    })
        wmc.add(ord2)
        
        val ajaxCheckBoxFunct = (target: AjaxRequestTarget) => {
          parent.buttonPanel.setBtnEnabled(true, target)
        }
        
        var enableStoreModel = MSAjaxCheckBox("selectStore", VarModel(cutOffTimeEntity.selfServiceEnabledStore, cutOffTimeEntity.selfServiceEnabledStore_=),
          ajaxCheckBoxFunct, wmc){MSCompSettings(()=>childLinkMap.get("SelfServiceLink").get.isVisible, ()=>isAdmin)}

        
        
        var Sda1Model = VarModel(cutOffTimeEntity.stockdeallocationForCOT1, cutOffTimeEntity.stockdeallocationForCOT1_=, (s: String) => if(s != null && !s.equals("")) Option(s.toString) else None)
        val Sda1 = MSRichGenTextField("Stockdeallocation1", Sda1Model)(MSCompSettings(()=>(childLinkMap.get("stockdeallocation1Link").get.isVisible && cutOffTimeEntity.store == None), ()=>isAdmin))
        Sda1.add(new AjaxFormComponentUpdatingBehavior("onchange") {
        def onUpdate(target: AjaxRequestTarget) {
          target.add(Sda1);
        }
      })
  
      /* To enable the buttons */
      Sda1.add(new AjaxFormComponentUpdatingBehavior("onkeydown") {
        def onUpdate(target: AjaxRequestTarget) {
          parent.buttonPanel.setBtnEnabled(true, target)
        }
      })
        wmc.add(Sda1) 
        
        var Sda2Model = VarModel(cutOffTimeEntity.stockdeallocationForCOT2PRED, cutOffTimeEntity.stockdeallocationForCOT2PRED_=, (s: String) => if(s != null && !s.equals("")) Option(s.toString) else None)
        val Sda2 = MSRichGenTextField("Stockdeallocation2", Sda2Model)(MSCompSettings(()=>(childLinkMap.get("stockdeallocation2Link").get.isVisible && cutOffTimeEntity.store == None), ()=>isAdmin))
        Sda2.add(new AjaxFormComponentUpdatingBehavior("onchange") {
        def onUpdate(target: AjaxRequestTarget) {
          target.add(Sda2);
        }
      })
  
      /* To enable the buttons */
      Sda2.add(new AjaxFormComponentUpdatingBehavior("onkeydown") {
        def onUpdate(target: AjaxRequestTarget) {
          parent.buttonPanel.setBtnEnabled(true, target)
        }
      })
        wmc.add(Sda2) 
        
         
        var portmodel1 = VarModel(cutOffTimeEntity.port1, cutOffTimeEntity.port1_=, (s: String) => if(s != null && !s.equals("")) Option(s.toString) else None)
        val pt = MSRichGenTextField("port1", portmodel1)(MSCompSettings(()=>(childLinkMap.get("port1Lnk").get.isVisible && cutOffTimeEntity.store == None), ()=>isAdmin))
        pt.add(new AjaxFormComponentUpdatingBehavior("onchange") {
        def onUpdate(target: AjaxRequestTarget) {
          target.add(pt);
        }
      })
  
      /* To enable the buttons */
      pt.add(new AjaxFormComponentUpdatingBehavior("onkeydown") {
        def onUpdate(target: AjaxRequestTarget) {
          parent.buttonPanel.setBtnEnabled(true, target)
        }
      })
        wmc.add(pt) 
          
        var portmodel2 = VarModel(cutOffTimeEntity.port2, cutOffTimeEntity.port2_=, (s: String) => if(s != null && !s.equals("")) Option(s.toString) else None)
        val pt1 = MSRichGenTextField("port2", portmodel2)(MSCompSettings(()=>(childLinkMap.get("port2Lnk").get.isVisible && cutOffTimeEntity.store == None), ()=>isAdmin))
        pt1.add(new AjaxFormComponentUpdatingBehavior("onchange") {
        def onUpdate(target: AjaxRequestTarget) {
          target.add(pt1);
        }
      })
  
      /* To enable the buttons */
      pt1.add(new AjaxFormComponentUpdatingBehavior("onkeydown") {
        def onUpdate(target: AjaxRequestTarget) {
          parent.buttonPanel.setBtnEnabled(true, target)
        }
      })
        wmc.add(pt1) 
         
        
        var delRendButton = renderCutOffTimeDelImage("CutOffDelButton", item)
        wmc.add(delRendButton.setVisible(childLinkMap.get("CutOffTime2Link").get.isVisible))
        //msaelStore.setEnabled(delRendButton.isEnabled())
      } //end of populateItem 
    } //end of DataView
/*UFM-524 Usability - Ease up screen handling by saving number of lines user-screen individual*/
  val userPreferedRows=parent.rootSession.getUserPreferedRowsInDB("cutOffTimeDataView")
  if(userPreferedRows!=0)pageSize=userPreferedRows
    cutOffTimeDataView setItemsPerPage (pageSize)
    cutOffTimeDataView
  } //end of creating a DataView.	

  /**
   * To add the new PUAR to the data view.
   */
  var newPuar: Int = 1
  var newBubpToCB: java.lang.Boolean = false
  var newSpToMD: java.lang.Boolean = false
  var newNfpValidForDC: java.lang.Boolean = false
  var newExcluDCStore: java.lang.Boolean = false
  var newOrderSchema: java.lang.Boolean = true
  var newStockOrderPerlTime: Int = 1
  var newCopyPeriodSupplier: Int = 1
  var newQuantityValues: Int = 1
  var newHoldMDLSExp: java.lang.Boolean = false
  var newMail:String=""
  var newDistributionKey:java.lang.Boolean = false
  var newConsiderOnlyGre:java.lang.Boolean = false
  var newConsiderType4Display:java.lang.Boolean = false
  var newMdlsPrice:java.lang.Boolean = false
  var newEmailCheck: java.lang.Boolean = false
  var newFaxCheck: java.lang.Boolean = false
  var newPdfCheck: java.lang.Boolean = false
  var newEmailDrop: java.lang.Boolean = false
  var newFaxDrop: java.lang.Boolean = false
  var newPdfDrop: java.lang.Boolean = false
  var newIsSelect=RootAppConstants.BUBP
  var newArtExchangeSearchTyp = RootAppConstants.DESC
  var newAutoArtExchangeSearchTyp = RootAppConstants.NO
  var newMandAsstCode4Store:String=""
  var newStoreSplitDist:java.lang.Boolean = false
  /**
   * Open the model dialog to create a new PUAR
   */
//#W6S  
//  var addPuar = new MSAjaxLink("AddPAUAR") {
//    private val serialVersionUID: Long = 1L
//    def onClick(target: AjaxRequestTarget) = {
//      /* To open a model dialog */
//      try {
//        parent.removeMsg(target)
//        val modalpanel = new CreatePuarPanel(modal.getContentId, modal, PurchaseAreaTabPanel.this)
//        modal.setContent(modalpanel)
//        modal.setTitle(parent.getKeyVal("createNewPuarTitle"))
//        /* To set the focus component */
//        target.focusComponent(modalpanel.puar)
//
//        /* To avoid the Warning "Do you want to navigate away from this page */
//        target.appendJavaScript("Wicket.Window.unloadConfirmation = false;");
//        modal.show(target)
//      } catch {
//        case e: Throwable => log.error("" ,e)
//      }
//    } //end of onSubmit
//    def onError(target: AjaxRequestTarget) = {}
//  };
//  mainwmc.add(addPuar)
  val addPuarOnClick = (target: AjaxRequestTarget) => {
      /* To open a model dialog */
      try {
        parent.removeMsg(target)
        val modalpanel = new CreatePuarPanel(modal.getContentId, modal, PurchaseAreaTabPanel.this)
        modal.setContent(modalpanel)
        modal.setTitle(parent.getKeyVal("createNewPuarTitle"))
        /* To set the focus component */
        target.focusComponent(modalpanel.puar)

        /* To avoid the Warning "Do you want to navigate away from this page */
        target.appendJavaScript("Wicket.Window.unloadConfirmation = false;");
        modal.show(target)
      } catch {
        case e: Throwable => log.error("" ,e)
      }
    }
  val addPuar = MSAjaxLink("AddPAUAR", addPuarOnClick, mainwmc) 
  mainwmc.add(new TableClickSelectionBehavior("#puartable"))
  mainwmc.add(new TableHighlightBehavior("#puartable"))

  /**
   * To add the new CuttOffTime record to the data view.
   */
  var newSl: Int = -1
  var newStore: String = ""
  var newCTime1 = ""
  var newCTime2 = ""
  var newOrderTime1 = ""
  var newOrderTime2 = ""
  var selectStore = false
  var newstockdeallocation1 = ""
  var newstockdeallocation2 = ""
  var newport1=""
  var newport2=""
    
//#W6S    
//  var addCutofftime = new MSAjaxLink("AddCuttOffTime") {
//    private val serialVersionUID: Long = 1L
//    def onClick(target: AjaxRequestTarget) = {
//      /* To open a model dialog */
//      try {
//        parent.removeMsg(target)
//        if (parentList.size > 0 && parent.slInitList.size > 0 && parent.storeInitList.size > 0) {
//          val modalpanel = new CreateCutoffTimePanel(modal.getContentId, modal, PurchaseAreaTabPanel.this)
//          modal.setContent(modalpanel)
//          modal.setTitle(parent.getKeyVal("createNewCutoffTimeTitle"))
//          /* To set the focus component */
//          target.focusComponent(modalpanel.salesLine)
//
//          /* To avoid the Warning "Do you want to navigate away from this page */
//          target.appendJavaScript("Wicket.Window.unloadConfirmation = false;");
//          modal.show(target)
//        }
//      } catch { case e: Throwable => log.error("" ,e) }
//    } //end of onClick
//
//    def onError(target: AjaxRequestTarget) = {}
//  };
//  chaildwmc.add(addCutofftime)
  val addCutofftimeOnClick = (target: AjaxRequestTarget) => {
      /* To open a model dialog */
      try {
        parent.removeMsg(target)
        if (parentList.size > 0 && parent.slInitList.size > 0 && parent.storeInitList.size > 0) {
          val modalpanel = new CreateCutoffTimePanel(modal.getContentId, modal, PurchaseAreaTabPanel.this)
          modal.setContent(modalpanel)
          modal.setTitle(parent.getKeyVal("createNewCutoffTimeTitle"))
          /* To set the focus component */
          target.focusComponent(modalpanel.salesLine)

          /* To avoid the Warning "Do you want to navigate away from this page */
          target.appendJavaScript("Wicket.Window.unloadConfirmation = false;");
          modal.show(target)
        }
      } catch { case e: Throwable => log.error("" ,e) }
    }
  val addCutofftime = MSAjaxLink("AddCuttOffTime", addCutofftimeOnClick, chaildwmc) 
//#W6E    
  chaildwmc.add(new TableClickSelectionBehavior("#cutofftimestable"))
  chaildwmc.add(new TableHighlightBehavior("#cutofftimestable"))

  /**
   * To populate the list of child records (CutOffTimes) based on the selected PurchaseArea
   */
  def populateChildRecords(target: AjaxRequestTarget, _childRecords: ListBuffer[PuarCutOffTimeEntity]) = {
    chaildList.clear()
    chaildList.appendAll(_childRecords)
    target.add(chaildwmc)
  } //end of populateChildRecords  

  /**
   * To render the delete button of PUAR record and if user clicks on it
   * it will delete the given PUAR from the parent list.
   */
  def renderPuarDelImage(markupid: String, item: Item[PuarchaseAreaEntity]): MSAjaxLink[_] = {
  
//W6S    
//    val ajButton = new MSAjaxLink(markupid) {
//      def onClick(target: AjaxRequestTarget): Unit = {
//        try {
//          selectedParent = item.getModelObject
//          setDeleteStateChangeType(item.getModelObject)
//          parentList.-=(item.getModelObject)
//
//          if (parentList.size > 0) {
//            /* Set the proper parent after deletion and populate the 
//	           * child records */
//            setProperParent(true)
//            populateChildRecords(target, selectedParent.cutOffTimes)
//          } else {
//            //selectedParent = parentList.head
//            populateChildRecords(target, new ListBuffer[PuarCutOffTimeEntity]())
//          } //end of parentList elements check.
//
//          target.add(mainwmc) // has the problem that the confirmatin Dialog will cause a 
//          // focus lost  - that causes that the Tab is lateron not selected .... .
//        } finally { parent.buttonPanel.setBtnEnabled(true, target) }
//
//        parent.buttonPanel.setBtnEnabled(true, target)
//      } //end of onClick
//      def onError(target: AjaxRequestTarget) = {}
//
//      /* To get the confirmation dialog before delete the record */
//      override def getAjaxCallDecorator(): IAjaxCallDecorator = {
//        new AjaxPreprocessingCallDecorator(super.getAjaxCallDecorator()) {
//          override def preDecorateScript(script: CharSequence): CharSequence = {
//            var conMsg = parent.getKeyVal("deleteConfirmation")
//            "if(!confirm('" + conMsg + "')) return false;" + script
//          }
//        };
//      } //end of getAjaxCallDecorator  """document.getElementByID("mainwmc'").focus(); """ 
//    };
//    /* Only for admin user it will be enabled */
//    ajButton setEnabled isAdmin
//    ajButton
//W6E

    val onClickFunc = (target: AjaxRequestTarget) => {
        try {
          selectedParent = item.getModelObject
          setDeleteStateChangeType(item.getModelObject)
          parentList.-=(item.getModelObject)

          if (parentList.size > 0) {
            /* Set the proper parent after deletion and populate the 
	           * child records */
            setProperParent(true)
            populateChildRecords(target, selectedParent.cutOffTimes)
          } else {
            //selectedParent = parentList.head
            populateChildRecords(target, new ListBuffer[PuarCutOffTimeEntity]())
          } //end of parentList elements check.

          target.add(mainwmc) // has the problem that the confirmatin Dialog will cause a 
          // focus lost  - that causes that the Tab is lateron not selected .... .
        } finally { parent.buttonPanel.setBtnEnabled(true, target) }

        parent.buttonPanel.setBtnEnabled(true, target)
          }

    val ajButton = MSAjaxLink(markupid, onClickFunc) (
        MSAjaxSettings(ConfirmationListener(parent, "deleteConfirmation"),MSCompSettings(() => true, () => isAdmin)))
//    ajButton.ajaxSettings.aclList.+:(ConfirmationBehavior(parent, "deleteConfirmation"))
    ajButton
  } //end renderPuarDelImage

  /**
   * To render the delete button of CutOffTimes record and if user clicks on it
   * it will delete the given CutOffTime record from the child list.
   */
  def renderCutOffTimeDelImage(markupid: String, item: Item[PuarCutOffTimeEntity]): MSAjaxLink[_] = {
    
//W6S    
//    val ajButton = new MSAjaxLink(markupid) {
//      def onClick(target: AjaxRequestTarget): Unit = {
//        try {
//          setDeleteStateChangeType(item.getModelObject)
//          populateChildRecords(target, selectedParent.cutOffTimes.-=(item.getModelObject))
//        } finally { parent.buttonPanel.setBtnEnabled(true, target) }
//      } //end of onClick
//
//      def onError(target: AjaxRequestTarget) = {}
//
//      /* To get the confirmation dialog before delete the record */
//      override def getAjaxCallDecorator(): IAjaxCallDecorator = {
//        new AjaxPreprocessingCallDecorator(super.getAjaxCallDecorator()) {
//          override def preDecorateScript(script: CharSequence): CharSequence = {
//            var conMsg = parent.getKeyVal("deleteConfirmation")
//            "if(!confirm('" + conMsg + "')) return false;" + script;
//          }
//        };
//      } //end of getAjaxCallDecorator
//
//      override protected def onConfigure() = {
//        setVisibilityAllowed(item.getModelObject().canDelete)
//      }
//    };
//    /* Only admin user can delete the, cutofftime */
//    if (!isAdmin) ajButton.setEnabled(false)
//    ajButton
//W6E
    
    val onClickFunc = (target: AjaxRequestTarget) => {
        try {
          setDeleteStateChangeType(item.getModelObject)
          populateChildRecords(target, selectedParent.cutOffTimes.-=(item.getModelObject))
        } finally { parent.buttonPanel.setBtnEnabled(true, target) }
          }

    val ajButton = MSAjaxLink(markupid, onClickFunc) (
        MSAjaxSettings(ConfirmationListener(parent, "deleteConfirmation"),MSCompSettings(() => true, () => isAdmin)))
//    ajButton.ajaxSettings.aclList.+:(ConfirmationBehavior(parent, "deleteConfirmation"))
    ajButton
  } //end of renderCutOffTimeDelImage

  /**
   * To set the selected master value object to the global object.
   */
  def setSelectedParentObject(selVO: PuarchaseAreaEntity): Unit = selectedParent = selVO

  /**
   * To set the selected master value object to the global object.
   *
   * def setSelectedChildObject(selVO:PuarCutOffTimeEntity) = selectedChaild = selVO
   */

  /**
   * To set the delete state change type for both PuarchaseAreaEntity
   * and PuarCutOffTimeEntity objects
   */
  def setDeleteStateChangeType(obj: Any) = {
    if (obj.isInstanceOf[PuarchaseAreaEntity]) {
      var puarEntity: PuarchaseAreaEntity = obj.asInstanceOf[PuarchaseAreaEntity]

      if (puarEntity._id != null) {
        if (delMap.contains(selectedParent._id.get)) {
          var lb = delMap.get(selectedParent._id.get).get
          puarEntity.cutOffTimes.foreach { ele =>
            if (ele._id != None) lb.append(ele._id.get)
          } //end of foreach

          lb.append(-1)
        } else {
          var lb = new ListBuffer[Int]()
          puarEntity.cutOffTimes.foreach { ele =>
            if (ele._id != None) lb.append(ele._id.get)
          } //end of foreach

          lb.append(-1)
          delMap += (puarEntity._id.get -> lb)
        } //end of contains check.														
      } //end of null check.						
    } else if (obj.isInstanceOf[PuarCutOffTimeEntity]) {
      var ctEntity: PuarCutOffTimeEntity = obj.asInstanceOf[PuarCutOffTimeEntity]
      if (ctEntity._id != None && selectedParent._id != None) {
        if (delMap.contains(selectedParent._id.get)) {
          delMap.get(selectedParent._id.get).get.append(ctEntity._id.get)
        } else {
          var lb = new ListBuffer[Int]()
          lb.append(ctEntity._id.get)

          delMap += (selectedParent._id.get -> lb)
        }
      }
    } //end of object check.		
  } //end of setDeleteStateChangeType

//  /**
//   * To validate all the cutoff times in the given list of PUARs,
//   * otherwise the message will be send it to the feedback panel
//   */
//  def isValidPUARs(liPuar: ListBuffer[PuarchaseAreaEntity], target: AjaxRequestTarget): Boolean = {
//    var sbCotCheck = new StringBuffer()
//
//    try {
//      sbCotCheck = validate.isValidPUARsss(liPuar)
//    } catch {
//      case e: Throwable => {
//        log.error("PUAR validation is failed dueto the following reason:" ,e)
//        throw e
//      }
//    }
//    /* PUAR definitions are not valid, Show it in feedback panel */
//    if (sbCotCheck.length > 0) {
//      parent.showErrorMsg(sbCotCheck.toString(), target)
//      return false
//    } //end of isValidCutOffTimes		
//
//    try {
//      sbCotCheck = validate.isValidCTs(liPuar)
//    } catch {
//      case e: Throwable => {
//        log.error("PUAR validation is failed dueto the following reason:" ,e)
//        throw e
//      }
//    }
//
//    if (sbCotCheck.length == 0) return true
//    else {
//      /* Show it in feedback panel */
//      if (sbCotCheck.length() > 0) {
//        var str1 = parent.getKeyVal("correctTheFollowingCTs")
//        var str2 = parent.getKeyVal("noteValidTimeFormat")
//        parent.showErrorMsg(str1 + str2 + sbCotCheck.toString(), target)
//      }
//
//      return false
//    } //end of isValidCutOffTimes
//  } //end of doValidate
  
  /**
   * To validate the given input,
   * otherwise the message will be send it to the feedback panel
   */
  def isValidEmailName(liPuar: ListBuffer[PuarchaseAreaEntity], target: AjaxRequestTarget): Boolean = {
    var sb = new StringBuffer
    var isValid = true
    try {
      
       liPuar.foreach(ele =>
        if (sb.length == 0) sb = validate.isValidEmailID(ele.emailLOV))            
  
    } catch {
      case e: Throwable => {
        log.error("puarchase area validation is failed dueto the following reason:" ,e)
        throw e
      }
    }

    if (sb.length > 0) {
      /* Show it in feedback panel */
      parent.showErrorMsg(sb.toString(), target)
      isValid = false
    }
    
    isValid 
  } //end of doValidate 
  
  
   /**
   * To validate the given input,
   * otherwise the message will be send it to the feedback panel
   */
  def isValidAsstCodes(liPuar: ListBuffer[PuarchaseAreaEntity], target: AjaxRequestTarget): Boolean = {
    var sb = new StringBuffer
    var isValid = true
    try {
      
       liPuar.foreach(ele =>
        if (sb.length == 0) sb = validate.isValidAsstCode4Store(ele.mandAsstCode4Store))            
  
    } catch {
      case e: Throwable => {
        log.error("puarchase area validation is failed dueto the following reason:" ,e)
        throw e
      }
    }

    if (sb.length > 0) {
      /* Show it in feedback panel */
      parent.showErrorMsg(sb.toString(), target)
      isValid = false
    }
    
    isValid 
  } //end of doValidate
  
  /**
   * To validate the given input full sorttext,
   * otherwise the message will be send it to the feedback panel
   */
  def isValidFullsorttext(liPuar: ListBuffer[PuarchaseAreaEntity], target: AjaxRequestTarget): Boolean = {
    var sb = new StringBuffer
    var isValid = true
   
    try {
      
       liPuar.foreach(ele =>
        if (sb.length == 0) sb = validate.isValidFullsorttextlanguage(ele.sortTextCheck))            
  
    } catch {
      case e: Throwable => {
        log.error("puarchase area validation is failed dueto the following reason:" ,e)
        throw e
      }
    }

    if (sb.length > 0) {
      /* Show it in feedback panel */
      parent.showErrorMsg(sb.toString(), target)
      isValid = false
    }
    
    isValid 
  } //end of doValidate
  
  /**
   * To validate the given stocCorrectinType,
   * otherwise the message will be send it to the feedback panel
   */
  def isValidShrinkageStocCorrectionType(liPuar: ListBuffer[PuarchaseAreaEntity], target: AjaxRequestTarget): Boolean = {
    var sb = new StringBuffer
    var isValid = true
   
    try {
      
       liPuar.foreach(ele =>
        if (sb.length == 0) sb = validate.isValidStocTypeCheck(ele.shrinkageStockType))          
  
    } catch {
      case e: Throwable => {
        log.error("puarchase area validation is failed dueto the following reason:" ,e)
        throw e
      }
    }

    if (sb.length > 0) {
      /* Show it in feedback panel */
      parent.showErrorMsg(sb.toString(), target)
      isValid = false
    }
    
    isValid 
  } //end of doValidate
  
  /**
   * To validate the given PriceCorrectionType,
   * otherwise the message will be send it to the feedback panel
   */
  def isValidShrinkagePriceCorrectionType(liPuar: ListBuffer[PuarchaseAreaEntity], target: AjaxRequestTarget): Boolean = {
    var sb = new StringBuffer
    var isValid = true
   
    try {
      
       liPuar.foreach(ele =>
        if (sb.length == 0) sb = validate.isValidPriceTypeCheck(ele.shrinkagePriceType))          
  
    } catch {
      case e: Throwable => {
        log.error("puarchase area validation is failed dueto the following reason:" ,e)
        throw e
      }
    }

    if (sb.length > 0) {
      /* Show it in feedback panel */
      parent.showErrorMsg(sb.toString(), target)
      isValid = false
    }
    
    isValid 
  } //end of doValidate


  /**
   * To validate all the cutoff times in the given list of PUARs,
   * otherwise the message will be send it to the feedback panel
   */
  def isValidPUARs(liPuar: ListBuffer[PuarchaseAreaEntity], target: AjaxRequestTarget): Boolean = {
    var isValid = true; var sbCotCheck = new StringBuffer()
    
    try {
      sbCotCheck = validate.isValidPUARs(liPuar)
    } catch {
      case e: Throwable => {
        log.error("PUAR validation is failed dueto the following reason:" ,e)
        throw e
      }
    }

    (sbCotCheck.length > 0) match {
      case true => {
        parent.showErrorMsg(sbCotCheck.toString(), target)
        isValid = false
      }
      
      case false => {
        try {
          sbCotCheck = validate.isValidCTs(liPuar)
        } catch {
          case e: Throwable => {
            log.error("PUAR validation is failed dueto the following reason:" ,e)
            throw e
          }
        }
        
        (sbCotCheck.length > 0) match {
          case true => {
            var str1 = parent.getKeyVal("correctTheFollowingCTs")
	        var str2 = parent.getKeyVal("noteValidTimeFormat")
	        parent.showErrorMsg(str1 + str2 + sbCotCheck.toString(), target)
	        isValid = false
          }
          case _ => /* Do nothing */
        }
      }
    }//end of outer match.
    
    isValid
  } //end of doValidate
  
  

  /**
   * Method to respond for button panel save.
   */
  override def onSaveClick(target: AjaxRequestTarget) {
    log.debug("Button click is triggered in PUAR Pram class")
    /* Remove it later
    printValues*/

    try {
      /* Send the entity data to sync with DB */
      if (isValidPUARs(parentList, target)) {
       if(isValidEmailName(parentList,target)){
         if(isValidAsstCodes(parentList,target)){
        if(isValidFullsorttext(parentList,target)){
        if(isValidShrinkageStocCorrectionType(parentList,target)){
        if(isValidShrinkagePriceCorrectionType(parentList,target)){
        if (puarGlue.doSync(parentList, delMap)) {
          resetPUAR(target)
          parent.showInfo("savePUARParamsSuccess", target)
          parent.btnPanel.setBtnEnabled(false, target)
        } else parent.showError("savePUARParamsFailed", target)
        }
        }
       }
         }
      }
      } 
      /* if(isValidEmailName(parentList,target)){
         if (puarGlue.doSync(parentList, delMap)) {
          resetPUAR(target)
          parent.showInfo("savePUARParamsSuccess", target)
          parent.btnPanel.setBtnEnabled(false, target)
        } else parent.showError("savePUARParamsFailed", target)
       }
*/    }
    catch {
      case e: Exception => {
        log.error("Save PUAR params failed, reason:" ,e)
        var userMsg = getUserMessage(e)
        if (userMsg.trim().equals("")) {
          parent.showErrorMsg(parent.getKeyVal("savePUARParamsFailed") + ":" + e.getMessage(), target)
        } else {
          parent.showErrorMsg(parent.getKeyVal("savePUARParamsFailed") + ":" + userMsg, target)
        }
      }
    }
  } //end of save click

  /**
   * Method to respond for button panel cancel.
   */
  override def onCancelClick(target: AjaxRequestTarget) {
    resetPUAR(target, false)
  } //end of cancel click.
  
  

  /**
   * To reset the PUAR tab with DB values, like refresh
   */
  def resetPUAR(target: AjaxRequestTarget, isForSave: Boolean = true): Unit = {
    try {
      /* Reload the values from the data base, and refresh the target
			 * by giving the main container */
      getEntityData
      target.add(mainwmc)

      /* Based on existing current page, header records will be shown to the user */
      val selPuarPage = (puarPager.getPageable().getCurrentPage() + 1).toInt

      var selParentNo = 0
      if (pageSize >= parentList.size) {
        selParentNo = puarPager.getPageable().getCurrentPage().intValue()
      } else {
        selParentNo = ((selPuarPage * pageSize) - pageSize)
      }
      if (selParentNo < 0) selParentNo = 0

      /* To show the first parent record of that page, and its Childs as selected onces.*/
      setSelectedParentObject(parentList.get(selParentNo))
      chaildList.clear()
      chaildList.appendAll(selectedParent.cutOffTimes)

      /* Clear the lists */
      delMap.clear()

      if (!isForSave) {
        parent.showInfo("reloadPUARParamsSuccess", target)
        parent.btnPanel.setBtnEnabled(false, target)
      }
    } catch {
      case e: Exception => {
        log.error("Re-sync PUAR params failed, reason:" ,e)
        parent.showErrorMsg(parent.getKeyVal("reloadPUARParamsFailed") + ":" + e.getMessage(), target)
      }
    } //end of try
  } //end of resetPUAR

  /** Set initial component status */
  if (isAdmin) setEnableComponents(true)
  else setEnableComponents(false)

  /**
   * Enable/Disable the components of steeringParamTabPanel components based on
   * edit check box selection
   */
  def setEnableComponents(isEnable: Boolean): Unit = {
    addPuar setEnabled isEnable
    addCutofftime setEnabled isEnable
  } //end of setEnableComponents

  /**
   * To get the test data, list of PuarchaseAreaEntity
   */
  def getEntityData(): Unit = {
    try {
      /* Clear the existing list, and load*/
      parentList.clear()

      val liParent = puarGlue.loadAllPuar(null)
      var liExistingPuar: ListBuffer[Int] = new ListBuffer()
      liParent.foreach(ele => liExistingPuar.append(ele.puar))

      /* Append the newly fetched record list */
      parentList.appendAll(liParent)

      /* Remove it later
      printValues*/
    } catch {
      case e: Throwable => log.error("Getting entity data of PUAR is failed:" ,e)
    }
  } //end of getEntityData	

  /**
   * To print the values, this is only for testing...
   * remove it later.
   */
  def printValues = {
    log.debug(" To be saved values" + parentList)
    for (ele <- parentList) {
      log.debug("Parnet PUAR:" + ele.puar + "  Status:" + ele.getChangeType)
      val tchaildList = ele.cutOffTimes
      for (chEle <- tchaildList) {
        log.debug("         Chaild SL" + chEle.sl + "  Status:" + chEle.getChangeType)
      } //end of inner for.
    } //end of for.
    log.debug(" To be deleted values" + delMap)
  } //end of printValues	  

  /**
   * To get the exception related user message.
   */
  def getUserMessage(e: Exception): String = {
    var usrMsg = ""
    var expMsg = e.toString()
    if (expMsg.contains("HAZ_UK01")) {
      usrMsg = parent.getKeyVal("puarIsAleadyExists")
    } else if (expMsg.contains("HAV_UK01")) {
      usrMsg = parent.getKeyVal("puarCTSameStore")
    } else if (expMsg.contains("HBCHAZ01")) {
      usrMsg = parent.getKeyVal("canNotDeletePuar")
    }

    usrMsg
  } //end of matchName

  /**
   * To create a new puar, after giving the new puar.
   */
  def createNewPuar(target: AjaxRequestTarget): Boolean = {
    var isCreated = false; var isPuarEntyCreated = true
    try {
      var newPuarEntity: PuarchaseAreaEntity = null
      try {
        newPuarEntity = PuarchaseAreaEntity(null, newPuar, newBubpToCB, newSpToMD, newNfpValidForDC,
          newExcluDCStore, newOrderSchema, newStockOrderPerlTime, newCopyPeriodSupplier, newQuantityValues, newHoldMDLSExp, newMail, newConsiderOnlyGre, newMdlsPrice, newEmailCheck, newFaxCheck, newPdfCheck, newEmailDrop, newFaxDrop, newPdfDrop)
        newPuarEntity.isSelect_=(newIsSelect)
        newPuarEntity.considerType4Display_=(newConsiderType4Display)
        newPuarEntity.setDistributionKey_=(newDistributionKey)
          newPuarEntity.articleExchangeSearchTyp_=(newArtExchangeSearchTyp)
          newPuarEntity.autoArticleExchangeSearchType_=(newAutoArtExchangeSearchTyp)
          newPuarEntity.mandAsstCode4Store_=(newMandAsstCode4Store)
          
      } catch {
        case e: Throwable => {
          /* Demand 112776 copy Supplier period -ass */
          log.error("The fields StockOrderPerlTime[Number(3)], CopyPeriodSupplier[1 to 90] and QuantityValues[0, 1, 2] are mandatory(take only numbers of that length)", e)
          isPuarEntyCreated = false
        }
      }

      if (isPuarEntyCreated && newPuarEntity != null) {
        newPuarEntity.setChangeType(StateChangeType.ADD)
        parentList prepend newPuarEntity
        target.add(mainwmc)

        /* Show the first page, as the record is added in first page.*/
        puarPager.getPageable().setCurrentPage(0)

        /* Set the newly created puar as selected one */
        setSelectedParentObject(newPuarEntity)
        /* To populate the child records, of a newly created PUAR */
        populateChildRecords(target, new ListBuffer[PuarCutOffTimeEntity]())

        /* Rest the values for model dialog */
        resetCreateNewPuarValues()
        isCreated = true
        parent.buttonPanel.setBtnEnabled(true, target)
      } //end of null check
    } catch {
      case e: Exception => {
        log.error("create New PUAR failed, reason:", e)
        var userMsg = getUserMessage(e)
        if (userMsg.trim().equals("")) {
          parent.showErrorMsg(parent.getKeyVal("newPuarSaveFailed") + ":" + e.getMessage(), target)
        } else {
          parent.showErrorMsg(parent.getKeyVal("newPuarSaveFailed") + ":" + userMsg, target)
        }
      }
    }

    isCreated
  } //end of createNewPuar

  /**
   * To create a new cutoff time, after giving the input values.
   */
  def createNewCutoffTime(target: AjaxRequestTarget): Boolean = {
    var isCreated = false; var isCutoffTimeCreated = true
    try {
      /* New cutoff time entity, to be added to the existing list, with the selected values */
      var newCTEntity: PuarCutOffTimeEntity = null
      try {
        var selectedStore: Option[Any] = None
        if (newStore != null && !(newStore.trim().equals(""))) { 
          selectedStore = Some(newStore.trim().toInt) 
          //reset the order times at store level
          newOrderTime1 = ""
          newOrderTime2 = ""
          
        }
        if(newOrderTime1==null) newOrderTime1=""
        if(newOrderTime2==null) newOrderTime2=""
        if(newstockdeallocation1==null) newstockdeallocation1=""
        if(newstockdeallocation2==null) newstockdeallocation2=""
        if(newport1==null) newport1=""
        if(newport2==null) newport2=""
       if (newCTime1 == null || newCTime1.trim().equals("")){
        parent.showErrorMsg( parent.getKeyVal("cutOffTime1mandatory"),target)
        isCutoffTimeCreated=false
         
       }
        if (newCTime2 == null || newCTime2.trim().equals("")) {
          newCTEntity = PuarCutOffTimeEntity(None, newSl, selectedStore, newCTime1, None, Some(newOrderTime1.trim), Some(newOrderTime2.trim), selectStore,Some(newstockdeallocation1.trim), Some(newstockdeallocation2.trim),Some(newport1.trim),Some(newport2.trim)) 
        } else newCTEntity = PuarCutOffTimeEntity(None, newSl, selectedStore, newCTime1, Some(newCTime2.trim), Some(newOrderTime1.trim), Some(newOrderTime2.trim), selectStore,Some(newstockdeallocation1.trim), Some(newstockdeallocation2.trim),Some(newport1.trim),Some(newport2.trim))
      } catch {
        case e: Throwable => {
          log.error("" ,e)
          parent.showErrorMsg(e.getMessage(), target)
          isCutoffTimeCreated = false
        }
      }

      isCutoffTimeCreated match {
        case true => {
          /* To check for additional validation, if any */
	      var sbIsValCT = new StringBuffer()
	      try {
	        sbIsValCT = validate.isValidCutofftime(newCTEntity)
	        if (sbIsValCT.length > 0) {
	          /* Show it in feedback panel */
	          parent.showErrorMsg(sbIsValCT.toString(), target)
	        } else {
	          log.debug("User given CT Entity:" + newCTEntity)
	
		      newCTEntity.setChangeType(StateChangeType.ADD)
		      //mark the SL line as updated in order to re-validate it at save time
		      for (cutOffEle <- (selectedParent.cutOffTimes.filter(_.store == None))) {
		        cutOffEle.setChangeType(StateChangeType.UPDATE)
		      }
		      selectedParent.cutOffTimes prepend newCTEntity
		      populateChildRecords(target, selectedParent.cutOffTimes)
		
		      /* Rest the values for model dialog */
		      resetCreateNewCutoffTimeValues()
		      isCreated = true
		      parent.buttonPanel.setBtnEnabled(true, target)
	        }
	      } catch {
	        case e: Throwable => {
	          log.error("Create new Cutoff time validation is failed dueto the following reason:" ,e)
	          parent.showErrorMsg(e.getMessage(), target)
	        }
	      }
        }//end of 
        case false => /* Nothing to do */
           
      }
    } catch {
      case e: Exception => {
        var userMsg = getUserMessage(e)
        if (userMsg.trim().equals("")) {
          parent.showErrorMsg(parent.getKeyVal("newCutofftimeSaveFailed") + ":" + e.getMessage(), target)
        } else {
          parent.showErrorMsg(parent.getKeyVal("newCutofftimeSaveFailed") + ":" + userMsg, target)
        }
      }
    }

    isCreated
  } //end of createNewPuar 

  /** To get the deep copy of a given object */
  def deepCopy[A](a: A)(implicit m: reflect.Manifest[A]): A = util.Marshal.load[A](util.Marshal.dump(a))

  /**
   * To reset the values after creating the new puar
   */
  def resetCreateNewPuarValues(): Unit = {
    newPuar = 1
    newBubpToCB = false
    newSpToMD = false
    newNfpValidForDC = false
    newExcluDCStore = false
    newOrderSchema = true
    newStockOrderPerlTime = 1
    newCopyPeriodSupplier = 1
    newQuantityValues = 1
    newHoldMDLSExp = false
    newDistributionKey= false
    newConsiderOnlyGre=false
    newConsiderType4Display=false
    newMdlsPrice=false
    newEmailCheck = false
    newFaxCheck= false
    newPdfCheck = false
    newEmailDrop= false
    newFaxDrop = false
    newPdfDrop = false
    newIsSelect=RootAppConstants.BUBP
    newArtExchangeSearchTyp =RootAppConstants.DESC
    newAutoArtExchangeSearchTyp=RootAppConstants.NO
    newMandAsstCode4Store=""
  } //end of resetCreateNewPuarValues

  /**
   * To reset the values after creating the new cutofftime
   */
  def resetCreateNewCutoffTimeValues(): Unit = {
    newSl = -1
    newStore = ""
    newCTime1 = ""
    newCTime2 = ""
    newOrderTime1 = ""
    newOrderTime2 = ""
    newstockdeallocation1 = ""
    newstockdeallocation2 = ""
    newport1=""
    newport2=""
    selectStore = false
  } //end of resetCreateNewPuarValues

  /**
   * To get the initial list of puars, which will be shown in combo field
   * in model dialog for creation of new puar
   */
  def getInitialPuars(): ListBuffer[Int] = {
    var liResult = new ListBuffer[Int]()
    try {
      var liExistingPuars = new ListBuffer[Int]()
      parentList.foreach(ele => liExistingPuars.append(ele.puar))
      liResult.appendAll(parent.puarInitList)

      /* Remove already used puars from the list of all puars.*/
      liResult.--=(liExistingPuars)
    } catch {
      case e: Exception => log.debug("getInitialPuars is faild:" ,e)
    } //end of try

    liResult
  } //end of getInitialPuars

  /**
   * To get the initial list of puars, which will be shown in combo field
   * in model dialog for creation of new puar
   */
  def getInitialSLs(): ListBuffer[Int] = {
    parent.slInitList
  } //end of getInitialPuars

  /**
   * To get the initial list of puars, which will be shown in combo field
   * in model dialog for creation of new puar
   */
  def getInitialStores(): ListBuffer[Int] = {
    var liResult = new ListBuffer[Int]()

    try {
      liResult.appendAll(parent.storeInitList.sorted)
      var liExistingStores = new ListBuffer[Int]()
      if (selectedParent != null) {
        selectedParent.cutOffTimes.foreach(ele => liExistingStores.append(ele.store.asInstanceOf[Option[Int]].getOrElse(0)))
      }
      /* Remove already used stores for a selected puar stores */
      liResult.--=(liExistingStores)
    } catch {
      case e: Exception => log.error("getInitialPuars is faild:" ,e)
    } //end of try

    liResult
  } //end of getInitialPuars

  /**
   * To know whether the empty store exists, in the current list of
   *  cutoff times of a selected parent
   */
  def isEmptyStoreExists(): Boolean = {
    var result = false
    try {
      var liExistingStores = new ListBuffer[Int]()
      if (selectedParent != null) {
        selectedParent.cutOffTimes.foreach(ele => {
          if (ele.store.asInstanceOf[Option[Int]] == None) result = true
        })
      }
    } catch {
      case e: Exception => log.error("isEmptyStoreExists check is faild:" ,e)
    } //end of try

    result
  } //end of isEmptyStoreExists

  /**
   * To initialize the child list, while loading the screen.
   */
  def doInitialize = {
    if (parentList.size > 0) {
      chaildList.appendAll(parentList.head.cutOffTimes)
      selectedParent = parentList.head
    }
  }

  /**
   * Note:- Currently the method is not in use.
   *
   * After adding the new PUAR record, it will be added as first record and will be set as
   * selected record if user is in first page.
   */
  def doFirstRecordSelection() = {
    /* Based on the navigation selected, need to capture the selected parent to show the chailds.
		 * When user navigates the page, the header record of that page chailds will be shown.*/
    val selPuarPage = (puarPager.getPageable().getCurrentPage() + 1).toInt

    if (selPuarPage == 1) {
      currPuarPage = selPuarPage
      var selParentNo = 0

      if (pageSize >= parentList.size) {
        selParentNo = puarPager.getPageable().getCurrentPage().intValue()
      } else {
        selParentNo = ((selPuarPage * pageSize) - pageSize)
      }
      if (selParentNo < 0) selParentNo = 0

      /* To show the first parent record, and its Childs as selected onces.*/
      setSelectedParentObject(parentList.get(selParentNo))
      chaildList.clear()
      chaildList.appendAll(selectedParent.cutOffTimes)
    } //end of page check.
  } //end of doFirstRecordSelection

  /**
   * To decide whether the entity is changed by user or not.
   */
  def isChanged(liPuar: ListBuffer[PuarchaseAreaEntity], delMap: HashMap[Int, ListBuffer[Int]]): Boolean = {
    var result = false
    (delMap.size > 0) match {
      case true  => result = true /* Check for deletions first */
      case false => {
        for (ele <- liPuar) {
          val changeType = ele.getChangeType

          /* do sync parent/puar entity */
          changeType match {
            case StateChangeType.DELETE => result = true
            case StateChangeType.UPDATE => result = true
            case StateChangeType.ADD    => result = true
            case _ => /* Nothing to do */
          } //end of match case

          /* Check for child */
          if (ele.isChaildUpdated()) result = true
          if (ele.isChaildAdded())   result = true
        } //end of loop
      }
    }

    result
  } //end of isChanged.

  /* Start Form processing via Ajax ... . 
  * be sure that all FormComponents are already added to the form!!!*/
  AjaxFormValidatingBehavior.addToAllFormComponents(purAreaForm, "onblur");
}//end of class.