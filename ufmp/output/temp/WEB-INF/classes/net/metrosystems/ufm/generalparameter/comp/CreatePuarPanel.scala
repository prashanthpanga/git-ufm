package net.metrosystems.ufm.generalparameter.comp

import scala.annotation.serializable
import scala.collection.JavaConversions.bufferAsJavaList
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.ajax.form.AjaxFormValidatingBehavior
import org.apache.wicket.ajax.markup.html.form.AjaxSubmitLink
import org.apache.wicket.extensions.ajax.markup.html.modal.ModalWindow
import org.apache.wicket.markup.html.form.{DropDownChoice, Form}
import org.apache.wicket.validation.validator.RangeValidator
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.component.MSModalWindow
import net.metrosystems.base.web.component.checkbox.MSCheckBox
import net.metrosystems.base.web.component.link.MSSubmitLink
import net.metrosystems.base.web.component.panel.MSFilterPanel
import net.metrosystems.base.web.component.textfield.MSRichGenTextField
import net.metrosystems.base.web.model.VarModel
import net.metrosystems.base.web.component.link.MSAjaxLink
import net.metrosystems.base.web.component.link.MSAjaxSubmitLink
import net.metrosystems.base.web.component.radio.MSAjaxRadioButton
import net.metrosystems.base.web.component.radio.MSAjaxRadioGroup
import org.apache.wicket.ajax.AjaxEventBehavior
import net.metrosystems.base.web.RootAppConstants
/**
 * This panel is shown to create a new puar in GeneralParameters
 * User will give his input and on clicking OK, it will create a new puar
 */
class CreatePuarPanel(id: String, window: MSModalWindow, parent:PurchaseAreaTabPanel) extends MSFilterPanel(id, window) {

  val form = new Form("AddPUARForm")
  add(form)
 
  val initialPuars = parent.getInitialPuars  
  setInitialValues
   
  var puar = new DropDownChoice("INITPUARVALS", VarModel(parent.newPuar, parent.newPuar_=), initialPuars)
	puar.setOutputMarkupId(true)
	form.add(puar)
  
  var bubpToCB = MSCheckBox("bubpToCB", VarModel(parent.newBubpToCB, parent.newBubpToCB_=))
  var spToMD = MSCheckBox("spToMD", VarModel(parent.newSpToMD, parent.newSpToMD_=))
  var nfpValidPerDC = MSCheckBox("nfpValidPerDC", VarModel(parent.newNfpValidForDC, parent.newNfpValidForDC_=))
  var exDCOrStore = MSCheckBox("exclusiveDCOrStore", VarModel(parent.newExcluDCStore, parent.newExcluDCStore_=))
  var orderSchema = MSCheckBox("orderSchema", VarModel(parent.newOrderSchema, parent.newOrderSchema_=))
  
  //var stOrderPerlTime = MSRichGenTextField("stockOrderPerlTime", VarModel(parent.newStockOrderPerlTime, parent.newStockOrderPerlTime_=), classOf[Int])
  
  var copyPerSuppAss = MSRichGenTextField("copyPeriodSuppAss", VarModel(parent.newCopyPeriodSupplier, parent.newCopyPeriodSupplier_=), classOf[Int])
  var quantityVals = MSRichGenTextField("quantityValues", VarModel(parent.newQuantityValues, parent.newQuantityValues_=), classOf[Int])
  var holdMdlsExp = MSCheckBox("holdMDLSExp", VarModel(parent.newHoldMDLSExp, parent.newHoldMDLSExp_=))
  var distKey = MSCheckBox("distributionKey", VarModel(parent.newDistributionKey, parent.newDistributionKey_=))
  var ConsiderOnlyGre = MSCheckBox("ConsiderOnlyGre", VarModel(parent.newConsiderOnlyGre, parent.newConsiderOnlyGre_=))
  var ConsiderType4Display = MSCheckBox("ConsiderType4Display", VarModel(parent.newConsiderType4Display, parent.newConsiderType4Display_=))
  var mdlsPrice = MSCheckBox("mdlsPrice", VarModel(parent.newMdlsPrice, parent.newMdlsPrice_=))
  var EmailCheck = MSCheckBox("emailCheck", VarModel(parent.newEmailCheck, parent.newEmailCheck_=))
  var FaxCheck = MSCheckBox("faxCheck", VarModel(parent.newFaxCheck, parent.newFaxCheck_=))
  var PdfCheck = MSCheckBox("pdfCheck", VarModel(parent.newPdfCheck, parent.newPdfCheck_=))
  var EmailDrop = MSCheckBox("emailDrop", VarModel(parent.newEmailDrop, parent.newEmailDrop_=))
  var FaxDrop = MSCheckBox("faxDrop", VarModel(parent.newFaxDrop, parent.newFaxDrop_=))
  var PdfDrop = MSCheckBox("pdfDrop", VarModel(parent.newPdfDrop, parent.newPdfDrop_=))
  
   val artikelExchangeSearchTypRadioBtnGroup = MSAjaxRadioGroup("artikelexchangegroup", VarModel(parent.newArtExchangeSearchTyp, parent.newArtExchangeSearchTyp_=), { (target: AjaxRequestTarget) => {} }, form)
  artikelExchangeSearchTypRadioBtnGroup.setRenderBodyOnly(false)
  artikelExchangeSearchTypRadioBtnGroup.setOutputMarkupId(true)

  val descRadioBtn = MSAjaxRadioButton("desc", VarModel(RootAppConstants.DESC), { (target: AjaxRequestTarget) => {} }, artikelExchangeSearchTypRadioBtnGroup)
  descRadioBtn.setOutputMarkupId(true)
  descRadioBtn.setOutputMarkupPlaceholderTag(true)

  val sgRadioBtn = MSAjaxRadioButton("sg", VarModel(RootAppConstants.SG), { (target: AjaxRequestTarget) => {} }, artikelExchangeSearchTypRadioBtnGroup)
  sgRadioBtn.setOutputMarkupId(true)
  sgRadioBtn.setOutputMarkupPlaceholderTag(true)

  val artNoRadioBtn = MSAjaxRadioButton("artno", VarModel(RootAppConstants.ART_NO), { (target: AjaxRequestTarget) => {} }, artikelExchangeSearchTypRadioBtnGroup)
  artNoRadioBtn.setOutputMarkupId(true)
  artNoRadioBtn.setOutputMarkupPlaceholderTag(true)

  val noRadioBtn = MSAjaxRadioButton("no", VarModel(RootAppConstants.NO), { (target: AjaxRequestTarget) => {} }, artikelExchangeSearchTypRadioBtnGroup)
  noRadioBtn.setOutputMarkupId(true)
  noRadioBtn.setOutputMarkupPlaceholderTag(true)

  descRadioBtn.add(new AjaxEventBehavior("onchange") {
    def onEvent(target: AjaxRequestTarget): Unit = {
      parent.newArtExchangeSearchTyp_=(RootAppConstants.DESC)
      target.add(form)
    }
  })

  sgRadioBtn.add(new AjaxEventBehavior("onchange") {
    def onEvent(target: AjaxRequestTarget): Unit = {
      parent.newArtExchangeSearchTyp_=(RootAppConstants.SG)
      target.add(form)
    }
  })

  artNoRadioBtn.add(new AjaxEventBehavior("onchange") {
    def onEvent(target: AjaxRequestTarget): Unit = {
      parent.newArtExchangeSearchTyp_=(RootAppConstants.ART_NO)
      target.add(form)
    }
  })

  noRadioBtn.add(new AjaxEventBehavior("onchange") {
    def onEvent(target: AjaxRequestTarget): Unit = {
      parent.newArtExchangeSearchTyp_=(RootAppConstants.NO)
      target.add(form)
    }
  })

  
  val autoArtikelExchangeSearchTypRadioBtnGroup = MSAjaxRadioGroup("autoArtikelexchangegroup", VarModel(parent.newAutoArtExchangeSearchTyp, parent.newAutoArtExchangeSearchTyp_=), { (target: AjaxRequestTarget) => {} }, form)
  autoArtikelExchangeSearchTypRadioBtnGroup.setRenderBodyOnly(false)
  autoArtikelExchangeSearchTypRadioBtnGroup.setOutputMarkupId(true)
  
  val autoSGRadioBtn = MSAjaxRadioButton("autosg", VarModel(RootAppConstants.SG), { (target: AjaxRequestTarget) => {} }, autoArtikelExchangeSearchTypRadioBtnGroup)
  autoSGRadioBtn.setOutputMarkupId(true)
  autoSGRadioBtn.setOutputMarkupPlaceholderTag(true)

  val autoArtNoRadioBtn = MSAjaxRadioButton("autoartno", VarModel(RootAppConstants.ART_NO), { (target: AjaxRequestTarget) => {} }, autoArtikelExchangeSearchTypRadioBtnGroup)
  autoArtNoRadioBtn.setOutputMarkupId(true)
  autoArtNoRadioBtn.setOutputMarkupPlaceholderTag(true)

  val autoNORadioBtn = MSAjaxRadioButton("autono", VarModel(RootAppConstants.NO), { (target: AjaxRequestTarget) => {} }, autoArtikelExchangeSearchTypRadioBtnGroup)
  autoNORadioBtn.setOutputMarkupId(true)
  autoNORadioBtn.setOutputMarkupPlaceholderTag(true)
  
  autoSGRadioBtn.add(new AjaxEventBehavior("onchange") {
    def onEvent(target: AjaxRequestTarget): Unit = {
      parent.newAutoArtExchangeSearchTyp_=(RootAppConstants.SG)
      target.add(form)
    }
  })

  autoArtNoRadioBtn.add(new AjaxEventBehavior("onchange") {
    def onEvent(target: AjaxRequestTarget): Unit = {
      parent.newAutoArtExchangeSearchTyp_=(RootAppConstants.ART_NO)
      target.add(form)
    }
  })

  autoNORadioBtn.add(new AjaxEventBehavior("onchange") {
    def onEvent(target: AjaxRequestTarget): Unit = {
      parent.newAutoArtExchangeSearchTyp_=(RootAppConstants.NO)
      target.add(form)
    }
  })

 
  
  val customBuyingPriceRadioBtnGroup = MSAjaxRadioGroup("pricegroup", VarModel(parent.newIsSelect, parent.newIsSelect_=), { (target: AjaxRequestTarget) => {} }, form)
      
        val bubpRadioBtn = MSAjaxRadioButton("bubp", VarModel("BUBP"),  { (target: AjaxRequestTarget) => {} }, customBuyingPriceRadioBtnGroup)
          bubpRadioBtn.setOutputMarkupId(true)
           bubpRadioBtn.setOutputMarkupPlaceholderTag(true)
        val nbpRadioBtn = MSAjaxRadioButton("nbp", VarModel("NBP"),  { (target: AjaxRequestTarget) => {} }, customBuyingPriceRadioBtnGroup)
         nbpRadioBtn.setOutputMarkupId(true)
            nbpRadioBtn.setOutputMarkupPlaceholderTag(true)
        val nnbpRadioBtn = MSAjaxRadioButton("nnbp", VarModel("NNBP"),  { (target: AjaxRequestTarget) => {} }, customBuyingPriceRadioBtnGroup)
         nnbpRadioBtn.setOutputMarkupId(true)
         nnbpRadioBtn.setOutputMarkupPlaceholderTag(true)
      
         
         bubpRadioBtn.add(new AjaxEventBehavior("onchange") {
          def onEvent(target: AjaxRequestTarget): Unit = {
            parent.newIsSelect_=("BUBP")
             
            target.add(form)
          }
        })
        
      
       

        nbpRadioBtn.add(new AjaxEventBehavior("onchange") {
          def onEvent(target: AjaxRequestTarget): Unit = {
            parent.newIsSelect_=("NBP")
            
            target.add(form)
          }
        })
        
       

        nnbpRadioBtn.add(new AjaxEventBehavior("onchange") {
          def onEvent(target: AjaxRequestTarget): Unit = {
            parent.newIsSelect_=("NNBP")
             
            target.add(form)
          }
        })
          customBuyingPriceRadioBtnGroup.setRenderBodyOnly(false)
        customBuyingPriceRadioBtnGroup.setOutputMarkupId(true)
     

 
  
  form.add(bubpToCB)
  form.add(spToMD)
  form.add(nfpValidPerDC)
  form.add(exDCOrStore)
  form.add(orderSchema)
  
  form.add(copyPerSuppAss)
  form.add(quantityVals)
  form.add(holdMdlsExp) 
  form.add(distKey)
  form.add(ConsiderOnlyGre)
  form.add(ConsiderType4Display)
  form.add(mdlsPrice)
  form.add(EmailCheck)
  form.add(FaxCheck)
  form.add(PdfCheck)
  form.add(EmailDrop)
  form.add(FaxDrop)
  form.add(PdfDrop)
  
  /* To set the focus while opening the dialog */
  f7FocusComp = puar
  
  /* Set initial status */
  //puar.setEnabled(false)
  orderSchema.setEnabled(false)
  
  /* Commented as part of 12.2.000, as the parameter is no more used for Stock Order */
  //stOrderPerlTime.setVisible(false)
  
  copyPerSuppAss.setRequired(true)
  quantityVals.setRequired(true)  
  
  
  //stOrderPerlTime.add(new RangeValidator[Integer](-999, 999));
  
  /* Demand 112776 copy Supplier period -ass */
  copyPerSuppAss.add(new RangeValidator[Integer](1, 90));
  quantityVals.add(new RangeValidator[Integer](0, 2));
  

  /* If we use MSSubmitLink, the form is not submitting properly, so replaced with
	 * AjaxSubmitLink */
  var okSubmitLink = new MSSubmitLink("a", null) {
    override def onSubmit() { /* Nothing to do*/ }
  }

  /**
   * To respond OK button
   */
  var okButton = MSAjaxSubmitLink("ok", form,
    (target:AjaxRequestTarget, form: Form[_]) => {
    	onExecute(target) 
    },
    (target: AjaxRequestTarget, form: Form[_]) => {})
  form.add(okButton)

  def onExecute = (target: AjaxRequestTarget) =>  {
    try {
      if(parent.createNewPuar(target)) {
      	target.add(getPage())
      	window.close(target)
      }
    } catch {
      case e: Throwable => ("",e)
    }
  }
  
  /**
   * To respond cancel button
   */
  MSAjaxLink("cancel",
    (target: AjaxRequestTarget)=> { onAbort(target) },
    (target: AjaxRequestTarget)=> { onAbort(target) },
    form )

  def onAbort = (target:AjaxRequestTarget) => {
	  log.trace("...called onAbort")
	  target.add(getPage())
	  window.close(target)
  }
  
  window.setCloseButtonCallback(new ModalWindow.CloseButtonCallback() {
    def onCloseButtonClicked(target: AjaxRequestTarget) = {      
      target.add(getPage())
      true
    }
  })
  
  /**
   * To set the initial values, if any while showing the dialog.
   */
  def setInitialValues(): Unit = {
  	if(initialPuars != null && initialPuars.size > 0) parent.newPuar = initialPuars(0)
  }
  
  /* Start Form processing via Ajax ... . 
  * be sure that all FormComponents are already added to the form!!!*/
  AjaxFormValidatingBehavior.addToAllFormComponents(form, "onblur");
}