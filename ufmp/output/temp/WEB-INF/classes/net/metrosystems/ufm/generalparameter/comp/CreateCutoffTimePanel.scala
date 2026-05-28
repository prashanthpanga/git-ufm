package net.metrosystems.ufm.generalparameter.comp

import scala.annotation.serializable
import scala.collection.JavaConversions.bufferAsJavaList
import scala.collection.mutable.ListBuffer
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.ajax.form.AjaxFormValidatingBehavior
import org.apache.wicket.ajax.markup.html.form.AjaxSubmitLink
import org.apache.wicket.extensions.ajax.markup.html.modal.ModalWindow
import org.apache.wicket.markup.html.form.{DropDownChoice, Form}
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.component.MSModalWindow
import net.metrosystems.base.web.component.link.MSSubmitLink
import net.metrosystems.base.web.component.panel.MSFilterPanel
import net.metrosystems.base.web.component.textfield.MSRichGenTextField
import net.metrosystems.base.web.component.util.MSCompSettings
import net.metrosystems.base.web.model.VarModel
import net.metrosystems.base.web.component.link.MSAjaxLink
import net.metrosystems.base.web.component.link.MSAjaxSubmitLink
import net.metrosystems.base.web.component.checkbox.MSAjaxCheckBox
import net.metrosystems.base.web.component.checkbox.MSCheckBox
import net.metrosystems.base.web.component.wmc.MSWebMarkupContainer

/**
 * This panel is to create a new cutoff time
 * User will give his input and on clicking a new cuttoff time will be added
 */
class CreateCutoffTimePanel(id: String, window: MSModalWindow,
  parent: PurchaseAreaTabPanel) extends MSFilterPanel(id, window) {
  val form = new Form("AddCutoffTimeForm")
  add(form)
    
  val initialSLs = parent.getInitialSLs
  val initialStores = getInitialStores
  setInitialValues
  
  var salesLine = new DropDownChoice("INITSLVALS", VarModel(parent.newSl, parent.newSl_=), initialSLs)
	salesLine.setOutputMarkupId(true)
	form.add(salesLine)
	
	var store = new DropDownChoice("INITSTOREVALS", VarModel(parent.newStore, parent.newStore_=), initialStores)
	store.setOutputMarkupId(true)
	form.add(store)
  
  var cutOffTime1 = MSRichGenTextField("cutOffTime1", VarModel(parent.newCTime1, parent.newCTime1_=), classOf[String])
  var cutOffTime2 = MSRichGenTextField("cutOffTime2", VarModel(parent.newCTime2, parent.newCTime2_=), classOf[String])
  
  val orderTimeWmc = MSWebMarkupContainer("orderTimeWmc") (MSCompSettings(()=>parent.newStore == ""))
  var ot1Model = VarModel(parent.newOrderTime1, parent.newOrderTime1_=)
  val ord1 = MSRichGenTextField("OrderTime1", ot1Model)(MSCompSettings(()=>true, ()=>true))
  orderTimeWmc.add(ord1)

  var ot2Model = VarModel(parent.newOrderTime2, parent.newOrderTime2_=)
  val ord2 = MSRichGenTextField("OrderTime2", ot2Model)(MSCompSettings(()=>true, ()=>true))
  orderTimeWmc.add(ord2)
  
  
  form.add(orderTimeWmc)


  var enableStoreModel = MSCheckBox("selectStore", VarModel(parent.selectStore, parent.selectStore_=),
	form)(MSCompSettings(()=>parent.newStore != None, ()=>true))

  val stockdellWmc = MSWebMarkupContainer("stockdellWmc") (MSCompSettings(()=>parent.newStore == ""))
  var sdaModel1 = VarModel(parent.newstockdeallocation1, parent.newstockdeallocation1_=)
  val sda1 = MSRichGenTextField("stockdeallocation1Link", sdaModel1)(MSCompSettings(()=>true, ()=>true))
  stockdellWmc.add(sda1)
  
  var sdaModel2 = VarModel(parent.newstockdeallocation2, parent.newstockdeallocation2_=)
  val sda2 = MSRichGenTextField("stockdeallocation2Link", sdaModel2)(MSCompSettings(()=>true, ()=>true))
  stockdellWmc.add(sda2)
  
  form.add(stockdellWmc)
  
  form.add(cutOffTime1)
  form.add(cutOffTime2)
  
  /* Set initial status */
 // cutOffTime1.setRequired(true)
  
  /* To set the focus while opening the dialog */
  f7FocusComp = salesLine
  
//  /**
//   * To create the TextField which takes Strings
//   */
//  def getTextField[T](id: String, model: IModel[T], classtype: Class[T]): MSRichGenTextField[T] = {
//    var tf = MSRichGenTextField(id, model, classtype)
//    tf.setOutputMarkupId(true)
//    form.add(tf)
//    tf
//  } //end of MSRichGenTextField 

  /* If we use MSSubmitLink, the form is not submitting properly, so replaced with
	 * AjaxSubmitLink */
  var okSubmitLink = new MSSubmitLink("a", null) {
    override def onSubmit() { /* Nothing to do */ }
  }

  /**
   * To respond OK button
   */
  var okButton = MSAjaxSubmitLink("ok", form,
    (target: AjaxRequestTarget, form: Form[_]) => { 
    	onExecute(target) 
    },
    (target: AjaxRequestTarget, form: Form[_]) => {})
  form.add(okButton)
  
  def onExecute = (target: AjaxRequestTarget) => {
    try {
    	if(parent.createNewCutoffTime(target)) {
    		/* To avoid puar selection issue, this has commented */
    		//target.add(getPage())
       
    		window.close(target)    		
    	}
    } catch {
      case e: Throwable => ("",e)
    }
  }

  /**
   * To respond cancel button
   */
//#W6S  
//  form.add(new MSAjaxLink("cancel") {
//    def onClick(target: AjaxRequestTarget) { onAbort(target) }
//    def onError(target: AjaxRequestTarget) { onAbort(target) }
//  })
  MSAjaxLink("cancel",
    (target: AjaxRequestTarget)=> { onAbort(target) },
    (target: AjaxRequestTarget)=> { onAbort(target) },
    form )  
//#W6E

  def onAbort = (target:AjaxRequestTarget) => {
	  log.trace("...called onAbort")
     target.add(parent.feedbackmsg)
	  /* To avoid puar selection issue, this has commented */
	  //target.add(getPage())
	  window.close(target)
  }

  window.setCloseButtonCallback(new ModalWindow.CloseButtonCallback() {
    def onCloseButtonClicked(target: AjaxRequestTarget) = {
    	/* To avoid puar selection issue, this has commented */
    	//target.add(getPage())      
      true
    }
  })
    
  /**
   * To get the initial list of puars, which will be shown in combo field
   * in model dialog for creation of new puar
   */
  def getInitialStores(): ListBuffer[String] = {
    var liResult = new ListBuffer[String]()
    try {     
     var liStore = parent.getInitialStores()
     liResult = liStore.map(_ + "")  	    
    } catch {
      case e: Exception => log.debug("getInitialPuars is faild:" ,e)
    }//end of try

    /* Add an empty store, if empty store is not already exists */    
    if(!parent.isEmptyStoreExists()) liResult.prepend("")
    
    liResult
  }//end of getInitialPuars
  
  /**
   * To set the initial values, if any while showing the dialog.
   */
  def setInitialValues(): Unit = {
  	if(initialSLs != null && initialSLs.size > 0) parent.newSl = initialSLs(0)
  	if(initialStores != null && initialStores.size > 0) parent.newStore = initialStores(0)
  }
  
 /*
  * Start Form processing via Ajax ... . 
  * be sure that all FormComponents are already added to the form!!! 
  */
  AjaxFormValidatingBehavior.addToAllFormComponents(form, "onblur");
}