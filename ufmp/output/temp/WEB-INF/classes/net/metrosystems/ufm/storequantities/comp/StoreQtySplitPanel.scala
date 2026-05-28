package net.metrosystems.ufm.storequantities.comp

import scala.annotation.serializable
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.ajax.form.{AjaxFormComponentUpdatingBehavior, AjaxFormValidatingBehavior}
import org.apache.wicket.ajax.markup.html.form.AjaxSubmitLink
import org.apache.wicket.extensions.ajax.markup.html.modal.ModalWindow
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.model.IModel
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.component.MSModalWindow
import net.metrosystems.base.web.component.label.MSLabel
import net.metrosystems.base.web.component.link.MSSubmitLink
import net.metrosystems.base.web.component.panel.MSFilterPanel
import net.metrosystems.base.web.component.textfield.MSRichGenTextField
import net.metrosystems.base.web.component.util.MSCompSettings
import net.metrosystems.base.web.model.VarModel
import net.metrosystems.ufm.storequantities.StoreQtyScreen
import net.metrosystems.ufm.storequantities.entity.StoreQtyArticleEntity
import net.metrosystems.base.web.component.link.MSAjaxLink
import net.metrosystems.base.util.StateChangeType
import net.metrosystems.base.web.component.link.MSAjaxSubmitLink

/**
 * This panel is to create new split quantities
 * 
 */
class StoreQtySplitPanel(window: MSModalWindow,id: String, mainPage : StoreQtyScreen, sqae: StoreQtyArticleEntity, split: Int) extends MSFilterPanel(id, window) {
  val form = new Form("SplitForm")
  add(form)
    
  val wmc = new WebMarkupContainer("wmc")
  wmc.setOutputMarkupId(true)
  form.add(wmc)
  
  /* Set the article title info*/
  val articleInfo = new MSLabel("articleInfo", VarModel(mainPage.getKeyVal("artInfoArticle")+sqae.artNr+" "+mainPage.getKeyVal("artInfoVar")+sqae.varNr))
  form.add(articleInfo)
  
  //var split1 = MSRichGenTextField("split1", if(split == 1) VarModel(sqae.splitEnty1.qty1, sqae.splitEnty1.qty1_=) else  VarModel(sqae.splitEnty2.qty1, sqae.splitEnty2.qty1_=))
  /*var split1 = textBox("split1", if(split == 1) sqae.splitEnty1.qty1 else sqae.splitEnty2.qty1,
		  									if(split == 1)sqae.splitEnty1.qty1_= else sqae.splitEnty2.qty1_=,
		  									classOf[Float]) 
  
  split1.setOutputMarkupId(true)
 // split1.add(new PatternValidator("[0-9,; ]+"))
  wmc.add(split1)
  f7FocusComp = split1		  									
  */	  									
  var vModelsp1 = VarModel(if(split == 1) sqae.splitEnty1.qty1 else sqae.splitEnty2.qty1, if(split == 1)sqae.splitEnty1.qty1_= else sqae.splitEnty2.qty1_=)
  var txtsp1 = createTextField("split1", vModelsp1,wmc,sqae)	

  
  //var split2 = MSRichGenTextField("split2", if(split == 1) VarModel(sqae.splitEnty1.qty2, sqae.splitEnty1.qty2_=)	else  VarModel(sqae.splitEnty2.qty2, sqae.splitEnty2.qty2_=))
 /* var split2 = textBox("split2", if(split == 1) sqae.splitEnty1.qty2 else sqae.splitEnty2.qty2,
		  									if(split == 1)sqae.splitEnty1.qty2_= else sqae.splitEnty2.qty2_=,
		  									classOf[Float]) 
  split2.setOutputMarkupId(true)
  //split2.add(new PatternValidator("[0-9,; ]+"))
  wmc.add(split2)
  */
  
  var vModelsp2 = VarModel(if(split == 1) sqae.splitEnty1.qty2 else sqae.splitEnty2.qty2, if(split == 1)sqae.splitEnty1.qty2_= else sqae.splitEnty2.qty2_=)
  var txtsp2 = createTextField("split2", vModelsp2,wmc,sqae)	

  
  //var split3 = MSRichGenTextField("split3", if(split == 1) VarModel(sqae.splitEnty1.qty3, sqae.splitEnty1.qty3_=) else  VarModel(sqae.splitEnty2.qty3, sqae.splitEnty2.qty3_=))
/*  var split3 = textBox("split3", if(split == 1) sqae.splitEnty1.qty3 else sqae.splitEnty2.qty3,
		  									if(split == 1)sqae.splitEnty1.qty3_= else sqae.splitEnty2.qty3_=,
		  									classOf[Float]) 
  split3.setOutputMarkupId(true)
  //split3.add(new PatternValidator("[0-9,; ]+"))
  wmc.add(split3)
  */
  
  var vModelsp3 = VarModel(if(split == 1) sqae.splitEnty1.qty3 else sqae.splitEnty2.qty3, if(split == 1)sqae.splitEnty1.qty3_= else sqae.splitEnty2.qty3_=)
  var txtsp3 = createTextField("split3", vModelsp3,wmc,sqae)	

  
 // var split4 = MSRichGenTextField("split4", if(split == 1) VarModel(sqae.splitEnty1.qty4, sqae.splitEnty1.qty4_=)
		  									//else  VarModel(sqae.splitEnty2.qty4, sqae.splitEnty2.qty4_=))
 /* var split4 = textBox("split4", if(split == 1) sqae.splitEnty1.qty4 else sqae.splitEnty2.qty4,
		  									if(split == 1)sqae.splitEnty1.qty4_= else sqae.splitEnty2.qty4_=,
		  									classOf[Float])
  split4.setOutputMarkupId(true)
  //split4.add(new PatternValidator("[0-9,; ]+"))
  wmc.add(split4)
 */ 
  
  var vModelsp4 = VarModel(if(split == 1) sqae.splitEnty1.qty4 else sqae.splitEnty2.qty4, if(split == 1)sqae.splitEnty1.qty4_= else sqae.splitEnty2.qty4_=)
  var txtsp4 = createTextField("split4", vModelsp4,wmc,sqae)	

  
  /** This method creates an ajax enabled input field */
  def textBox[T](markupid: String, getter: => T, setter: T => Unit, cls: java.lang.Class[T]): MSRichGenTextField[T] = {
    val textField = MSRichGenTextField(markupid, VarModel(getter, setter), cls);
    textField.add(new AjaxFormComponentUpdatingBehavior("onblur") {
      def onUpdate(target: AjaxRequestTarget) {
        //target.add(textField);

      } //end of onblur
    })

    textField.add(new AjaxFormComponentUpdatingBehavior("onchange") {
      def onUpdate(target: AjaxRequestTarget) {
        //target.add(textField);

      } //end of onUpdate
    })
    textField
  } //end of textBox  
  
  /** This method creates an ajax enabled input field */
  def createTextField[T](markupid: String, model: IModel[T], container: WebMarkupContainer,sqae: StoreQtyArticleEntity ): MSRichGenTextField[T] = {
    val textField = MSRichGenTextField(markupid, model,container){
    	val isEditable = isItAllowed(markupid: String, sqae: StoreQtyArticleEntity)

    	if(split == 1)MSCompSettings(()=>true,()=>{!mainPage.blnCutOffTime1 && isEditable && !mainPage.blnRlease1Status && sqae.delDay1 != null})
    	else if(split == 2) MSCompSettings(()=>true,()=>{!mainPage.blnCutOffTime2 && isEditable  && !mainPage.blnRlease2Status && sqae.delDay2 != null})
    	else MSCompSettings(()=>true,()=>{mainPage.blnCutOffTime2 && isEditable && !mainPage.blnRlease1Status && !mainPage.blnRlease2Status})
      }
    textField.add(new AjaxFormComponentUpdatingBehavior("onchange") {
      def onUpdate(target: AjaxRequestTarget) {
        
	
        mainPage.btnPanel.setSaveBtnClickStatus(false)
	    	  /* If the quantity field is changed purposefully instead of
	    	   * doing in split modal dialogue, then the except the split1 
	    	   * all other will be assigned to zero 
	    	   * */
	    	  if(split == 1) {
	    	    
		           if(sqae.ordStatus1.equals("NEW")){ 
			    	  sqae.setChangeType(StateChangeType.UPDATE)
			    	}	    	
		         
		    	    if(sqae.splitEnty1.qty1>0 ) {
			    	    /*Enable Release1 Button */
			    		mainPage.btnPanel.setRelease1BtnStatus(true,target)

			    	  /*Enable the Save button*/
			    	  mainPage.btnPanel.setSaveBtnStatus(true,target)
		    		
		    		
		    	    }else if(sqae.splitEnty1.qty1 <0 ) {
		    		  sqae.splitEnty1.qty1_=(0)
		    		  target.add(textField)
		    		}
	
		    	    if(sqae.splitEnty1.qty2>0 ) {
			    	  /*Enable Release1 Button */
			    	  mainPage.btnPanel.setRelease1BtnStatus(true,target)
			    	  /*Enable the Save button*/
			    	  mainPage.btnPanel.setSaveBtnStatus(true,target)
		    		
		    	    }else  if(sqae.splitEnty1.qty2 <0 ) {
		    		  sqae.splitEnty1.qty2_=(0)
		    		  target.add(textField)
		    		}
	
		    	    if(sqae.splitEnty1.qty3>0 ) {
			    	  /*Enable Release1 Button */
			    	  mainPage.btnPanel.setRelease1BtnStatus(true,target)
			    	  /*Enable the Save button*/
			    	  mainPage.btnPanel.setSaveBtnStatus(true,target)
		    	    }else if(sqae.splitEnty1.qty3 <0 ) {
		    		  
		    		sqae.splitEnty1.qty3_=(0)
		    		target.add(textField)
		    		}
	
		    	    if(sqae.splitEnty1.qty4>0 ){
			    	  /*Enable Release1 Button */
			    	  mainPage.btnPanel.setRelease1BtnStatus(true,target)
			    	  /*Enable the Save button*/
			    	  mainPage.btnPanel.setSaveBtnStatus(true,target)
		    	    }else  if(sqae.splitEnty1.qty4 <0 ) {
		    		  sqae.splitEnty1.qty4_=(0)
		    		  target.add(textField)
		    		}
	    		
	    		
	    		
	    	  }else if(split == 2){
	    	    
		           if(sqae.ordStatus2.equals("NEW")){ 
			    	  sqae.setChangeType(StateChangeType.UPDATE)
			    	}	    	
	    	    
		    	    if(sqae.splitEnty2.qty1>0 ){
		    	    /*Enable Release2 Button */
  		    		  mainPage.btnPanel.setRelease2BtnStatus(mainPage.blnCutOffTime1  || mainPage.blnRlease1Status,target)
 			    	  /*Enable the Save button*/
			    	  mainPage.btnPanel.setSaveBtnStatus(true,target)
		    		
		    	    }else  if(sqae.splitEnty2.qty1 < 0 ) {
		    		  sqae.splitEnty2.qty1_=(0)
		    		  target.add(textField)
		    		}
	
		    	    if(sqae.splitEnty2.qty2 > 0 ){
		    	    /*Enable Release2 Button */
  		    		  mainPage.btnPanel.setRelease2BtnStatus(mainPage.blnCutOffTime1  || mainPage.blnRlease1Status,target)
 			    	  /*Enable the Save button*/
			    	  mainPage.btnPanel.setSaveBtnStatus(true,target)
		    	    }else if(sqae.splitEnty2.qty2 < 0 ){
		    		  sqae.splitEnty2.qty2_=(0)
		    		  target.add(textField)
		    		}
	
		    	    if(sqae.splitEnty2.qty3 > 0 ){
		    	    /*Enable Release2 Button */
  		    		  mainPage.btnPanel.setRelease2BtnStatus(mainPage.blnCutOffTime1  || mainPage.blnRlease1Status,target)
 			    	  /*Enable the Save button*/
			    	  mainPage.btnPanel.setSaveBtnStatus(true,target)
		    	    }else if(sqae.splitEnty2.qty3 < 0 ){
		    		  
		    		sqae.splitEnty2.qty3_=(0)
		    		target.add(textField)
		    		}
	
		    	    if(sqae.splitEnty2.qty4 > 0 ){
		    	    /*Enable Release2 Button */
  		    		  mainPage.btnPanel.setRelease2BtnStatus(mainPage.blnCutOffTime1  || mainPage.blnRlease1Status,target)
 			    	  /*Enable the Save button*/
			    	  mainPage.btnPanel.setSaveBtnStatus(true,target)
		    	    }else if(sqae.splitEnty2.qty4 < 0 ){
		    		  sqae.splitEnty2.qty4_=(0)
		    		  target.add(textField)
		    		}
	    	    
	    	    
	    	    
	    	    
	    	  }
      }
    })
    
    textField
  } //end of createTextField   
 /*
  * To make split text filed to either editable/non editable based on the max available splits 
  * for an article.  
  */
 def isItAllowed(markupid: String, sqae: StoreQtyArticleEntity ): Boolean = {
   var blnSplitAllowd = false
   log.debug(" Max Split at Artikel Level" + sqae.maxSplitAtArtLevel)
   sqae.maxSplitAtArtLevel match {
	           case 2 =>  if (markupid.equals("split1") || markupid.equals("split2")) blnSplitAllowd=true else blnSplitAllowd=false 
	        		   		log.debug("No of splits allowed: 2")
		       case 3 =>  if (markupid.equals("split1") || markupid.equals("split2") || markupid.equals("split3"))blnSplitAllowd=true else blnSplitAllowd=false 
		       				log.debug("No of splits allowed: 3" )
		       case 4 =>  if (markupid.equals("split1") || markupid.equals("split2") || markupid.equals("split3")|| markupid.equals("split4")) blnSplitAllowd=true else blnSplitAllowd=false 
		       				log.debug("No of splits allowed: 4")
		       case _ => blnSplitAllowd=false
		       				log.debug("No of splits allowed: 0/1")
    	   }// end of match
   
   blnSplitAllowd
 }//end of isItAllowed
  
  /* If we use MSSubmitLink, the form is not submitting properly, so replaced with
   * AjaxSubmitLink 
   */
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
  wmc.add(okButton)

  def onExecute = (target: AjaxRequestTarget) => {
	  try {
    	//if(parent.addNewPAXDSupplier(target)) {
		  	/* Set the order quantity and refresh the markup container*/
		  	if(split == 1){
		  	  
		  	  sqae.bestZeit_=(1)
		  	  
		  	  /*split should contain the values in order */
		  	  
		  	  if(sqae.splitEnty1.qty1 ==0 && sqae.splitEnty1.qty2 > 0)  {
		  	    sqae.splitEnty1.qty1_=(sqae.splitEnty1.qty2)
		  	    sqae.splitEnty1.qty2_=(0)
		  	  }else if(sqae.splitEnty1.qty1 ==0 && sqae.splitEnty1.qty3 > 0)  {
		  	    sqae.splitEnty1.qty1_=(sqae.splitEnty1.qty3)
		  	    sqae.splitEnty1.qty3_=(0)
		  	  }else if(sqae.splitEnty1.qty1 ==0 && sqae.splitEnty1.qty4 > 0)  {
		  	    sqae.splitEnty1.qty1_=(sqae.splitEnty1.qty4)
		  	    sqae.splitEnty1.qty4_=(0)
		  	  }
		  	  
		  	  if(sqae.splitEnty1.qty2 ==0 && sqae.splitEnty1.qty3 > 0)  {
		  	    sqae.splitEnty1.qty2_=(sqae.splitEnty1.qty3)
		  	    sqae.splitEnty1.qty3_=(0)
		  	  }	else if(sqae.splitEnty1.qty2 ==0 && sqae.splitEnty1.qty4 > 0){
		  	    sqae.splitEnty1.qty2_=(sqae.splitEnty1.qty4)
		  	    sqae.splitEnty1.qty4_=(0)
		  	  }	  	  
		  	  
		  	  if(sqae.splitEnty1.qty3 ==0 && sqae.splitEnty1.qty4 > 0)  {
		  	    sqae.splitEnty1.qty3_=(sqae.splitEnty1.qty4)
		  	    sqae.splitEnty1.qty4_=(0)
		  	  }	
		  	  
		  	  
		  	  sqae.ordQty1_=(sqae.splitEnty1.qty1+sqae.splitEnty1.qty2+sqae.splitEnty1.qty3+sqae.splitEnty1.qty4)
		  	  
		  	  var calDiff = 0f	
		  	  /*
	    	   * implementing moq factor for the entered grQty 
	    	   */
	    	  if (sqae.dcFactor) {
    		  		val resultMoq= mainPage.storeQtyPanel.getRounded2MOQ(sqae.ordQty1,sqae.klbm, sqae.dcFactor)
    		  		/*adjust the difference qty to split1*/    		  		 
     		  		 calDiff = resultMoq-sqae.ordQty1
    		  		 sqae.splitEnty1.qty1_=(sqae.splitEnty1.qty1 + calDiff )
		    	    
    		  		 sqae.ordQty1_= (resultMoq)
    		  	}else {
   						if ( sqae.ordQty1 > 0 && sqae.ordQty1 < sqae.klbm ) {
   						 /*adjust the difference qty to split1*/		
	   					 calDiff = sqae.klbm-sqae.ordQty1
	    		  		 sqae.splitEnty1.qty1_=(sqae.splitEnty1.qty1 + calDiff )

   						  sqae.ordQty1_= (sqae.klbm )
   						}
   	    		}
		  	  
		  	  
		  	  /*Enable Save Button */
		  	 // mainPage.btnPanel.setSaveBtnStatus(true,target)
		  	  /*Enable Release1 Button */
	    	 // mainPage.btnPanel.setRelease1BtnStatus(true,target)
		  	}else{
		  	  sqae.bestZeit_=(2)
		  	  
		  	  
			  	  /*split should contain the values in order */
			  	  
			  	  if(sqae.splitEnty2.qty1 ==0 && sqae.splitEnty2.qty2 > 0)  {
			  	    sqae.splitEnty2.qty1_=(sqae.splitEnty2.qty2)
			  	    sqae.splitEnty2.qty2_=(0)
			  	  }else if(sqae.splitEnty2.qty1 ==0 && sqae.splitEnty2.qty3 > 0)  {
			  	    sqae.splitEnty2.qty1_=(sqae.splitEnty2.qty3)
			  	    sqae.splitEnty2.qty3_=(0)
			  	  }else if(sqae.splitEnty2.qty1 ==0 && sqae.splitEnty2.qty4 > 0)  {
			  	    sqae.splitEnty2.qty1_=(sqae.splitEnty2.qty4)
			  	    sqae.splitEnty2.qty4_=(0)
			  	  }
			  	  
			  	  if(sqae.splitEnty2.qty2 ==0 && sqae.splitEnty2.qty3 > 0)  {
			  	    sqae.splitEnty2.qty2_=(sqae.splitEnty2.qty3)
			  	    sqae.splitEnty2.qty3_=(0)
			  	  }	else if(sqae.splitEnty2.qty2 ==0 && sqae.splitEnty2.qty4 > 0){
			  	    sqae.splitEnty2.qty2_=(sqae.splitEnty2.qty4)
			  	    sqae.splitEnty2.qty4_=(0)
			  	  }	  	  
			  	  
			  	  if(sqae.splitEnty2.qty3 ==0 && sqae.splitEnty2.qty4 > 0)  {
			  	    sqae.splitEnty2.qty3_=(sqae.splitEnty2.qty4)
			  	    sqae.splitEnty2.qty4_=(0)
			  	  }			  	  
		  	  
			  	  		  	  
		  	  
		  	  sqae.ordQty2_=(sqae.splitEnty2.qty1+sqae.splitEnty2.qty2+sqae.splitEnty2.qty3+sqae.splitEnty2.qty4)

		  	  var calDiff = 0f	
		  	  /*
	    	   * implementing moq factor for the entered grQty 
	    	   */
	    	  if (sqae.dcFactor) {
    		  		val resultMoq= mainPage.storeQtyPanel.getRounded2MOQ(sqae.ordQty2,sqae.klbm, sqae.dcFactor)
    		  		/*adjust the difference qty to split1*/    		  		 
     		  		 calDiff = resultMoq-sqae.ordQty2
    		  		 sqae.splitEnty2.qty1_=(sqae.splitEnty2.qty1 + calDiff )
		    	    
    		  		 sqae.ordQty2_= (resultMoq)
    		  	}else {
   						if ( sqae.ordQty2 > 0 && sqae.ordQty2 < sqae.klbm ) {
   						 /*adjust the difference qty to split1*/		
	   					 calDiff = sqae.klbm-sqae.ordQty2
	    		  		 sqae.splitEnty2.qty1_=(sqae.splitEnty2.qty1 + calDiff )
  						 sqae.ordQty2_= (sqae.klbm )
   						}
   	    		}		  	  
		  	  
		  	  
		  	  
		  	  /*Enable Save Button */
		  	 // mainPage.btnPanel.setSaveBtnStatus(true,target)
		  	  /*Enable Release2 Button */
	    	 // mainPage.btnPanel.setRelease2BtnStatus(true,target)
		  	  
		  	} 
		  	mainPage.storeQtyPanel.refreshMainWMC(target)
		  	target.add(getPage())
    		window.close(target)
    	//}
    } catch {
      case e: Throwable => log.error("",e)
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
  
 /*
  * Start Form processing via Ajax ... . 
  * be sure that all FormComponents are already added to the form!!! 
  */
  AjaxFormValidatingBehavior.addToAllFormComponents(form, "onblur");
}