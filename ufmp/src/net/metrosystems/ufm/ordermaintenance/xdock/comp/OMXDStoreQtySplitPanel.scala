package net.metrosystems.ufm.ordermaintenance.xdock.comp

import scala.annotation.serializable
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.ajax.form.{ AjaxFormComponentUpdatingBehavior, AjaxFormValidatingBehavior }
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
import net.metrosystems.base.web.component.textfield.MSRichFloatTextField
import net.metrosystems.base.web.component.util.MSCompSettings
import net.metrosystems.base.web.model.VarModel
import net.metrosystems.ufm.storequantities.StoreQtyScreen
import net.metrosystems.base.web.component.link.MSAjaxLink
import net.metrosystems.base.util.StateChangeType
import  net.metrosystems.ufm.ordermaintenance.xdock.entity.OMXDStoreEntity
import net.metrosystems.ufm.ordermaintenance.OMScreen
import net.metrosystems.ufm.common.util.UFMUtils.{getRounded2MOQ, getRounded2DCSuppMOQ}
import scala.math.abs
import net.metrosystems.base.web.component.textfield.MSRichGenTextField
import net.metrosystems.base.web.component.link.MSAjaxSubmitLink

/**
 * This panel is to create new split quantities
 *
 */
class OMXDStoreQtySplitPanel(window: MSModalWindow, id: String, ms: OMScreen, orgStEntity: OMXDStoreEntity, mscs: MSCompSettings) extends MSFilterPanel(id, window) {
  val form = new Form("SplitForm")
  add(form)

  val stEntity = orgStEntity.copy()
  val wmc = new WebMarkupContainer("wmc")
  wmc.setOutputMarkupId(true)
  form.add(wmc)

  /* Set the store info as  title*/
  val storeInfo = new MSLabel("storeInfo", VarModel("For Store: " + stEntity.sid))
  form.add(storeInfo)

  createTextField("split1", VarModel(stEntity.distQty1, stEntity.distQty1_=), wmc, stEntity)
  createTextField("split2", VarModel(stEntity.distQty2, stEntity.distQty2_=), wmc, stEntity)
  createTextField("split3", VarModel(stEntity.distQty3, stEntity.distQty3_=), wmc, stEntity)
  createTextField("split4", VarModel(stEntity.distQty4, stEntity.distQty4_=), wmc, stEntity)
  var isChanged = false

  /** This method creates an ajax enabled input field */
  def createTextField(markupid: String, model: IModel[Float], container: WebMarkupContainer, stEntity: OMXDStoreEntity): MSRichFloatTextField = {
    val textField =  markupid match {
      case "split1" => {
        val msSettings1 =  MSCompSettings(() => mscs.visibility(), () => mscs.enabability() && orgStEntity.isSplitAllowed && (1 <= orgStEntity.maxSplitAtArtLevel))
        MSRichFloatTextField(markupid, model) (msSettings1)
      }
      case "split2" =>  {
        val msSettings2 =  MSCompSettings(() => mscs.visibility(), () => mscs.enabability() && orgStEntity.isSplitAllowed && (2 <= orgStEntity.maxSplitAtArtLevel))
        MSRichFloatTextField(markupid, model) (msSettings2) 
      }
      case "split3" =>  {
        val msSettings3 =  MSCompSettings(() => mscs.visibility(), () => mscs.enabability() && orgStEntity.isSplitAllowed && (3 <= orgStEntity.maxSplitAtArtLevel))
        MSRichFloatTextField(markupid, model) (msSettings3)
      }  
      
      case _ => {
        val msSettings4 =  MSCompSettings(() => mscs.visibility(), () => mscs.enabability() && orgStEntity.isSplitAllowed && (4 <= orgStEntity.maxSplitAtArtLevel))
        MSRichFloatTextField(markupid, model) (msSettings4)
      }
    }
    container.add(textField)

    textField.add(new AjaxFormComponentUpdatingBehavior("onchange") {
      def onUpdate(target: AjaxRequestTarget) {

        val currIndexArt = ms.xdArtPnl.getCurrentIndexArticle
        markupid match {
          case "split1" => {
            stEntity.distQty1_=(abs(stEntity.distQty1))
	        /* implementing dc moq and factor for the entered qty */  
	        if (currIndexArt.dcOrdFactor && stEntity.distQty1 > 0) stEntity.distQty1_=(getRounded2MOQ(stEntity.distQty1, currIndexArt.dcMoq, currIndexArt.dcOrdFactor))
	        else if (stEntity.distQty1 > 0 && stEntity.distQty1 < currIndexArt.dcMoq) stEntity.distQty1_=(currIndexArt.dcMoq)
	        else if(stEntity.distQty1 <= 0) stEntity.distQty1_=(0f)
          }
          
          case "split2" => {
            stEntity.distQty2_=(abs(stEntity.distQty2))
            /* implementing dc moq and factor for the entered qty */  
	        if (currIndexArt.dcOrdFactor && stEntity.distQty2 > 0) stEntity.distQty2_=(getRounded2MOQ(stEntity.distQty2, currIndexArt.dcMoq, currIndexArt.dcOrdFactor))
	        else if (stEntity.distQty2 > 0 && stEntity.distQty2 < currIndexArt.dcMoq) stEntity.distQty2_=(currIndexArt.dcMoq)
	        else if(stEntity.distQty2 <= 0) stEntity.distQty2_=(0f)
          }
          
          case "split3" => {
            stEntity.distQty3_=(abs(stEntity.distQty3))
            /* implementing dc moq and factor for the entered qty */  
	        if (currIndexArt.dcOrdFactor && stEntity.distQty3 > 0) stEntity.distQty3_=(getRounded2MOQ(stEntity.distQty3, currIndexArt.dcMoq, currIndexArt.dcOrdFactor))
	        else if (stEntity.distQty3 > 0 && stEntity.distQty3 < currIndexArt.dcMoq) stEntity.distQty3_=(currIndexArt.dcMoq)
	        else if(stEntity.distQty3 <= 0) stEntity.distQty3_=(0f)
          }

          case _ => {
            stEntity.distQty4_=(abs(stEntity.distQty4))
            /* implementing dc moq and factor for the entered qty */  
	        if (currIndexArt.dcOrdFactor && stEntity.distQty4 > 0) stEntity.distQty4_=(getRounded2MOQ(stEntity.distQty4, currIndexArt.dcMoq, currIndexArt.dcOrdFactor))
	        else if (stEntity.distQty4 > 0 && stEntity.distQty4 < currIndexArt.dcMoq) stEntity.distQty4_=(currIndexArt.dcMoq)
	        else if(stEntity.distQty4 <= 0) stEntity.distQty4_=(0f)
          }
        }//end of markupid check.
          
        target.add(textField)
        isChanged = true
      }
    })

    textField
  } //end of createTextField   

  /* If we use MSSubmitLink, the form is not submitting properly, so replaced with
   * AjaxSubmitLink 
   */
  var okSubmitLink = new MSSubmitLink("a", null) {
    override def onSubmit() { /* Nothing to do */ }
  }

  /**
   * Respond to OK button
   */
  var okButton = MSAjaxSubmitLink("ok", form,
    (target: AjaxRequestTarget, form: Form[_]) => {
      onExecute(target)
    },
    (target: AjaxRequestTarget, form: Form[_]) => {})
  wmc.add(okButton)

  def onExecute = (target: AjaxRequestTarget) => {
    try {
      /*split should contain the values in order */
      if (stEntity.distQty1 == 0 && stEntity.distQty2 > 0) {
        stEntity.distQty1_=(stEntity.distQty2)
        stEntity.distQty2_=(0)
      } else if (stEntity.distQty1 == 0 && stEntity.distQty3 > 0) {
        stEntity.distQty1_=(stEntity.distQty3)
        stEntity.distQty3_=(0)
      } else if (stEntity.distQty1 == 0 && stEntity.distQty4 > 0) {
        stEntity.distQty1_=(stEntity.distQty4)
        stEntity.distQty4_=(0)
      }

      if (stEntity.distQty2 == 0 && stEntity.distQty3 > 0) {
        stEntity.distQty2_=(stEntity.distQty3)
        stEntity.distQty3_=(0)
      } else if (stEntity.distQty2 == 0 && stEntity.distQty4 > 0) {
        stEntity.distQty2_=(stEntity.distQty4)
        stEntity.distQty4_=(0)
      }

      if (stEntity.distQty3 == 0 && stEntity.distQty4 > 0) {
        stEntity.distQty3_=(stEntity.distQty4)
        stEntity.distQty4_=(0)
      }

      isChanged match {
        case true => {
          /* Enable save and clac and set the UPD change type */
          ms.xdBtnPnl.stEnSaveStatus_=(true); ms.xdBtnPnl.stEnCalcStatus_=(true)
          target.add(ms.xdBtnPnl.stwmc)
          orgStEntity.setSplitValues(stEntity)
          target.add(getPage())
        }
        case _ => /* Nothing to do */
      }
      isChanged = false 
      window.close(target)
    } catch {
      case e: Throwable => log.error("",e)
    }
  } //end of onExecute
  
  /**
   *  Rounding MOQ
   */
  def getRounded2MOQ(dist: Float, moq: Float, moqFlag: Boolean) = {
    var tDist = dist
    if (moqFlag) {
      val rem = getOneDicimal(dist % moq)
      if (rem != 0) tDist = tDist - rem + moq
    } else {
      val rem = getOneDicimal(dist % 1f)
      if (rem != 0) tDist = tDist - rem + 1f
    }
    tDist
  } // end of getRounded2MOQ
  
  /**
   * Get Decimal function
   */
  def getOneDicimal(value: Float) = {
    import scala.math._
    round(value * 10000).toFloat / 10000
    
  } // end of getOneDicimal

  /**
   * To respond cancel button
   */
  /** 
   * QC30401: Corrected internal server error issue by adding the below component to wmc. 
   * It was a code merge issue from 14.2.400 to higher releases
   */  
  wmc.add(MSAjaxLink("cancel",
    (target: AjaxRequestTarget)=> { onAbort(target) },
    (target: AjaxRequestTarget)=> { onAbort(target) },
    form ) )

  def onAbort = (target: AjaxRequestTarget) => {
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
}//end of class