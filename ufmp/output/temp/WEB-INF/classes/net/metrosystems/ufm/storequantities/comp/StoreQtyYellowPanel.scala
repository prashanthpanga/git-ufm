package net.metrosystems.ufm.storequantities.comp

import java.text.SimpleDateFormat
import java.util.Date
import scala.collection.JavaConversions._
import org.apache.wicket.Component
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.extensions.ajax.markup.html.modal.ModalWindow
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.markup.html.form._
import org.apache.wicket.request.mapper.parameter.PageParameters
import net.metrosystems.base.util.UFMLogger._
import net.metrosystems.base.web.component.MSModalWindow
import net.metrosystems.base.web.component.label.MSLabel
import net.metrosystems.base.web.component.link.MSAjaxLink
import net.metrosystems.base.web.component.panel.MSYellowPanel
import net.metrosystems.base.web.model.VarModel
import net.metrosystems.base.web.session.RootSession
import net.metrosystems.ufm.storequantities.StoreQtyScreen
import net.metrosystems.base.web.component.util.MSCompSettings
import scala.collection.mutable.ListBuffer
import net.metrosystems.ufm.storequantities.entity.StoreQtySelectedFilterEntity
import net.metrosystems.base.web.component.checkbox.MSCheckBox
import net.metrosystems.base.web.component.textfield.MSRichGenTextField
import net.metrosystems.base.web.component.link.MSAjaxSubmitLink
import net.metrosystems.ufm.storequantities.entity.StoreQtyArticleEntity
import net.metrosystems.base.web.behavior.KeyBehavior
import org.apache.wicket.ajax.form.AjaxFormComponentUpdatingBehavior
import org.apache.wicket.ajax.form.AjaxFormValidatingBehavior
import org.apache.wicket.markup.ComponentTag
import net.metrosystems.base.web.component.panel.MSYellowPanelWithbtn
import org.apache.wicket.ajax.AbstractDefaultAjaxBehavior



class StoreQtyYellowPanel(id: String, var pageParam: PageParameters, mainPage : StoreQtyScreen) extends MSYellowPanelWithbtn(id) {
	
   /* Create a modal window component and add it to the Panel */
  
   /* In order to address the QC:17076,22333,24706 - Disable modal window to prevent multiple clicks*/
   //  val modalpanel = new StoreQtyFilterPanel(modal.getContentId, modal, pageParam,mainPage) 
  
  var addlInfo = new ListBuffer[String]()
  var isModalEnabled = true
  val modalpanel = new StoreQtyFilterPanel(modal.getContentId, modal, pageParam,mainPage){
      override protected def onConfigure() = {
        setEnabled(isModalEnabled)
      } 
    }
   
   val dateFormat = getSession().asInstanceOf[RootSession].dateFormat
   
   var strqtyArtSearch = ""
   var liArt:Option[Int] =  None
   var liArtDesc: Option[String] = None
   val artSearchValid = mainPage.getKeyVal("artSearchValid")
   val artSearchValidData = mainPage.getKeyVal("osArticleNotFound")
   val artDescValidData = mainPage.getKeyVal("artDescValid")
   
	val yellowPnlForm = new Form("YellowPanelForm")
	this add (yellowPnlForm)
	this.setOutputMarkupId(true)
	yellowPnlForm.setOutputMarkupId(true)
	
	val wmc = new WebMarkupContainer("yellowwmc")  
	wmc.setOutputMarkupId(true)
	wmc.setOutputMarkupPlaceholderTag(true)
  val modallink = MSAjaxLink("showModalPuar", 
    (target: AjaxRequestTarget) => {
      openModal(modalpanel.purArea, target)
    },
    (target: AjaxRequestTarget) => {
     log.error("error on call modallink")
    })
  modallink.setOutputMarkupId(true)
  
   val modallink4 = MSAjaxLink("showModalOrderDay", 
    (target: AjaxRequestTarget) => {
      openModal(modalpanel.ordDay, target)
    }, 
    (target: AjaxRequestTarget) => {
     log.error("error on call modallink4")
    })
  
  val modallink7 = MSAjaxLink("showModalCutOffTime", 
    (target: AjaxRequestTarget) => {
      openModal(modalpanel.sid, target)
    },
    (target: AjaxRequestTarget) => {
     log.error("error on call modallink7")
    })
  
 /* val modallink8 = MSAjaxLink("showModalCutOffTime2", 
    (target: AjaxRequestTarget) => {
      openModal(modalpanel.sl, target)
    },
    (target: AjaxRequestTarget) => {
     log.error("error on call modallink8")
    })
 */ 
  val modallink9 = MSAjaxLink("showModalSID", 
    (target: AjaxRequestTarget) => {
      openModal(modalpanel.sid, target)
    },
    (target: AjaxRequestTarget) => {
     log.error("error on call modallink9")
    })
    
     val modallink12 = MSAjaxLink("showModalSID", 
    (target: AjaxRequestTarget) => {
      openModal(modalpanel.sid , target)
    },
    (target: AjaxRequestTarget) => {
     log.error("error on call modallink9")
    })
  
  val modallink10 = MSAjaxLink("showModaltoDos", 
    (target: AjaxRequestTarget) => {
     openModal(modalpanel.isOrd, target)
    },
    (target: AjaxRequestTarget) => {
      log.error("error on call modallink10")
    })

  /*UFM-222: As an application user i must have the possibility to search for an article by number or description to improve the order quality by finding fast alternatives*/

  /* Article Search TextBox */
  val artSearch = new TextField("artSearch", VarModel(strqtyArtSearch, strqtyArtSearch_=)) {
    override def onComponentTag(tag: ComponentTag) {
      super.onComponentTag(tag);
      //      tag.put("onkeydown", "if(event.keyCode==13){ document.getElementById('" + storeqtyArtSearchBtn.getMarkupId() + "').click(); return false;}");
      tag.put("onkeypress","if(event.keyCode==13){ event.preventDefault();}");
      tag.put("onblur", "document.getElementById('artSearch').disabled = true; ");
    }
  }
  artSearch.setOutputMarkupId(true)
  artSearch.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    def onUpdate(target: AjaxRequestTarget) {
      artSearchFunc(target)
    } //end of onUpdate
  })

  /* Article Search TextBox Button*/
  var storeqtyArtSearchBtn = MSAjaxLink("storeqtyArtSearchBtn",
    (target: AjaxRequestTarget) => {
      artSearchFunc(target)
    },
    (target: AjaxRequestTarget) => {
      log.error("Error occured")
    })

  def artSearchFunc(target: AjaxRequestTarget) = {
    if (strqtyArtSearch != null && strqtyArtSearch != "") {
      //        mainPage.removeMsg(target)
      artFilList(strqtyArtSearch)
      doArtSearchFunc(target)

    }/* else {
      mainPage.showErrorMsg(artSearchValid, target)
    }
    //      target.add()
*/
  }

  def artFilList(artli: String) {
    checkIfNumber(artli) match {
      case Some(x) =>liArt = Some(x); liArtDesc = None
      case None => liArtDesc = Some(artli.toUpperCase); liArt = None
    }
  } // end of artFilList

  /* checking the number validity*/
  def checkIfNumber(str: String): Option[Int] = {
    var result: Option[Int] = None
    try {
      result = Some(Integer.parseInt(str))
    } catch {
      case ex: NumberFormatException => return None
      case _: NumberFormatException  => return None
    }
    return result
  } // end of checkIfNumber

  def doArtSearchFunc(target: AjaxRequestTarget) = {
    (mainPage.storeQtyPanel != null && mainPage.storeQtyPanel._masterList.size > 0) match {
      case true => {
        if (liArtDesc.isDefined && liArtDesc.get.length() < 3) {
          mainPage.showErrorMsg(artDescValidData, target)
        } else {
          val (matched, unmatched) = if (liArt.isDefined) mainPage.storeQtyPanel._masterList.partition(ele => ele.artNr == liArt.get)
          else {
            mainPage.storeQtyPanel._masterList.partition(ele => ele.artDesc.contains(liArtDesc.get))
          }
          val sortedList = matched.++(unmatched)
          if (!matched.isEmpty) {
            mainPage.storeQtyPanel.masterList = Nil;
            mainPage.storeQtyPanel.masterList.++=(mainPage.storeQtyPanel._masterList.toList);
            mainPage.storeQtyPanel._masterList.clear()
            mainPage.storeQtyPanel._masterList.++=(sortedList.toList)
            mainPage.storeQtyPanel.doRefresh(target, mainPage.storeQtyPanel._masterList.toList, false, true)
          } else mainPage.showErrorMsg(artSearchValidData, target)
        }
      }
      case false => mainPage.showErrorMsg(artSearchValidData, target)
    }
  } // end of doArtSearchFunc

  /**define f2  function**/
  def f2callbackFN = (target: AjaxRequestTarget) => {
    target.appendJavaScript("$('#artSearch').removeAttr('disabled');")
    target.appendJavaScript("$('#artSearch').val('');")  //UFM-260
    target.focusComponent(artSearch)
    target.add(artSearch)
  } // end of f2callbackFN
      
    
  /*val modallink11 = MSAjaxLink("showModalrelTime1",
    (target: AjaxRequestTarget) => {
      openModal(modalpanel.sl, target)
    },
    (target: AjaxRequestTarget) => {
     log.error("error on call modallink7")
    })
  val modallink12 = MSAjaxLink("showModalrelTime2",
    (target: AjaxRequestTarget) => {
      openModal(modalpanel.sl, target)
    },
    (target: AjaxRequestTarget) => {
     log.error("error on call modallink8")
    })*/
    
    
   //AdditionalFilter Information 
  var entity: StoreQtySelectedFilterEntity = mainPage.getSelFilterEntity()

  if (entity == null) {
    addlInfo += ""
  } else {
    if (entity.sgNr != null && !entity.sgNr.equals("")) {
      addlInfo += mainPage.getKeyVal("sortgroupLnk")
    } else
      addlInfo += ""
    if (entity.artNr != null && !entity.artNr.equals("")) {
      addlInfo += mainPage.getKeyVal("artnr")
    } else
      addlInfo += ""
    if (entity.artDesc != null && !entity.artDesc.equals("")) {
      addlInfo += mainPage.getKeyVal("artdesc")
    } else
      addlInfo += ""
    if (entity.merGroupId != null && !entity.merGroupId.equals("")) {
      addlInfo += mainPage.getKeyVal("lMerchGrp")
    } else
      addlInfo += ""
    if (entity.subSysNr != null && !entity.subSysNr.equals("")) {
      addlInfo += mainPage.getKeyVal("SubsysNo")
    } else
      addlInfo += ""
    if (entity.flowType != null && !entity.flowType.equals("")) {
      addlInfo += mainPage.getKeyVal("flowType")
    } else
      addlInfo += ""
    if (entity.commSupp != null && !entity.commSupp.equals("")) {
      addlInfo += mainPage.getKeyVal("commSupp")
    } else
      addlInfo += ""
    if (entity.promo != null && !entity.promo.equals("")) {
      addlInfo += mainPage.getKeyVal("promo")
    } else
      addlInfo += ""
  }

 var addlInfoStr = addlInfo.filter(_ != "").mkString(",")
  
  log.info("addlInfo For StoreQuantityScreen "+addlInfoStr)  
    
	/* To display the additional filter image */
  var adlFilterImg = MSAjaxLink("additionalFilter", 
    (target: AjaxRequestTarget) => {
      openModal(modalpanel.artNo, target)
    },(target: AjaxRequestTarget) => {
      onAbort(target)
    }
    ,wmc,toolTip=addlInfoStr)(MSCompSettings(() => mainPage.filterImg, () => true))
	
	adlFilterImg.setOutputMarkupId(true)
	adlFilterImg.setOutputMarkupPlaceholderTag(true)
  
		
	/* To show and hide the additional filter image in yellow panel */
	def showAdditionalFilterImg(show:Boolean, target: AjaxRequestTarget) {
			mainPage.filterImg = show
  	        target.add(wmc)
	} 	
	
	  /**
   * *************
   * How to Set focus to a Modal window:
   * target.focusComponent(component)
   * This will do the trick, when component is equal to the name of your panel
   * that is the content of the modal window and then the component name itself.
   *
   * appenJavaScript in this Case will NOT work.
   * Reason for this:
   * at the end of an Ajax operation Wicket tries to set the focus back to
   * the component that initialized the Ajax behavior. Therefore it will override
   * your focus settings.
   * with target.focusComponent on the other Hand you change this regular wicket
   * behavior to not focus the calling component but the component you want.
   * ************
   */
    val abstCalbackUrlNexPag  = new AbstractDefaultAjaxBehavior() {
    override def respond(target: AjaxRequestTarget) {
        log.trace("f7 called ...")
        //      println("f7 called ...")
        target.focusComponent(modalpanel.f7FocusComp)
        target.appendJavaScript("Wicket.Window.unloadConfirmation = false;");
        modal.show(target)
        }
    }
    add(abstCalbackUrlNexPag)
  def openModal(component: Component, target: AjaxRequestTarget) {
      val js = "if ($('.storeQtySave').length > 0 ) {"+
          "$('#allpage').css('opacity', '0.6');$('#allpage').css('pointer-events','none');" +
								  "$('.wicket-modal').css('visibility', 'hidden'); " +
								  "$('.wicket-mask-dark').css('display', 'none'); " +
								"$('#myModal').show(); " +
								"}else{"+
								abstCalbackUrlNexPag.getCallbackScript() +
								"}"+
								"$('#myModalCancle').click(function() { " +
					  "$('#allpage').css('opacity', ''); $('#allpage').css('pointer-events','all');" +
					  "$('#myModal').hide(); " +
				"}); " +
				"$('#myModalOk').click(function() { " +
					"  $('#allpage').css('opacity', ''); $('#allpage').css('pointer-events','all');" +
					 " $('#myModal').hide(); " +
					  "$('.wicket-modal').css('visibility', 'visible'); " + 
					   abstCalbackUrlNexPag.getCallbackScript() +
				"}); " 
         
        target.appendJavaScript(js)
    }

  
  var vPuar = pageParam.getValues("paramPUAR").head.toString

  val session = getSession().asInstanceOf[RootSession]
  
  val SL = pageParam.get("paramIsOrd").toBoolean()
  log.debug("SL " + SL)
  
  val SID = pageParam.get("paramSID").toString
  log.debug("SID " + SID)
  
  val isFromFilter = pageParam.get("isFromfilter").toString
  var vOrderDay         = ""
          
  if (isFromFilter != null && isFromFilter.equals("true")  ) {
	   vOrderDay =  pageParam.getValues("paramOrdDay").head.toString
  }else {
	   vOrderDay         = session.dateFormat format new Date(System.currentTimeMillis())
  }
  
  var vMerchGrp = ""
  var vCutOffTime = pageParam.get("paramCOT").toString.take(5)
  /*var vCutOffTime1 = pageParam.get("cutOffTime1")
  var vCutOffTime2 = pageParam.get("cutOffTime2")
  var relTime1 = pageParam.get("relTime1")
  var relTime2 = pageParam.get("relTime2")*/
  
  var vSID = SID  
  var vSL= SL 
  
  modallink.add(new MSLabel("vPuar", VarModel(vPuar)))
  modallink4.add(new MSLabel("vOrderDay", VarModel(vOrderDay)))
  modallink7.add(new MSLabel("vCutOffTime", VarModel(vCutOffTime)))
  //modallink8.add(new MSLabel("vCutOffTime2", VarModel(vCutOffTime2)))
  modallink9.add(new MSLabel("vSID", VarModel(vSID)))
  modallink10.add(new MSCheckBox("vSL", VarModel(vSL)))
  /*modallink11.add(new MSLabel("relTime1", VarModel(relTime1)))
  modallink12.add(new MSLabel("relTime2", VarModel(relTime2)))*/
  
  /**
   * Add all the AjaxLink's components to the Panel
   */
  wmc.add(modallink)
  wmc.add(modallink4)
  wmc.add(modallink7)
 // wmc.add(modallink8)
  wmc.add(modallink9)
 wmc.add(modallink10)
   /*wmc.add(modallink11)
  wmc.add(modallink12)*/
  wmc.add(artSearch)
  wmc.add(storeqtyArtSearchBtn)
  wmc.add(adlFilterImg)
  yellowPnlForm.add(wmc)
  
   /**
   * Will respond for dialog abort.
   */
  def onAbort = (target: AjaxRequestTarget) => {
    log.trace("...called onAbort")
    target.add(getPage())
    modal.close(target)
  }
  

  /* This method is over ridden to set the  width and height of the modal window.
   * Callback method that will be called from javascript on F7 - see F7Behavior for binding
   * overwrite this method to change the action that will take place in response to f7 keystroke
   */
  override def onInitialize() {
    super.onInitialize()
    getPage().add(KeyBehavior(113, f2callbackFN))
    /* To set the initial width and height of a filter dialog */
    modal.setInitialWidth(600)
    modal.setInitialHeight(700)
    modal.setContent(modalpanel)
    add(modal)
  }
  AjaxFormValidatingBehavior.addToAllFormComponents(yellowPnlForm, "onkeyup");
}//end of StoreQtyYellowPanel
