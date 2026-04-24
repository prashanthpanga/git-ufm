package net.metrosystems.ufm.ordermaintenance

import scala.collection.JavaConversions.asScalaBuffer
import org.apache.wicket.Component
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.request.mapper.parameter.PageParameters
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.component.label.MSLabel
import net.metrosystems.base.web.component.panel.MSYellowPanel
import net.metrosystems.base.web.model.VarModel
import net.metrosystems.base.web.session.RootSession
import net.metrosystems.ufm.stockorder.StockOrderScreen
import net.metrosystems.base.web.component.link.MSAjaxLink
import net.metrosystems.base.web.RootAppConstants._
import net.metrosystems.base.web.component.util.MSCompSettings
import net.metrosystems.base.web.component.wmc.MSWebMarkupContainer
import net.metrosystems.base.web.component.textfield.MSRichGenTextField
import org.apache.wicket.ajax.form.AjaxFormComponentUpdatingBehavior
import net.metrosystems.base.web.RootAppConstants
import net.metrosystems.base.util.DateUtil.{ getLogTime, getLogDuration }
import java.util.Date
import net.metrosystems.ufm.ordermaintenance.xdock.OMXDValidation
import org.apache.wicket.ajax.form.AjaxFormValidatingBehavior
import net.metrosystems.base.web.behavior.KeyBehavior
import net.metrosystems.ufm.ordermaintenance.stocdist.comp.OMSDArticleOrderPanel
import org.apache.wicket.markup.ComponentTag
import org.apache.wicket.markup.html.form.TextField

/**
 * A panel component which holds all the components and operations related to order maintenance yellow panel.
 */
class OMYellowPanel(id: String, var pageParam: PageParameters, ms: OMScreen) extends MSYellowPanel(id) {

  /* Create a modal window component and add it to the Panel */
  /* In order to address the QC:22333 - Disable modal window to prevent multiple clicks*/
  //  val modalpanel = new OMFilterPanel(modal.getContentId, modal, pageParam, ms)  
  var isModalEnabled = true
  val modalpanel = new OMFilterPanel(modal.getContentId, modal, pageParam, ms) {
      override protected def onConfigure() = {
        setEnabled(isModalEnabled)
      } 
  } 
  
  val dateFormat = getSession().asInstanceOf[RootSession].dateFormat

      
   var omArtSearch = ""
   var liArt:Option[Int] =  None
   var liArtDesc: Option[String] = None
   val artSearchValid = ms.getKeyVal("artSearchValid")
   val artSearchValidData = ms.getKeyVal("osArticleNotFound")
   val artDescValidData = ms.getKeyVal("artDescValid")
   var isOrdLinesVisable = false
   
  val yellowPnlForm = new Form("YellowForm")
  this add (yellowPnlForm)
  this.setOutputMarkupId(true)
  yellowPnlForm.setOutputMarkupId(true)

  val wmc = new WebMarkupContainer("wmc")
  wmc.setOutputMarkupId(true)
  wmc.setOutputMarkupPlaceholderTag(true)
  
  val suppWmc = MSWebMarkupContainer("suppWmc") (MSCompSettings(() => isRushNew, () => true))
  suppWmc.setOutputMarkupId(true)
  suppWmc.setOutputMarkupPlaceholderTag(true)

  val puarLink = MSAjaxLink("showModelPuar",
    (target: AjaxRequestTarget) => {
      openModal(modalpanel.puar, target)
    },
    (target: AjaxRequestTarget) => {
      log.error("error on call puarLink")
    })
  
  puarLink.setOutputMarkupId(true)
  
  val assortmentLink = MSAjaxLink("showModalAssortment",
    (target: AjaxRequestTarget) => {
      openModal(modalpanel.assortment, target)
    },
    (target: AjaxRequestTarget) => {
      log.error("error on call assortmentLink")
    })
  
  assortmentLink.setOutputMarkupId(true)
  
  val orderTypeLink = MSAjaxLink("showModalOrdType",
    (target: AjaxRequestTarget) => {
      openModal(modalpanel.orderType, target)
    },
    (target: AjaxRequestTarget) => {
      log.error("error on call orderTypeLink")
    })
  orderTypeLink.setOutputMarkupId(true)
  
  val selStIdLink = MSAjaxLink("showModalSelStId",
    (target: AjaxRequestTarget) => {
      openModal(modalpanel.storeID, target)
    },
    (target: AjaxRequestTarget) => {
      log.error("error on call selStIdLink")
    })
  selStIdLink.setOutputMarkupId(true)

  val dcLink = MSAjaxLink("showModalDc",
    (target: AjaxRequestTarget) => {
      openModal(modalpanel.dc, target)
    },
    (target: AjaxRequestTarget) => {
      log.error("error on call dcLink")
    })
  dcLink.setOutputMarkupId(true)
  
  val orderDayLink = MSAjaxLink("showModalOrderDay",
    (target: AjaxRequestTarget) => {
      openModal(modalpanel.ordDay, target)
    },
    (target: AjaxRequestTarget) => {
      log.error("error on call orderDayLink")
    })
  orderDayLink.setOutputMarkupId(true)

  val delDayLink = MSAjaxLink("showModalDelDay",
    (target: AjaxRequestTarget) => {
      openModal(modalpanel.delDayFrom, target)
    },
    (target: AjaxRequestTarget) => {
      log.error("error on call delDayLinkFrom")
    })
  delDayLink.setOutputMarkupId(true)
  
  
  val selSuppLink = MSAjaxLink("showModalSupplier",
    (target: AjaxRequestTarget) => {
      openModal(modalpanel.suppNos, target)
    },
    (target: AjaxRequestTarget) => {
      log.error("error on call selSuppLink")
    })
  selSuppLink.setOutputMarkupId(true)

   val artSelectLink = MSAjaxLink("showModalArtSel",
    (target: AjaxRequestTarget) => {
      openModal(modalpanel.artSelect, target)
    },
    (target: AjaxRequestTarget) => {
      log.error("error on call artSelectLink")
    })(MSCompSettings(() => isOrdLinesVisable, () => true))
  artSelectLink.setOutputMarkupId(true)
  
  val doAddlFilterFunc = (target: AjaxRequestTarget) => {
    openModal(modalpanel.ordNos, target)
  }
  val doErrorFunc = (target: AjaxRequestTarget) => { log.debug("********Error occurred***********") }
  
  /* To display the additional filter image */
  var adlFilterImg = MSAjaxLink("additionalFilter", doAddlFilterFunc, doErrorFunc)(MSCompSettings(() => ms.filterImg, () => true))
  adlFilterImg.setOutputMarkupId(true)
  adlFilterImg.setOutputMarkupPlaceholderTag(true)

  /* To show and hide the additional filter image in yellow panel */
  def showAdditionalFilterImg(show: Boolean, target: AjaxRequestTarget) {
    //ms.filterImg = show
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
   * at the end of an Ajax operation Wicket trys to set the focus back to
   * the component that initialised the Ajax behavior. Therefor it will override
   * your focus settings.
   * with target.focusComponent on the other Hand you change this regular wicket
   * behavior to not focus the calling component but the component you want.
   * ************
   */
  def openModal(component: Component, target: AjaxRequestTarget) {
    target.focusComponent(component)
    modalpanel.doCriteriaOperations()
    /*
     * The Reason for:
     * 		target.append.....
     * is to avoid the Warning "Do you want to navigate away from this page"
     * Which opens up upon reloading the current page with a modal dialog open
     * Source: http://apache-wicket.1842946.n4.nabble.com/How-to-redirect-from-a-ModalWindow-td1889646.html
     */
    target.appendJavaScript("Wicket.Window.unloadConfirmation = false;");
    modal.show(target)
  }
  
  /* Get the page parameters */
  var vPuar = pageParam.get("paramPUAR").toString()
  var vAssortment = pageParam.get("paramAssortment").toString()
  var vOrderType = pageParam.get("paramOrderType").toString()
  var vSelStIds   = getSelStId(pageParam.get("paramSelStNos").toString())
  var vDc = getSelectedDc(pageParam.get("paramDc").toString())
  var vOrderDay = pageParam.get("paramOrderDay").toString()
  
  var vDelDayFrom = pageParam.get("paramDelDayFrom").toString()
  var vDelDayUntil = pageParam.get("paramDelDayUntil").toString()
  var vSelSupp = pageParam.get("paramSupNo").toString()
  var isNewDist   = pageParam.get("paramIsNewDist")
  var isrecievedOrders   = pageParam.get("paramisrecievedOrders")
  var vArtSel   = pageParam.get("paramArtSelect").toString()
/*UFM-117 */
  def getSelectedDc(param: String): String = {
    var result = " "
    if (param.contains(",")) result = "several"
    else result = param
    result
  }//end of getSelStId
  def getSelStId(param:String):String = {
    var result = " "
    vOrderType match {
      case (STOC_DIST_TYP_UI | RUSH_TYP_UI | BBXD_TYP_UI) => {
        if(param.contains(",")) result = "several"
        else result = param  
      }
      case _ => result = " "
    }
      
    result  
  }//end of getSelStId
  
  def isRushNew():Boolean = {
    var result = false
    vOrderType match {
      case RUSH_TYP_UI => {
        if(!isNewDist.isNull() && !isNewDist.isEmpty() && isNewDist.toBoolean()) result = true 
      }
      case _ => /* Do Nothing */
    }
      
    result 
  }
    def isSDNew():Boolean = {
    var result = false
    vOrderType match {
      case STOC_DIST_TYP_UI => {
        if(!isNewDist.isNull() && !isNewDist.isEmpty() && isNewDist.toBoolean()) result = true 
      }
      case _ => /* Do Nothing */
    }
      
    result 
  }

  /*UFM-222: As an application user i must have the possibility to search for an article by number or description to improve the order quality by finding fast alternatives*/

  /* Article Search TextBox */
  val artSearch = new TextField("artSearch", VarModel(omArtSearch, omArtSearch_=)) {
    override def onComponentTag(tag: ComponentTag) {
      super.onComponentTag(tag);
      //      tag.put("onkeydown", "if(event.keyCode==13){ document.getElementById('" + omArtSearchBtn.getMarkupId() + "').click(); return false;}");
      tag.put("onkeypress", "if(event.keyCode==13){ event.preventDefault();}");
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
  var omArtSearchBtn = MSAjaxLink("omArtSearchBtn",
    (target: AjaxRequestTarget) => {
      artSearchFunc(target)
    },
    (target: AjaxRequestTarget) => {
      log.error("Error occured")
    })

  def artSearchFunc(target: AjaxRequestTarget) = {
    if (omArtSearch != null && omArtSearch != "") {
      //        mainPage.removeMsg(target)
      artFilList(omArtSearch)
      doArtSearchFunc(target)

    } /*else {
      ms.showErrorMsg(artSearchValid, target)
    }*/
  }
  
  def artFilList(artli: String) {
    checkIfNumber(artli) match {
      case Some(x) =>
        liArt = Some(x); liArtDesc = None
      case None    => liArtDesc = Some(artli.toUpperCase); liArt = None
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
    val selOrdType = ms.getSelOrdType
    selOrdType match {
      case STOC_TYP_UI => {
      }

      case STOC_DIST_TYP_UI => {
        val filterEntity = ms.yellowPanel.modalpanel.filterEnty
        (filterEntity.artSelect == RootAppConstants.ONLY_ART || filterEntity.artSelect == RootAppConstants.ART_ORD) match {
          case true => {
            if (ms.sdPnl != null && ms.sdArtOrdPnl != null && ms.sdArtOrdPnl._masterList.size > 0) {
              if (liArtDesc.isDefined && liArtDesc.get.length() < 3) {
                ms.showErrorMsg(artDescValidData, target)
              } else {
                val (matched, unmatched) = if (liArt.isDefined) ms.sdArtOrdPnl._masterList.partition(ele => ele.art == liArt.get)
                else ms.sdArtOrdPnl._masterList.partition(ele => ele.artDesc.contains(liArtDesc.get))
                val sortedList = matched.++(unmatched)
                if (!matched.isEmpty) {
                  ms.sdArtOrdPnl.masterList.clear()
                  ms.sdArtOrdPnl.masterList.++=(ms.sdArtOrdPnl._masterList.toList);
                  ms.sdArtOrdPnl._masterList.clear()
                  ms.sdArtOrdPnl._masterList.appendAll(sortedList)
                  ms.sdArtOrdPnl.artListPager.getPageable().setCurrentPage(0)
                  target.appendJavaScript("$('#pageList > tbody').find('tr[tabindex=" + ms.sdPnl.articleOrdPnl.currArtOnPaginatorIndex + "]').click();")
                  ms.sdArtOrdPnl.selArtEnty_=(if (ms.sdArtOrdPnl._masterList.size > 0) ms.sdArtOrdPnl._masterList.head else null)
                  ms.sdArtOrdPnl.isAllArtsSelected_=(false)
                  ms.sdArtOrdPnl.tabIndex = 1
                  target.add(ms.sdArtOrdPnl.artWmc)
                } else ms.showErrorMsg(artSearchValidData, target)
              }
            }
          }
          case false => {
            if (ms.sdPnl != null && ms.sdArtPnl != null && ms.sdArtPnl._masterList.size > 0) {
              if (liArtDesc.isDefined && liArtDesc.get.length() < 3) {
                ms.showErrorMsg(artDescValidData, target)
              } else {
                val (matched, unmatched) = if (liArt.isDefined) ms.sdArtPnl._masterList.partition(ele => ele.art == liArt.get)
                else ms.sdArtPnl._masterList.partition(ele => ele.artDesc.contains(liArtDesc.get))
                val sortedList = matched.++(unmatched)
                if (!matched.isEmpty) {
                  ms.sdArtPnl.masterList.clear()
                  ms.sdArtPnl.masterList.++=(ms.sdArtPnl._masterList.toList);
                  ms.sdArtPnl._masterList.clear()
                  ms.sdArtPnl._masterList.appendAll(sortedList)
                  ms.sdArtPnl.artListPager.getPageable().setCurrentPage(0)
                  ms.sdArtPnl.selArtEnty_=(if (ms.sdArtPnl._masterList.size > 0) ms.sdArtPnl._masterList.head else null)
                  ms.sdArtPnl.isAllArtsSelected_=(false)
                  target.add(ms.sdArtPnl.artWmc)
                } else ms.showErrorMsg(artSearchValidData, target)
              }
            }
          }
        }
      } /*end of case*/

      case (RUSH_TYP_UI | BBXD_TYP_UI) => {
        (ms.xdPnl != null && ms.xdArtPnl != null && ms.xdArtPnl._masterList.size > 0) match {
          case true => {
            if (liArtDesc.isDefined && liArtDesc.get.length() < 3) {
              ms.showErrorMsg(artDescValidData, target)
            } else {
              val (matched, unmatched) = if (liArt.isDefined) ms.xdArtPnl.masterList.partition(ele => ele.art == liArt.get)
              else ms.xdArtPnl.masterList.partition(ele => ele.artDesc.contains(liArtDesc.get))
              val sortedList = matched.++(unmatched)
              if (!matched.isEmpty) {
                try {
                  ms.xdArtPnl.masterList.clear()
                  ms.xdArtPnl.masterList.++=(ms.xdArtPnl._masterList.toList);
                  ms.xdArtPnl._masterList.clear()
                  ms.xdArtPnl._masterList.appendAll(sortedList)
                  ms.xdArtPnl.artListPager.getPageable().setCurrentPage(0)
                  target.appendJavaScript("$('input:text:visible:enabled:first').select();")
                  ms.xdArtPnl.selArtEnty_=(if (ms.xdArtPnl._masterList.size > 0) ms.xdArtPnl._masterList.head else null)
                  /*Select all check box is unselected */
                  ms.xdArtPnl.isAllArtsSelected_=(false)
                  target.add(ms.xdArtPnl.artWmc)
                } catch {
                  case e: Exception => {
                    log.error("Articles refresh (sync with DB) is failed in [doArtRefresh], reason:", e)
                    ms.showErrorMsg((ms.getKeyVal("omsdRefreshFailed") + e.getMessage()), target)
                  }
                }

              } else ms.showErrorMsg(artSearchValidData, target)
            }
          }
          case false => ms.showErrorMsg(artSearchValidData, target)
        }
      } /*end of case*/
      case _ => /*Nothing to do*/
    }
  } // end of doArtSearchFunc

  /*  define f2  function*/
    def f2callbackFN = (target: AjaxRequestTarget) => {
    target.appendJavaScript("$('#artSearch').removeAttr('disabled');")
    target.appendJavaScript("$('#artSearch').val('');")  //UFM-260
    target.focusComponent(artSearch)
    target.add(artSearch)
  } // end of f2callbackFN
 
 
  /**Wrap the  delivery day*/
  var vDeliveryDay = {
    if (vDelDayFrom!=null && !vDelDayFrom.isEmpty()) {
    	if (vDelDayUntil!=null && !vDelDayUntil.isEmpty())
         vDelDayFrom+" - "+ vDelDayUntil
         else   vDelDayFrom
    }else     
    vDelDayUntil
  }
  
  var vOrdNos = pageParam.get("paramOrdNos").toString()  
  var vSuppNos = pageParam.get("paramSuppNos").toString()
  var vSuppName = pageParam.get("paramSuppName").toString()
  
  var vArtNos   = pageParam.get("paramArtNos").toString()
  var vSgNr     = pageParam.get("paramSgNr").toString()
  var vSubSysNr = pageParam.get("paramSubSysNr").toString()
  var vArtDesc  = pageParam.get("paramArtDesc").toString()
  
  ms.filterImg = if( ( vOrdNos != null && vOrdNos.trim().size > 0 ) ||
		  					( vSuppNos != null && vSuppNos.trim().size > 0 ) ||
		  					( vSuppName != null && vSuppName.trim().size > 0 ) || 
		  					( vArtNos != null && vArtNos.trim().size > 0 ) ||
		  					( vSgNr != null && vSgNr.trim().size > 0 ) ||
		  					( vSubSysNr != null && vSubSysNr.trim().size > 0 ) ||
		  					( vArtDesc != null && vArtDesc.trim().size > 0 ) 
		  						) true else false
  
  isOrdLinesVisable = isSDNew()
  puarLink.add(new MSLabel("puar", VarModel(vPuar)))
  assortmentLink.add(new MSLabel("assortment", VarModel(vAssortment)))
  
  var disTypeValue = getDisplayType
  var disOrdTypeModel = VarModel(disTypeValue)
  orderTypeLink.add(new MSLabel("ordtype", disOrdTypeModel))
  
  selStIdLink.add(new MSLabel("selStId", VarModel(vSelStIds)))
  dcLink.add(new MSLabel("dc", VarModel(vDc)))
  orderDayLink.add(new MSLabel("ordday", VarModel(vOrderDay)))
  delDayLink.add(new MSLabel("delday", VarModel(vDeliveryDay)))
  selSuppLink.add(new MSLabel("selSupp", VarModel(vSelSupp)))
  artSelectLink.add(new MSLabel("artSel", VarModel(vArtSel)))
  
  /* Add all the AjaxLink's components to the Panel */
  wmc.add(puarLink)
  wmc.add(assortmentLink)
  wmc.add(orderTypeLink)
  wmc.add(selStIdLink)
  wmc.add(dcLink)
  wmc.add(orderDayLink)
  wmc.add(delDayLink)
  wmc.add(suppWmc.add(selSuppLink))
  wmc.add(adlFilterImg)
  wmc.add(artSelectLink)
  wmc.add(artSearch)
  wmc.add(omArtSearchBtn)
  yellowPnlForm.add(wmc)
  
  def getDisplayType:String = {
    isNewDist_=(pageParam.get("paramIsNewDist"))
    var result = vOrderType
	(!isNewDist.isNull() && !isNewDist.isEmpty() && isNewDist.toBoolean()) match {
      case true =>  result = (result + ": " + ms.getKeyVal("omNew"))
      case _ => /* Nothing to do*/ 
    }
    if(STOC_DIST_TYP_UI.equals(result)) {
      result = pageParam.get("paramOrderView").toString()
    }
	result	  						  
  }

  /* This method is over ridden to set the  width and height of the modal window.*/
  override def onInitialize() {
    super.onInitialize()
    getPage().add(KeyBehavior(113, f2callbackFN))
    /* To set the initial width and height of a filter dialog */
    modal.setInitialWidth(620)
    modal.setInitialHeight(925)
    modal.setContent(modalpanel)
    add(modal)
  }
  AjaxFormValidatingBehavior.addToAllFormComponents(yellowPnlForm, "onkeyup")
}//end of class.