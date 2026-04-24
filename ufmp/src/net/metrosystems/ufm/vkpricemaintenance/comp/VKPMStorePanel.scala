package net.metrosystems.ufm.vkpricemaintenance.comp

import scala.collection.JavaConversions.bufferAsJavaList
import scala.collection.mutable.{ LinkedHashMap, ListBuffer }
import org.apache.wicket.ajax.{ AjaxRequestTarget, AbstractDefaultAjaxBehavior }
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.markup.html.panel.Panel
import org.apache.wicket.markup.repeater.Item
import org.apache.wicket.markup.repeater.data.{ DataView, ListDataProvider }
import net.metrosystems.base.web.behavior.setTabFocusOnLoad
import net.metrosystems.base.web.component.label.MSLabel
import net.metrosystems.base.web.component.link.{ MSIndicatingAjaxLink, MSAjaxLink, MSAjaxSubmitLink }
import net.metrosystems.base.web.component.wmc.RowWMC
import net.metrosystems.ufm.vkpricemaintenance.VKPMScreen
import net.metrosystems.base.web.model.VarModel
import org.apache.wicket.extensions.ajax.markup.html.modal.ModalWindow
import net.metrosystems.base.web.component.textfield.MSRichGenTextField
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.behavior.{ TableHighlightBehavior, TableClickSelectionBehavior }
import net.metrosystems.ufm.vkpricemaintenance.entity.{ VKPMStoreEntity, VKPMDCEntity, VKPMArticleEntity }
import net.metrosystems.base.web.component.textfield.MSRichFloatTextField
import org.apache.wicket.model.IModel
import net.metrosystems.base.web.component.util.MSCompSettings
import org.apache.wicket.AttributeModifier
import org.apache.wicket.ajax.form.AjaxFormComponentUpdatingBehavior
import net.metrosystems.ufm.common.util.UFMUtils
import net.metrosystems.base.util.StateChangeType
import org.apache.wicket.ajax.markup.html.AjaxLink
import net.metrosystems.base.web.component.MSPagingNavigatorWithSizeControl
import org.apache.wicket.markup.ComponentTag
import org.apache.wicket.model.Model
import net.metrosystems.base.web.component.textfield.FloatModel
import net.metrosystems.base.web.RootAppConstants
import net.metrosystems.base.web.component.textfield.MSRichDateTextField
import net.metrosystems.base.util.DateUtil

class VKPMStorePanel(modalWindow: ModalWindow, id: String, vkpmArtEntity: VKPMArticleEntity, vkpmdcEntity: VKPMDCEntity, ms: VKPMScreen) extends Panel(id) {

  // Size of the page in page navigator for article list data view
  var pageSize = 20
  var tabIndex = 1000
  var selectedArticle: VKPMStoreEntity = null
  /* Used in store panel, to display article and dc Info .*/
  var storeArtTile = ""

  val emptyStr = " "

  /** main Lit */
  var masterList = ListBuffer[VKPMStoreEntity]()
  /** Temp list will be used for sorting */
  var tempVKPMLiBuf = ListBuffer[VKPMStoreEntity]()

  var tempStoreEnty = UFMUtils.deepCopy(vkpmdcEntity.storeList)
  masterList ++= (vkpmdcEntity.storeList.sortBy(_.sid))

  /* Variables which will be used in store panel functionality like, 
   * next and previous store view navigation*/
  var currArtIndex = -1

  /**
   * Create Form component and all other components
   * to the form
   */
  val vkpmStoreForm = new Form("vkpmStoreForm")
  vkpmStoreForm.setOutputMarkupId(true)
  add(vkpmStoreForm)

  val mainwmc = new WebMarkupContainer("mainwmc")
  mainwmc.setOutputMarkupId(true)
  vkpmStoreForm.add(mainwmc)

  val abstrBehave = new AbstractDefaultAjaxBehavior() {
    override def respond(target: AjaxRequestTarget) {
      log.debug("called AbstactDefaultBehavior ... ")
      target.appendJavaScript("$('input[name=next]').click();") 
      //target.appendJavaScript("$('input:text:visible:enabled:first').select();")
    }
  }
  this.add(abstrBehave)

  storeArtTile = setArticleTitleInfo(vkpmdcEntity)

  def setArticleTitleInfo(artEnt: VKPMDCEntity): String = {
    if (vkpmdcEntity != null) {

      storeArtTile = (ms.getKeyVal("artInfoArticle") + emptyStr + artEnt.avg.artNo + emptyStr + ms.getKeyVal("artInfoVar") + emptyStr + artEnt.avg.varNo + emptyStr + ms.getKeyVal("artInfoBundle") +
        emptyStr + artEnt.avg.gebNo + emptyStr + ms.getKeyVal("artInfoSalesBundle") + emptyStr + artEnt.vkGebiNr + emptyStr + ms.getKeyVal("artInfoDC") + artEnt.dcnr)
    }
    storeArtTile
  }

  /* Set the article title info, by fetching from asartlist panel, dynamically */
  val articleInfo = new MSLabel("articleInfo", VarModel(storeArtTile))
  articleInfo.setOutputMarkupId(true)
  vkpmStoreForm.add(articleInfo)

  /**
   * Create Header List
   * The Header is created by adding AJAX Links to a WebMarkupContainer
   * Additionally we add the IDs of the Links to a ListMap
   * This ListMap is later used during the population of the data to decide if the column shall be visible or not
   * If the Header column is visible then the data column shall also be visible
   * and the other way round.
   */

  var linkMap = LinkedHashMap[String, MSIndicatingAjaxLink[String] with java.io.Serializable]()

  mainwmc add createIndicatingAjaxLink("sidLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("sNameLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("avbpLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("logcostLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("weightedratioLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("avnnekLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("nnbpLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("marginLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("todaynspLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("currnspLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("nspLnk", linkMap)//
  mainwmc add createIndicatingAjaxLink("storeValidToLnk", linkMap)
  def createIndicatingAjaxLink(id: String, linkMap: LinkedHashMap[String, MSIndicatingAjaxLink[String] with java.io.Serializable]) = {
    /**
     * The ascendingSort variable stores the sorting order and switches to the other value after a
     * sorting has been done.
     */

    var ascendingSort = true

    val msiAjaxLink = new MSIndicatingAjaxLink[String](id) with java.io.Serializable {
      def onClick(target: AjaxRequestTarget) {
        /** Clear and append the existing mainPage list to temp list*/
        tempVKPMLiBuf.clear(); tempVKPMLiBuf.appendAll(masterList); masterList.clear()

        /** Sorting shall be done for any of the other columns First clear the current list*/
        var sortingAlg = this.getId() match {

          case ("sidLnk") if ascendingSort => (a1: VKPMStoreEntity, a2: VKPMStoreEntity) => if (a1.sid < a2.sid) true else false
          case ("sidLnk") => (a1: VKPMStoreEntity, a2: VKPMStoreEntity) => if (a1.sid > a2.sid) true else false
		
		  case ("sNameLnk") if ascendingSort => (a1: VKPMStoreEntity, a2: VKPMStoreEntity) => if (a1.sname < a2.sname) true else false
          case ("sNameLnk") => (a1: VKPMStoreEntity, a2: VKPMStoreEntity) => if (a1.sname > a2.sname) true else false
		
          case ("avbpLnk") if ascendingSort => (a1: VKPMStoreEntity, a2: VKPMStoreEntity) => if (a1.avbp < a2.avbp) true else false
          case ("avbpLnk") => (a1: VKPMStoreEntity, a2: VKPMStoreEntity) => if (a1.avbp > a2.avbp) true else false

          case ("logcostLnk") if ascendingSort => (a1: VKPMStoreEntity, a2: VKPMStoreEntity) => if (a1.logCost < a2.logCost) true else false
          case ("logcostLnk") => (a1: VKPMStoreEntity, a2: VKPMStoreEntity) => if (a1.logCost > a2.logCost) true else false
          
          case ("weightedratioLnk") if ascendingSort => (a1: VKPMStoreEntity, a2: VKPMStoreEntity) => if (a1.weightedRatio < a2.weightedRatio) true else false
          case ("weightedratioLnk") => (a1: VKPMStoreEntity, a2: VKPMStoreEntity) => if (a1.weightedRatio > a2.weightedRatio) true else false
            
          case ("avnnekLnk") if ascendingSort => (a1: VKPMStoreEntity, a2: VKPMStoreEntity) => if (a1.avnnek < a2.avnnek) true else false
          case ("avnnekLnk") => (a1: VKPMStoreEntity, a2: VKPMStoreEntity) => if (a1.avnnek > a2.avnnek) true else false

          case ("nnbpLnk") if ascendingSort => (a1: VKPMStoreEntity, a2: VKPMStoreEntity) => if (a1.nnbp < a2.nnbp) true else false
          case ("nnbpLnk") => (a1: VKPMStoreEntity, a2: VKPMStoreEntity) => if (a1.nnbp > a2.nnbp) true else false

          case ("marginLnk") if ascendingSort => (a1: VKPMStoreEntity, a2: VKPMStoreEntity) => if (a1.margin < a2.margin) true else false
          case ("marginLnk") => (a1: VKPMStoreEntity, a2: VKPMStoreEntity) => if (a1.margin > a2.margin) true else false
          
          case ("todaynspLnk") if ascendingSort => (a1: VKPMStoreEntity, a2: VKPMStoreEntity) => if (a1.todayNSP < a2.todayNSP) true else false
          case ("todaynspLnk") => (a1: VKPMStoreEntity, a2: VKPMStoreEntity) => if (a1.todayNSP > a2.todayNSP) true else false

          case ("currnspLnk") if ascendingSort => (a1: VKPMStoreEntity, a2: VKPMStoreEntity) => if (a1.currNSP < a2.currNSP) true else false
          case ("currnspLnk") => (a1: VKPMStoreEntity, a2: VKPMStoreEntity) => if (a1.currNSP > a2.currNSP) true else false

          case ("nspLnk") if ascendingSort => (a1: VKPMStoreEntity, a2: VKPMStoreEntity) => if (a1.nsp < a2.nsp) true else false
          case ("nspLnk") => (a1: VKPMStoreEntity, a2: VKPMStoreEntity) => if (a1.nsp > a2.nsp) true else false
          
          case ("storeValidToLnk") if ascendingSort => (a1: VKPMStoreEntity, a2: VKPMStoreEntity) => a1.storeValidTill.after(a2.storeValidTill)
          case ("storeValidToLnk") => (a1: VKPMStoreEntity, a2: VKPMStoreEntity) => a2.storeValidTill.after(a1.storeValidTill)

          case _ => (a1: VKPMStoreEntity, a2: VKPMStoreEntity) => true
        } // end of match

        //switch sorting order so that next time sorting will be done the other way round 
        ascendingSort = !ascendingSort
        masterList.appendAll(tempVKPMLiBuf.sortWith(sortingAlg))

        // tell the AJAX request target to render the container anew 
        target.add(mainwmc)
        target.appendJavaScript("$('input:text:visible:enabled:first').select();")
        //target.appendJavaScript("$('input[tabindex=1]').select();")
      } // end of onclick()

    } // end of MSIndicatingAjaxLink

    //to set user preferred column in pop-up
    ms.rootSession.setUserPreferedColInPanel(msiAjaxLink, id, this)

    msiAjaxLink.setOutputMarkupId(true)
    linkMap += (id -> msiAjaxLink)
    msiAjaxLink
  } // end of createIndicatingAjaxLink

  // To create the article list data view 
  var ldv = new ListDataProvider[VKPMStoreEntity](masterList)

  var artListDataView = new DataView[VKPMStoreEntity]("artList", ldv) {

    val serialVersionUID = 1L
    add(new setTabFocusOnLoad())
    @Override
    def populateItem(item: Item[VKPMStoreEntity]) {
      //Reassign the page size, if user changes the page size 

      var isPageChanged = false
      var itemsPerPage = getItemsPerPage

      if (pageSize != itemsPerPage) {
        //tabIndex = 1
        isPageChanged = true
        pageSize = itemsPerPage.toInt
      } //end of page size change check.

      /**
       * This WebMarkupContainer will hold a master record and all of the detail records
       * this is necessary if one needs to do something which shall effect a master record
       * and all its detail records e.g. even/odd colorscheme
       */
      val wmc = new RowWMC("wmc", item)
      wmc.setOutputMarkupId(true)
      item add wmc

      val vkpmStoreEntity = item.getModelObject()

      /**
       * Creating columns for the master record in the article table.
       * dummy columns are necessary, as some columns will have no values in the master record,
       * but it is needed to be able to hide and show the columns.
       */

      wmc.add(new MSLabel("sid", VarModel(vkpmStoreEntity.sid)).setVisible(linkMap.get("sidLnk").get.isVisible))
	  wmc.add(new MSLabel("sname", VarModel(vkpmStoreEntity.sname)).setVisible(linkMap.get("sNameLnk").get.isVisible))
      wmc.add(new MSLabel("avbpnr", VarModel(vkpmStoreEntity.avbp)).setVisible(linkMap.get("avbpLnk").get.isVisible))
      wmc.add(new MSLabel("logcostnr", VarModel(vkpmStoreEntity.logCost)).setVisible(linkMap.get("logcostLnk").get.isVisible))
      wmc.add(new MSLabel("weightedratio", VarModel(vkpmStoreEntity.weightedRatio)).setVisible(linkMap.get("weightedratioLnk").get.isVisible))
      /*avnnek = avbp * weightedratio + logcost 
       * avnnek value calculated at database level there just multiplying avbp * weightedraio
       * here we are adding logcost*/
      wmc.add(new MSLabel("avnnek", VarModel(vkpmStoreEntity.avnnek + vkpmStoreEntity.logCost)).setVisible(linkMap.get("avnnekLnk").get.isVisible))
      wmc.add(new MSLabel("nnbpnr", VarModel(vkpmStoreEntity.nnbp)).setVisible(linkMap.get("nnbpLnk").get.isVisible))
      var marginSettings = MSCompSettings(() => linkMap.get("marginLnk").get.isVisible, () => !(vkpmStoreEntity.status == RootAppConstants.STATUS_EPR || vkpmStoreEntity.status == RootAppConstants.STATUS_ERR))
      var nspSettings = MSCompSettings(() => linkMap.get("nspLnk").get.isVisible, () => !(vkpmStoreEntity.status ==RootAppConstants.STATUS_EPR || vkpmStoreEntity.status ==RootAppConstants.STATUS_ERR))
      
      val txtMarginnr = textBox("marginnr", VarModel(vkpmStoreEntity.margin, vkpmStoreEntity.margin_=), 2, marginSettings, vkpmdcEntity, item, wmc).add(getColorCode(vkpmStoreEntity.margin))
      txtMarginnr.setOutputMarkupId(true)
      txtMarginnr.setOutputMarkupPlaceholderTag(true)
      wmc.add(txtMarginnr)
      
       val txtnsp = textBox("nsp", VarModel(vkpmStoreEntity.nsp, vkpmStoreEntity.nsp_=), 2, nspSettings, vkpmdcEntity, item, wmc)
       txtnsp.setOutputMarkupId(true)
       txtnsp.setOutputMarkupPlaceholderTag(true)
       wmc.add(txtnsp)  
      wmc.add(new MSLabel("todaynsp", VarModel(vkpmStoreEntity.todayNSP)).setVisible(linkMap.get("todaynspLnk").get.isVisible))
      wmc.add(new MSLabel("currnsp", VarModel(vkpmStoreEntity.currNSP)).setVisible(linkMap.get("currnspLnk").get.isVisible))
       val storeValidTill = MSRichDateTextField("storeValidTillDatetxt", VarModel(vkpmStoreEntity.storeValidTill, vkpmStoreEntity.storeValidTill_=))(MSCompSettings(() => linkMap.get("storeValidToLnk").get.isVisible, () => !(vkpmStoreEntity.status == RootAppConstants.STATUS_EPR || vkpmStoreEntity.status == RootAppConstants.STATUS_ERR)))
       wmc.add(storeValidTill)
        var prevoiusValue4StoreValid = VarModel(storeValidTill.getModel.getObject).getPreviousObject
        storeValidTill.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    override def onUpdate(target: AjaxRequestTarget) {   
      
      if (vkpmStoreEntity.storeValidTill.before(new java.util.Date)) {
               vkpmStoreEntity.storeValidTill_=(prevoiusValue4StoreValid)
            } 
      
     val minimmumDate= vkpmdcEntity.storeList.map(_.storeValidTill).min
       
     vkpmdcEntity.dcValidTill_=(minimmumDate)
  
     
     val minimumArtDate=vkpmArtEntity.dcList.map(_.dcValidTill).min
     vkpmArtEntity.validTill_=(minimumArtDate)
     target.add(storeValidTill)
     target add vkpmArtEntity.artlevelMarginnr
     target add vkpmArtEntity.artlevelNsp
     target add vkpmArtEntity.artlevelValidtill
     vkpmArtEntity.dcList.foreach { x => target add x.dclevelNsp }
     vkpmArtEntity.dcList.foreach { x => target add x.dclevelMarginnr }
     vkpmArtEntity.dcList.foreach { x => target add x.dclevelValidtill }
     
    }
  })

       
      item add wmc
    } //end of populateItem

  } //end of art list DataView object
  /*UFM-524 Usability - Ease up screen handling by saving number of lines user-screen individual*/
  val userPreferedRows=ms.rootSession.getUserPreferedRowsInDB(this.getClass.getSimpleName)
if(userPreferedRows!=0)pageSize=userPreferedRows
  artListDataView.setItemsPerPage(pageSize)

  mainwmc.add(artListDataView)
  mainwmc.add(new TableClickSelectionBehavior("#pageList"))
  mainwmc.add(new TableHighlightBehavior("#pageList"))

  def textBox(markupid: String, model: IModel[Float], scale: Int, settings: MSCompSettings,
              vkpmDcEnty: VKPMDCEntity, item: Item[VKPMStoreEntity], wmc: RowWMC[_]): MSRichGenTextField[_] = {
    var textField:  MSRichGenTextField[_] = null
    if (markupid.equals("marginnr")) {
      textField = MSRichGenTextField(markupid, FloatModel(model, scale))(settings)
      textField.add(new AttributeModifier("tabindex", tabIndex + ""))
      tabIndex += 1

    } else if (markupid.equals("nsp")) {
      textField = MSRichFloatTextField(markupid, model, scale)(settings)
      textField.add(new AttributeModifier("tabindex", tabIndex + ""))
      tabIndex += 1
    }

    textField.add(new AjaxFormComponentUpdatingBehavior("onchange") {
      def onUpdate(target: AjaxRequestTarget) {
        val stEntity = item.getModelObject()
        markupid match {
          case "marginnr" => {
            stEntity.getNSP;
            target add (wmc.get("nsp"))
            target add (wmc.get("marginnr").add(getColorCode(stEntity.margin)))
            
          }
          case "nsp" => {
            stEntity.getMargin;
            target add (wmc.get("marginnr").add(getColorCode(stEntity.margin)))
            target add (wmc.get("nsp"))
            //target add wmc
          }
          case _ => {}
        }
        
      }
    })
    
     if (item.getIndex() + 1 == pageSize && markupid.equals("nsp")) {
      val javaScript =
        "if(event.keyCode == 9){ " +
            abstrBehave.getCallbackScript() +
          "}"

     textField.add(new AttributeModifier("onkeydown", VarModel(javaScript)))
    }
    
    // Row selection and highlighting on Tabbing through fields 
    val js = "{$('table').find('.selected').removeClass('selected');$(this).parent().parent().parent().addClass('selected');$(this).select(); }" 
    textField.add(new AttributeModifier("onfocus", VarModel(js)))    

    textField

  }
  
   /**
   * To Get Color Code Based On Margin Value In Store Level
   */
  def getColorCode(margin: Float) = {
    (margin < 0) match {
      case true => getRedAttModifier
      case _   => getBlackAttModifier
    }
  } //end of getColorCode()


  /**
   * To set the black color font.
   */
  def getBlackAttModifier(): AttributeModifier = {
    var style = "color:black;"
    return new AttributeModifier("style", new Model[String](style))
  } //end of getBlackAttModifier

  /**
   * To set the red color font.
   */
  def getRedAttModifier(): AttributeModifier = {
    var style="background-color:#FCB9B9; color:Red;"
    return new AttributeModifier("style", new Model[String](style))
  } //end of getRedAttModifier

  /**
   * For any initialization operations.
   */
 /* def doInitialize = {
    try {
      if (masterList.size > 0) {
        if (selectedArticle == null) selectedArticle = masterList.head
        currArtIndex = masterList.indexOf(selectedArticle)
      } //end of size check.

    } catch {
      case e: Exception => log.error(" Aricle list initialization failed:", e)
    }
  } *///end of doInitialize

  var artListPager = new MSPagingNavigatorWithSizeControl("pager", artListDataView, linkMap.values.toList, false,
    (c: AjaxLink[String] with java.io.Serializable) =>
      c.asInstanceOf[MSIndicatingAjaxLink[String]].getMarkup().get(2).asInstanceOf[ComponentTag].getAttribute("key"),
    (c: AjaxLink[String]) => c.isVisible,
    (c: AjaxLink[String], s: Boolean) =>
      {
        /* When the user changes his preferences in the column selector then capture his preferences and store in map.  
    To re render the screen with same columns when user launches the screen next time.   */
        ms.rootSession.captureAndSetUserPreferenceinMap(c, s, this)
        c.setVisible(s)
      },this.getClass.getSimpleName) {
    override protected def onAjaxEvent(target: AjaxRequestTarget): Unit = {
      //super.onAjaxEvent(target)
      /* Set the proper parent once the page is changed.*/
      super.onAjaxEvent(target)
      mainwmc.add(artListDataView)
      target add mainwmc
      // First record in the current page is treated as selected parent this is necessary to jump to first Row after changing to a new page
      //target.appendJavaScript("$('input[tabindex=1]').select();")
      tabIndex=1000
      target.appendJavaScript("$('input[tabindex=1000]').select();")
     // target.appendJavaScript("$('input:text:visible:enabled:first').select();")
      //doInitialize

      /*selectedArticle = masterList.isDefinedAt(artListDataView.getCurrentPage().toInt * pageSize) match {
        case true  => masterList.get(artListDataView.getCurrentPage().toInt * pageSize)
        case false => log.error("Could not get the next page article"); null
      }

      tabIndex = masterList.size + 1
      setTextFieldIndex(artListDataView.getCurrentPage().toInt)*/

      // First record in the current page is treated as selected parent
      // this is necessary to jump to first Row after changing to a new page
      //target.appendJavaScript("$('input[tabindex=0]').select();")
    } //end of onAjaxEvent 

  };

  mainwmc.add(artListPager)

 /* def setTextFieldIndex(currPageNo: Int, modifiedPageSize: Int = pageSize, refArtIndex: Int = masterList.indexOf(selectedArticle)) = {
    val tmpRefArt = refArtIndex == masterList.indexOf(selectedArticle) match {
      case true  => currPageNo * modifiedPageSize
      case false => refArtIndex
    }
    if (masterList.size > 0) {
      val endIndex = (masterList.size >= (currPageNo + 1) * modifiedPageSize) match {
        case true  => (tmpRefArt + modifiedPageSize - 1)
        case false => (masterList.size % modifiedPageSize - 1)
      }

    }
  }*/

  /** OK button of a dialog */
  var okSubmitLink = MSAjaxSubmitLink("ok", vkpmStoreForm,
    /**
     * if no Values are transfered, check if form processing was done -
     * and have in Mind that F7/F8 use AJAX  (no form processing by default!)
     */

    (target: AjaxRequestTarget, form: Form[_]) => {
      vkpmArtEntity.evaluteArtEntity(isMargenCalReq = true)
      if (masterList.filter(_.changeType == StateChangeType.UPDATE).size > 0) {
        vkpmdcEntity.setChangeType(StateChangeType.UPDATE)
        ms.vkpmArtPanel.mainwmc.setEnabled(true)
        target add vkpmArtEntity.artlevelMarginnr.add(getColorCode(vkpmArtEntity.margin))
        target add vkpmArtEntity.artlevelNsp
        target add vkpmArtEntity.artlevelValidtill
        vkpmArtEntity.dcList.foreach { x => target add x.dclevelNsp }
        vkpmArtEntity.dcList.foreach { x => target add x.dclevelMarginnr.add(getColorCode(x.margin)) }
        vkpmArtEntity.dcList.foreach { x => target add x.dclevelValidtill }
        ms.buttonPanel.setSaveButtonStatus(true, target)
        ms.buttonPanel.setExportButtonStatus(true, target)
         val selectedArt="dc"+vkpmArtEntity.artNr.toString()+vkpmArtEntity.varNr.toString()+vkpmArtEntity.gebiNr.toString()+vkpmArtEntity.vkGebiNr.toString()
        target.appendJavaScript("$('."+selectedArt+"').removeClass('dontShowDC').addClass('showDC');$('."+selectedArt+"').closest('tr').nextAll('tr:even').removeClass('odd').removeClass('even').addClass('even');$('."+selectedArt+"').closest('tr').nextAll('tr:odd').removeClass('odd').removeClass('even').addClass('odd');$('."+selectedArt+"').closest('tr').nextAll('tr').addClass('showAllOrders').removeClass('dontShowAllOrders');$('."+selectedArt+" .arrow1').removeClass('arrow').addClass('arrow-down');")
          target.appendJavaScript("$('table').find('.selected').removeClass('selected');$('."+selectedArt+"').closest('tr').addClass('selected')")
      }
      modalWindow.close(target)
    },
    (target: AjaxRequestTarget, form: Form[_]) => {})

  mainwmc.add(okSubmitLink)

  /** Cancel button of a dialog */
  val lnk = MSAjaxLink("cancel",
    (target: AjaxRequestTarget) => {
      onAbort(target)
    },
    (target: AjaxRequestTarget) => {
      onAbort(target)
    })
  mainwmc.add(lnk)

  /**
   * Will respond for dialog abort.
   */
  def onAbort = (target: AjaxRequestTarget) => {
    log.trace("...called onAbort")
    vkpmdcEntity.storeList.clear
    vkpmdcEntity.storeList.++=(tempStoreEnty)
    modalWindow.close(target)
  } //end of onAbort

}