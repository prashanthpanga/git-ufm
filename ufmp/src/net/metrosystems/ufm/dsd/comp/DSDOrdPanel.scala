package net.metrosystems.ufm.dsd.comp

import java.lang.Override
import scala.annotation.serializable
import scala.collection.JavaConversions.bufferAsJavaList
import scala.collection.mutable.{ ListBuffer, ListMap, LinkedHashMap }
import scala.math.round
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.ajax.form.AjaxFormComponentUpdatingBehavior
import org.apache.wicket.ajax.markup.html.AjaxLink
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.markup.html.panel.Panel
import org.apache.wicket.markup.repeater.Item
import org.apache.wicket.markup.repeater.data.{ DataView, ListDataProvider }
import org.apache.wicket.model.IModel
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.RootApp
import net.metrosystems.base.web.behavior.{ TableClickSelectionBehavior, TableHighlightBehavior, setTabFocusOnLoad }
import net.metrosystems.base.web.component.label.MSLabel
import net.metrosystems.base.web.component.link.MSIndicatingAjaxLink
import net.metrosystems.base.web.component.textfield.MSRichGenTextField
import net.metrosystems.base.web.component.util.MSCompSettings
import net.metrosystems.base.web.component.wmc.RowWMC
import net.metrosystems.base.web.model.VarModel
import net.metrosystems.base.web.session.RootSession
import net.metrosystems.ufm.common.util.UFMUtils
import net.metrosystems.base.web.component.MSPagingNavigatorWithSizeControl
import net.metrosystems.ufm.dsd.DSDOrdScreen
import net.metrosystems.base.util.StateChangeType
import net.metrosystems.ufm.dsd.entity.DSDOrdEntity
import net.metrosystems.ufm.dsd.entity.DSDOrdSelFilterEntity
import org.apache.wicket.ajax.AjaxEventBehavior
import net.metrosystems.base.web.component.checkbox.MSCheckBox
import net.metrosystems.base.util.DateUtil
import org.apache.wicket.AttributeModifier
import org.apache.wicket.ajax.AbstractDefaultAjaxBehavior
import net.metrosystems.base.web.component.textfield.MSRichCurrTextField
import org.apache.wicket.util.visit.IVisitor
import net.metrosystems.base.web.component.textfield.CurrencyPatternFieldValidator
import org.apache.wicket.util.visit.IVisit
import org.apache.wicket.markup.html.panel.FeedbackPanel
import scala.collection.mutable.HashMap
import net.metrosystems.ufm.common.user.UserRole



class DSDOrdPanel(id: String, var artList: List[DSDOrdEntity],dsdFilterEty:DSDOrdSelFilterEntity, ms: DSDOrdScreen) extends Panel(id) {

  //To capture the page number of Article list data view pager 
  var currArtListPage = 1
  // Size of the page in page navigator for article list data view 
  var pageSize = 20
  var canEditOrd = false
  var tabIndex = 1
  /**Enable or Disable the order panle*/
  def isEditable = {
    canEditOrd = if (ms.buttonPanel.enableExportStatus || DateUtil.isPastDate(ms.selFLEnty.delDay) || !ms.isFullAccess) false else true
  }

  isEditable
  /**main list*/
  var masterList = ListBuffer[DSDOrdEntity]()
  /** Temp list will be used for sorting */
  var tempDsdLiBuf = ListBuffer[DSDOrdEntity]()

 
  def sortingEntities() = {
    masterList.clear()
    /**sorting the articles based on quantity*/
    val _tempQtyList = artList.filter(_._ordQty > 0).sortWith((a, b) => (a.artNr < b.artNr))
    /**sorting the articles based on article number and added the sorting article*/
    masterList.++=:(artList.filter(_._ordQty == 0).sortWith((a, b) => (a.artNr < b.artNr))).++=:(_tempQtyList)
  } //end of sortingEntities
  /**calling the sorting*/
  sortingEntities

  val abstrBehave = new AbstractDefaultAjaxBehavior() {
    override def respond(target: AjaxRequestTarget) {
      log.debug("called AbstactDefaultBehavior ... ")
      target.appendJavaScript("$('input[name=next]').click();")
    }
  }
  add(abstrBehave)

  val dsdListForm = new Form("dsdListForm")
  add(dsdListForm)
  dsdListForm.setOutputMarkupId(true)

  val mainwmc = new WebMarkupContainer("mainwmc")

  mainwmc.setOutputMarkupId(true)
  dsdListForm.add(mainwmc)
  
  val dsdmrpWmc1= new WebMarkupContainer("dsdmrpWmc") {
    override protected def onConfigure() = {
      setVisibilityAllowed(RootApp.considerMRP)
    }
  } //end of btnwmc  
  dsdmrpWmc1.setOutputMarkupId(true)
  dsdmrpWmc1.setOutputMarkupPlaceholderTag(true)
  mainwmc.add(dsdmrpWmc1)

  /**
   * This attribute holds the currently selected article for which the DC information is shown
   * By making it an attribute, it is possible to access it also in the DC or Store Panel
   */

  /**
   * Create Header List
   * The Header is created by adding AJAX Links to a WebMarkupContainer
   * Additionally we add the IDs of the Links to a ListMap
   * This ListMap is later used during the population of the data to decide if the column shall be visible or not
   * If the Header column is visible then the data column shall also be visible
   * and the other way round.
   */

  var linkMap = LinkedHashMap[String, MSIndicatingAjaxLink[String] with java.io.Serializable]();

  mainwmc add createIndicatingAjaxLink("sortgroupLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("artnoLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("varnoLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("bundleNoLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("subsysNumberLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("articleDesLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("sortTextLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("sizeTextLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("cbbLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("moqLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("ordQtyLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("ufmpriceLnk", linkMap)
  dsdmrpWmc1 add createIndicatingAjaxLink("ufmmrpLink", linkMap)
  mainwmc add createIndicatingAjaxLink("promotionLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("storeStockLnk", linkMap)

  def createIndicatingAjaxLink(id: String, linkMap: LinkedHashMap[String, MSIndicatingAjaxLink[String] with java.io.Serializable]) = {
    /**
     * The ascendingSort variable stores the sorting order and switches to the other value after a
     * sorting has been done.
     */
    var ascendingSort = true

    // A new Link is being created with the sorting mechanism inside the onClick method 
    val msiAjaxLink = new MSIndicatingAjaxLink[String](id) with java.io.Serializable {
      def onClick(target: AjaxRequestTarget) {

        /** Clear and append the existing mainPage list to temp list*/
        tempDsdLiBuf.clear(); tempDsdLiBuf.appendAll(masterList); masterList.clear()

        /** Sorting shall be done for any of the other columns First clear the current list*/

        var sortingAlg = this.getId() match {
          
          case ("sortgroupLnk") if ascendingSort => (a1: DSDOrdEntity, a2: DSDOrdEntity) => if (a1.sgNr < a2.sgNr) true else false
          case ("sortgroupLnk") => (a1: DSDOrdEntity, a2: DSDOrdEntity) => if (a1.sgNr > a2.sgNr) true else false

          case ("artnoLnk") if ascendingSort => (a1: DSDOrdEntity, a2: DSDOrdEntity) => if (a1.artNr < a2.artNr) true else false
          case ("artnoLnk") => (a1: DSDOrdEntity, a2: DSDOrdEntity) => if (a1.artNr > a2.artNr) true else false

          case ("articleDesLnk") if ascendingSort => (a1: DSDOrdEntity, a2: DSDOrdEntity) => if (a1.artDesc < a2.artDesc) true else false
          case ("articleDesLnk") => (a1: DSDOrdEntity, a2: DSDOrdEntity) => if (a1.artDesc > a2.artDesc) true else false

          case ("varnoLnk") if ascendingSort => (a1: DSDOrdEntity, a2: DSDOrdEntity) => if (a1.varNr < a2.varNr) true else false
          case ("varnoLnk") => (a1: DSDOrdEntity, a2: DSDOrdEntity) => if (a1.varNr > a2.varNr) true else false

          case ("bundleNoLnk") if ascendingSort => (a1: DSDOrdEntity, a2: DSDOrdEntity) => if (a1.gebiNr < a2.gebiNr) true else false
          case ("bundleNoLnk") => (a1: DSDOrdEntity, a2: DSDOrdEntity) => if (a1.gebiNr > a2.gebiNr) true else false
          
          case ("sortTextLnk") if ascendingSort => (a1: DSDOrdEntity, a2: DSDOrdEntity) => {
            if (a1.sortText == null) true else if (a2.sortText == null) false else if (a1.sortText < a2.sortText) true else false
          }
          case ("sortTextLnk") => (a1: DSDOrdEntity, a2: DSDOrdEntity) => {
            if (a1.sortText == null) false else if (a2.sortText == null) true else if (a1.sortText > a2.sortText) true else false
          }
          
          case ("sizeTextLnk") if ascendingSort => (a1: DSDOrdEntity, a2: DSDOrdEntity) => {
            if (a1.sizeText == null) true else if (a2.sizeText == null) false else if (a1.sizeText < a2.sizeText) true else false
          }
          case ("sizeTextLnk") => (a1: DSDOrdEntity, a2: DSDOrdEntity) => {
            if (a1.sizeText == null) false else if (a2.sizeText == null) true else if (a1.sizeText > a2.sizeText) true else false
          } 
          
          case ("cbbLnk") if ascendingSort => (a1: DSDOrdEntity, a2: DSDOrdEntity) => if (a1.cbb < a2.cbb) true else false
          case ("cbbLnk") => (a1: DSDOrdEntity, a2: DSDOrdEntity) => if (a1.cbb > a2.cbb) true else false
          
          case ("subsysNumberLnk") if ascendingSort => (a1: DSDOrdEntity, a2: DSDOrdEntity) => if (a1.subSys < a2.subSys) true else false
          case ("subsysNumberLnk") => (a1: DSDOrdEntity, a2: DSDOrdEntity) => if (a1.subSys > a2.subSys) true else false

          case ("moqLnk") if ascendingSort => (a1: DSDOrdEntity, a2: DSDOrdEntity) => if (a1.moq < a2.moq) true else false
          case ("moqLnk") => (a1: DSDOrdEntity, a2: DSDOrdEntity) => if (a1.moq > a2.moq) true else false

          case ("ufmpriceLnk") if ascendingSort => (a1: DSDOrdEntity, a2: DSDOrdEntity) => if (a1.price < a2.price) true else false
          case ("ufmpriceLnk") => (a1: DSDOrdEntity, a2: DSDOrdEntity) => if (a1.price > a2.price) true else false

          case ("ordQtyLnk") if ascendingSort => (a1: DSDOrdEntity, a2: DSDOrdEntity) => if (a1.ordQty > 0) { if (a1.ordQty < a2.ordQty) true else false } else false
          case ("ordQtyLnk") => (a1: DSDOrdEntity, a2: DSDOrdEntity) => if (a1.ordQty > 0) { if (a1.ordQty > a2.ordQty) true else false } else false
          
          case ("ufmmrpLink") if ascendingSort => (a1: DSDOrdEntity, a2: DSDOrdEntity) => if (a1.mrp < a2.mrp) true else false
          case ("ufmmrpLink") => (a1: DSDOrdEntity, a2: DSDOrdEntity) => if (a1.mrp> a2.mrp) true else false

          case ("promotionLnk") if ascendingSort => (a1: DSDOrdEntity, a2: DSDOrdEntity) =>
            if (a1.promotion == null) false else if (a2.promotion == null) true else if (a1.promotion < a2.promotion) true else false
          case ("promotionLnk") => (a1: DSDOrdEntity, a2: DSDOrdEntity) =>
            if (a1.promotion == null) true else if (a2.promotion == null) false else if (a1.promotion > a2.promotion) true else false
          
          case ("storeStockLnk") if ascendingSort => (a1: DSDOrdEntity, a2: DSDOrdEntity) => if (a1.storeStock > 0) { if (a1.storeStock < a2.storeStock) true else false } else false
          case ("storeStockLnk") => (a1: DSDOrdEntity, a2: DSDOrdEntity) => if (a1.storeStock > 0) { if (a1.storeStock > a2.storeStock) true else false } else false

          case _ => (a1: DSDOrdEntity, a2: DSDOrdEntity) => true
        } //end of match

        //switch sorting order so that next time sorting will be done the other way round 
        ascendingSort = !ascendingSort
        masterList.appendAll(tempDsdLiBuf.sortWith(sortingAlg))

        // tell the AJAX request target to render the container anew 
        target.add(mainwmc)
        target.appendJavaScript("$('input[tabindex=1]').select();")
      } //end of onClick
    } //end of MSIndicatingAjaxLink
    
    //to set user preferred column in panel 
    ms.rootSession.setUserPreferedColInPanel(msiAjaxLink,id, this)

    msiAjaxLink.setOutputMarkupId(true)
    linkMap += (id -> msiAjaxLink)
    msiAjaxLink
  } //end of createIndicatingAjaxLink

  // To create the article list data view 
  var ldv = new ListDataProvider[DSDOrdEntity](masterList)

  var artListDataView = new DataView[DSDOrdEntity]("artList", ldv) {
    val serialVersionUID = 1L
    add(new setTabFocusOnLoad())

    @Override
    def populateItem(item: Item[DSDOrdEntity]) {
      //Reassign the page size, if user changes the page size 
      var isPageChanged = false
      var itemsPerPage = getItemsPerPage
      if (pageSize != itemsPerPage) {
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
      
      val dsdmrpKeyWmc1 = new WebMarkupContainer("dsdmrpKeyWmc") {
        override protected def onConfigure() = {
          setVisibilityAllowed(RootApp.considerMRP)
        }
      } //end of btnwmc  
      dsdmrpKeyWmc1.setOutputMarkupId(true)
      dsdmrpKeyWmc1.setOutputMarkupPlaceholderTag(true)
      wmc.add(dsdmrpKeyWmc1)

     
      val dsdOrdEntity = item.getModelObject()
      
      /**
       * Creating columns for the master record in the article table.
       * dummy columns are necessary, as some columns will have no values in the master record,
       * but it is needed to be able to hide and show the columns.
       */
      wmc.add(new MSLabel("sgnr", VarModel((dsdOrdEntity.sgNr) match { case "0" => "" case _ => dsdOrdEntity.sgNr })).setVisible(linkMap.get("sortgroupLnk").get.isVisible))
      wmc.add(new MSLabel("artnr", VarModel(dsdOrdEntity.artNr)).setVisible(linkMap.get("artnoLnk").get.isVisible))
      wmc.add(new MSLabel("artDesc", VarModel(if (dsdOrdEntity.artDesc == null) {
        dsdOrdEntity.artDesc = " "
      } else if (dsdOrdEntity.artDesc.size < 29) {
        dsdOrdEntity.artDesc
      } else {
        dsdOrdEntity.artDesc.substring(0, 29)
      })).setVisible(linkMap.get("articleDesLnk").get.isVisible))
      wmc.add(new MSLabel("varnr", VarModel(dsdOrdEntity.varNr)).setVisible(linkMap.get("varnoLnk").get.isVisible))
      wmc.add(new MSLabel("bundleNr", VarModel(dsdOrdEntity.gebiNr)).setVisible(linkMap.get("bundleNoLnk").get.isVisible))
      
      wmc.add(new MSLabel("sortText", VarModel(dsdOrdEntity.sortText)).setVisible(linkMap.get("sortTextLnk").get.isVisible))
      wmc.add(new MSLabel("sizeText", VarModel(dsdOrdEntity.sizeText)).setVisible(linkMap.get("sizeTextLnk").get.isVisible))
      wmc.add(new MSLabel("cbb", VarModel(dsdOrdEntity.cbb)).setVisible(linkMap.get("cbbLnk").get.isVisible))
      
      wmc.add(new MSLabel("subSys", VarModel(if(dsdOrdEntity.subSys==0)"" else dsdOrdEntity.subSys)).setVisible(linkMap.get("subsysNumberLnk").get.isVisible))
      wmc.add(new MSLabel("moq", VarModel(dsdOrdEntity.moq)).setVisible(linkMap.get("moqLnk").get.isVisible))
      wmc.add(new MSCheckBox("moqFactor", VarModel(dsdOrdEntity.factor)).setVisible(linkMap.get("moqLnk").get.isVisible))


      var ordQtyMSCSettings = (MSCompSettings(() => linkMap.get("ordQtyLnk").get.isVisible(), () => canEditOrd))
      val ordQtyTxt = textBox("ordQty", VarModel(dsdOrdEntity.ordQty, dsdOrdEntity.ordQty_=), classOf[BigDecimal], ordQtyMSCSettings, dsdOrdEntity, item)
      wmc.add(ordQtyTxt)
      
       var priMSCSettings = (MSCompSettings(() => linkMap.get("ufmpriceLnk").get.isVisible(), () => canEditOrd))
      val priceTxt = textBox("price", VarModel(dsdOrdEntity.price, dsdOrdEntity.price_=), classOf[BigDecimal], priMSCSettings, dsdOrdEntity, item)
      wmc.add(priceTxt)
      dsdmrpKeyWmc1.add(new MSLabel("mrp", VarModel(dsdOrdEntity.mrp)).setVisible(linkMap.get("ufmmrpLink").get.isVisible))
      wmc.add(new MSLabel("promotion", VarModel(dsdOrdEntity.promotion)).setVisible(linkMap.get("promotionLnk").get.isVisible))
      wmc.add(new MSLabel("storeStock", VarModel(dsdOrdEntity.storeStock)).setVisible(linkMap.get("storeStockLnk").get.isVisible))

      item add wmc
    } //end of populateItem
  } //end of art list DataView object
 /*UFM-524 Usability - Ease up screen handling by saving number of lines user-screen individual*/
  val userPreferedRows=ms.rootSession.getUserPreferedRowsInDB(this.getClass.getSimpleName)
  if(userPreferedRows!=0)pageSize=userPreferedRows
  artListDataView.setItemsPerPage(pageSize)
 
  //end of createDataView  
  mainwmc.add(artListDataView)

  mainwmc.add(new TableClickSelectionBehavior("#pageList"))
  mainwmc.add(new TableHighlightBehavior("#pageList"))
  
  

  /**
   *  This method creates an ajax enabled input field
   */
  def textBox[T](markupid: String, model: IModel[T], cls: java.lang.Class[T], settings: MSCompSettings, dsdEty: DSDOrdEntity, item: Item[DSDOrdEntity]): MSRichCurrTextField = {
    var textField:MSRichCurrTextField= null
    var default:BigDecimal=0
    var decimals = 4
    var lbUsrRoles: ListBuffer[Int] = new ListBuffer()
    var usrRole = UserRole.STORE2
    val optUsrEnty = getSession().asInstanceOf[RootSession].userRoles
        optUsrEnty.foreach(ue => lbUsrRoles.append(ue.funcID))
    if (markupid.equals("price")){
      decimals = if(RootApp.countryBasedOnDB.equalsIgnoreCase("IN"))  2 else 4 
      var updateUfmPrice=if(RootApp.updateUfmPrice(dsdFilterEty.puar).equalsIgnoreCase("1"))  {MSCompSettings(()=>true,()=>true)} else {MSCompSettings(()=>true,()=>false)}
      var hideDsdPrice=if(RootApp.hideDsdPrice.equalsIgnoreCase("J")&&lbUsrRoles.contains(UserRole.STORE2)) {MSCompSettings(()=>true,()=>false)} else {MSCompSettings(()=>true,()=>true)}
      if(RootApp.hideDsdPrice.equalsIgnoreCase("J")&&lbUsrRoles.contains(UserRole.STORE2)){
      textField= MSRichCurrTextField(markupid,VarModel(default,dsdEty.price_=) ,decimals)(hideDsdPrice)}
      else{textField= MSRichCurrTextField(markupid,VarModel(dsdEty.price, dsdEty.price_=) ,decimals)(updateUfmPrice)}
      textField.add(new AttributeModifier("tabindex", tabIndex + ""))
      textField.add(new CurrencyPatternFieldValidator())
        textField.add(new AjaxEventBehavior("onBlur") {
          def onEvent(target: AjaxRequestTarget) {
            target.getPage().visitChildren(classOf[FeedbackPanel], new IVisitor[FeedbackPanel, Void]() {
              override def component(component: FeedbackPanel, visit: IVisit[Void]) {
                if (component.isVisibleInHierarchy() && component.anyMessage()) {
                  
                 /* target.appendJavaScript(" document.activeElement.tabIndex")
                  target.appendJavaScript("document.activeElement.id")
                  */
                  target.appendJavaScript("document.activeElement.id.select();")
                  target.appendJavaScript("$(this).focus();")
                  target.add(component);
                }
              }
            })

          }
        })
    tabIndex = tabIndex+1
    }
    else if (markupid.equals("ordQty"))
    {
      textField= MSRichCurrTextField(markupid, VarModel(dsdEty.ordQty, dsdEty.ordQty_=),2)(settings)
      textField.add(new AttributeModifier("tabindex", tabIndex+ ""))
    tabIndex = tabIndex+1
    }
    
    textField.add(new AjaxFormComponentUpdatingBehavior("onchange") {
      def onUpdate(target: AjaxRequestTarget) {
        /** implementing moq factor for the entered grQty */
        if (dsdEty.factor && dsdEty.ordQty > 0) dsdEty.ordQty_=(UFMUtils.getRounded2MOQNew(dsdEty.ordQty.toFloat, dsdEty.moq, dsdEty.factor))
        else if (dsdEty.ordQty > 0 && dsdEty.ordQty < dsdEty.moq) dsdEty.ordQty_=(dsdEty.moq)
        target.add(textField);
        if (textField.getId.equals("price")) {
          if (RootApp.priceDevPercDSD.toFloat > 0) {
              var devPer = UFMUtils.getDeviationPercentage(dsdEty.mmsBubp, dsdEty.price.toFloat)
              if (devPer > RootApp.priceDevPercBuyers.toFloat) target.appendJavaScript("if(!confirm( '"+ms.getKeyValue("price_deviation", HashMap("precentage" -> RootApp.priceDevPercDSD ))+"'  )){return $('input[tabindex=" + ((item.getIndex() + 2)) + "]').select();}")
            }
          
          try {
            dsdEty.price = (dsdEty.price.setScale(decimals, scala.math.BigDecimal.RoundingMode.HALF_UP))
          } catch {
            case e: Exception => log.error("Price value formatting is failed in DSD screen, The value is : " + dsdEty.price)
          }
        }
        if(dsdEty.price<0)
        	ms.showError("ufm.dsd.panel.priceMessage.err",target);
        ms.buttonPanel.enableSaveStatus_=(true); ms.buttonPanel.enableNotifySuppStatus_=(true); ms.buttonPanel.enableSendOrdStatus_=(true); target.add(ms.buttonPanel.wmc)
        ms.removeMsg(target)
      } //end of onUpdate
    })

    if (item.getIndex() + 1 == pageSize && markupid.equals("price")) {

      val javaScript =
        " if(event.keyCode == 9){ " +
          abstrBehave.getCallbackScript() +
          " } "

      textField.add(new AttributeModifier("onkeydown", VarModel(javaScript)))
    }
    
   //QC41922: Row selection and highlighting on Tabbing through fields    
    val js = "{$('table').find('.selected').removeClass('selected');$(this).parent().parent().addClass('selected');$(this).select(); }" 
    textField.add(new AttributeModifier("onfocus", VarModel(js)))  
    
    textField
  } //end of textField


  /** Adding the article list pager */
  var artListPager = new MSPagingNavigatorWithSizeControl("pager", artListDataView, linkMap.values.toList, false,
    (c: AjaxLink[String] with java.io.Serializable) => c.getId(),
    (c: AjaxLink[String]) => c.isVisible,
    (c: AjaxLink[String], s: Boolean) =>
      {
    /* When the user changes his preferences in the column selector then capture his preferences and store in map.  
     To re render the screen with same columns when user launches the screen next time.  */
     ms.rootSession.captureAndSetUserPreferenceinMap(c,s,this)
     c.setVisible(s)
    },this.getClass.getSimpleName) {
    override protected def onAjaxEvent(target: AjaxRequestTarget): Unit = {
      super.onAjaxEvent(target)
      mainwmc.add(artListDataView)
      target add mainwmc
      // First record in the current page is treated as selected parent this is necessary to jump to first Row after changing to a new page
      target.appendJavaScript("$('input[tabindex=1]').select();")
    } //end of onAjaxEvent 
  } //end of artListPager
  mainwmc.add(artListPager)

}//end of DSDOrdPanel.