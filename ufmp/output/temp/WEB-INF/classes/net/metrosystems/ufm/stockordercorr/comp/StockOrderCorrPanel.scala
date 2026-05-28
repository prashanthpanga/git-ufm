package net.metrosystems.ufm.stockordercorr.comp

import java.lang.Override
import scala.annotation.serializable
import scala.collection.JavaConversions.bufferAsJavaList
import scala.collection.mutable.{ListBuffer, ListMap,LinkedHashMap}
import scala.math.round
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.ajax.form.AjaxFormComponentUpdatingBehavior
import org.apache.wicket.ajax.markup.html.AjaxLink
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.markup.html.form.{CheckBox, Form}
import org.apache.wicket.markup.html.panel.Panel
import org.apache.wicket.markup.repeater.Item
import org.apache.wicket.markup.repeater.data.{DataView, ListDataProvider}
import org.apache.wicket.model.IModel
import org.apache.wicket.util.convert.converter.FloatConverter
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.RootApp
import net.metrosystems.base.web.behavior.{TableClickSelectionBehavior, TableHighlightBehavior, setTabFocusOnLoad}
import net.metrosystems.base.web.component.label.{MSCurrencyLabel, MSLabel}
import net.metrosystems.base.web.component.link.MSIndicatingAjaxLink
import net.metrosystems.base.web.component.textfield.MSRichGenTextField
import net.metrosystems.base.web.component.util.MSCompSettings
import net.metrosystems.base.web.component.wmc.RowWMC
import net.metrosystems.base.web.model.VarModel
import net.metrosystems.base.web.session.RootSession
import net.metrosystems.ufm.common.util.UFMUtils
import net.metrosystems.ufm.stockordercorr.StockOrderCorrScreen
import net.metrosystems.ufm.stockordercorr.entity.StkOrdCorrArticleEntity
import net.metrosystems.base.web.component.MSPagingNavigatorWithSizeControl

/** Companion object */

/** Companion class */
class StockOrderCorrPanel(id: String, var masterList: List[StkOrdCorrArticleEntity], mainPage: StockOrderCorrScreen) extends Panel(id) {

  val emptyStr = " "
  var errorBlurCounter = 0
  var blnGREdit = false

  val locale = RootApp.getDBLocale4Number
  val floatFormatter = new FloatConverter()

  val session = getSession().asInstanceOf[RootSession]
  /* To capture the page number of Article list data view pager */
  var currArtListPage = 1
  /* Size of the page in page navigator for article list data view */
  var pageSize = 20
  val _masterList: ListBuffer[StkOrdCorrArticleEntity] = new ListBuffer()
  _masterList.++=:(masterList.sortWith((a, b) => (a.artNr < b.artNr)))

  val stkOrdCorrArtListForm = new Form("stkOrdCorrArtListForm")
  add(stkOrdCorrArtListForm)
  stkOrdCorrArtListForm.setOutputMarkupId(true)

  val mainwmc = new WebMarkupContainer("mainwmc")

  mainwmc.setOutputMarkupId(true)
  stkOrdCorrArtListForm.add(mainwmc)

  /* This attribute holds the currently selected article for which the DC information is shown
     By making it an attribute, it is possible to access it also in the DC or Store Panel */
  var selectedArticle: StkOrdCorrArticleEntity = null

  /* This will be used in store details panel */
  var storeArticleLblInfo = ""

  /* Set the initial values if required, to any variables */
  doInitialize

  /* Create Header List
   The Header is created by adding AJAX Links to a WebMarkupContainer
   Additionally we add the IDs of the Links to a ListMap
   This ListMap is later used during the population of the data to decide if the column shall be visible or not
   If the Header column is visible then the data column shall also be visible 
   and the other way round. */

  var linkMap = LinkedHashMap[String, MSIndicatingAjaxLink[String] with java.io.Serializable]();

  mainwmc add createIndicatingAjaxLink("sortgroupLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("artnoLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("varnoLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("bundleNumberLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("subsysNumberLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("articleDescriptionLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("sortTextLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("sizeTextLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("contentBuyingBundleLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("dcMoqLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("ordQtyLnk", linkMap)
  /*
   *  The Moq dc , factor labels must be replaced with  Order Factor 
   */

  //  mainwmc add createIndicatingAjaxLink("dcMoqFactorLnk", linkMap)   
  mainwmc add createIndicatingAjaxLink("grQtyLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("boxInfoLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("distQtyLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("remQtyLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("totalRemQtyLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("ordNrLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("ufmpriceLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("suppNrLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("dcNrLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("ordDayLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("delDayLnk", linkMap)

  mainwmc add createIndicatingAjaxLink("artStatusLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("promotionLnk", linkMap)


  def createIndicatingAjaxLink(id: String, linkMap: LinkedHashMap[String, MSIndicatingAjaxLink[String] with java.io.Serializable]) = {
    /* The ascendingSort variable stores the sorting order and switches to the other value after a 
      sorting has been done. */
    var ascendingSort = true

    /* A new Link is being created with the sorting mechanism inside the onClick method */
    val msiAjaxLink = new MSIndicatingAjaxLink[String](id) with java.io.Serializable {
      def onClick(target: AjaxRequestTarget) {

        /* Clear the master list */
        masterList = Nil; masterList.++=(_masterList.toList);
        _masterList.clear();

        /* prepend the newly added articles to the existing master list */
        /* _masterList.filter(_.getChangeType == StateChangeType.ADD).toList.foreach(ele => 
      	                    	           if(!masterList.contains(ele)) masterList = masterList.:::(List(ele))) */
        /* Sorting shall be done for any of the other columns 
           First clear the current list */
        /* _masterList.clear(); */

        var sortingAlg = this.getId() match {

          case ("sortgroupLnk") if ascendingSort => (a1: StkOrdCorrArticleEntity, a2: StkOrdCorrArticleEntity) => if (a1.sortGrp < a2.sortGrp) true else false
          case ("sortgroupLnk") => (a1: StkOrdCorrArticleEntity, a2: StkOrdCorrArticleEntity) => if (a1.sortGrp > a2.sortGrp) true else false
          case ("artnoLnk") if ascendingSort => (a1: StkOrdCorrArticleEntity, a2: StkOrdCorrArticleEntity) => if (a1.artNr < a2.artNr) true else false
          case ("artnoLnk") => (a1: StkOrdCorrArticleEntity, a2: StkOrdCorrArticleEntity) => if (a1.artNr > a2.artNr) true else false
          case ("varnoLnk") if ascendingSort => (a1: StkOrdCorrArticleEntity, a2: StkOrdCorrArticleEntity) => if (a1.varNr < a2.varNr) true else false
          case ("varnoLnk") => (a1: StkOrdCorrArticleEntity, a2: StkOrdCorrArticleEntity) => if (a1.varNr > a2.varNr) true else false
          case ("bundleNumberLnk") if ascendingSort => (a1: StkOrdCorrArticleEntity, a2: StkOrdCorrArticleEntity) => if (a1.gebiNr < a2.gebiNr) true else false
          case ("bundleNumberLnk") => (a1: StkOrdCorrArticleEntity, a2: StkOrdCorrArticleEntity) => if (a1.gebiNr > a2.gebiNr) true else false
          case ("subsysNumberLnk") if ascendingSort => (a1: StkOrdCorrArticleEntity, a2: StkOrdCorrArticleEntity) => if (a1.subSysNr < a2.subSysNr) true else false
          case ("subsysNumberLnk") => (a1: StkOrdCorrArticleEntity, a2: StkOrdCorrArticleEntity) => if (a1.subSysNr > a2.subSysNr) true else false

          case ("contentBuyingBundleLnk") if ascendingSort => (a1: StkOrdCorrArticleEntity, a2: StkOrdCorrArticleEntity) => if (a1.cbb < a2.cbb) true else false
          case ("contentBuyingBundleLnk") => (a1: StkOrdCorrArticleEntity, a2: StkOrdCorrArticleEntity) => if (a1.cbb > a2.cbb) true else false

          case ("articleDescriptionLnk") if ascendingSort => (a1: StkOrdCorrArticleEntity, a2: StkOrdCorrArticleEntity) => if (a1.artDesc < a2.artDesc) true else false
          case ("articleDescriptionLnk") => (a1: StkOrdCorrArticleEntity, a2: StkOrdCorrArticleEntity) => if (a1.artDesc > a2.artDesc) true else false

          case ("sortTextLnk") if ascendingSort => (a1: StkOrdCorrArticleEntity, a2: StkOrdCorrArticleEntity) => {
            if (a1.sortText == null) true else if (a2.sortText == null) false else if (a1.sortText < a2.sortText) true else false
          }
          case ("sortTextLnk") => (a1: StkOrdCorrArticleEntity, a2: StkOrdCorrArticleEntity) => {
            if (a1.sortText == null) false else if (a2.sortText == null) true else if (a1.sortText > a2.sortText) true else false
          }

          case ("sizeTextLnk") if ascendingSort => (a1: StkOrdCorrArticleEntity, a2: StkOrdCorrArticleEntity) => {
            if (a1.sizeText == null) true else if (a2.sizeText == null) false else if (a1.sizeText < a2.sizeText) true else false
          }
          case ("sizeTextLnk") => (a1: StkOrdCorrArticleEntity, a2: StkOrdCorrArticleEntity) => {
            if (a1.sizeText == null) false else if (a2.sizeText == null) true else if (a1.sizeText > a2.sizeText) true else false
          }
          
          case ("suppNrLnk") if ascendingSort => (a1: StkOrdCorrArticleEntity, a2: StkOrdCorrArticleEntity) => if (a1.suppNr < a2.suppNr) true else false
          case ("suppNrLnk") => (a1: StkOrdCorrArticleEntity, a2: StkOrdCorrArticleEntity) => if (a1.suppNr > a2.suppNr) true else false

          case ("dcNrLnk") if ascendingSort => (a1: StkOrdCorrArticleEntity, a2: StkOrdCorrArticleEntity) => if (a1.dcNr < a2.dcNr) true else false
          case ("dcNrLnk") => (a1: StkOrdCorrArticleEntity, a2: StkOrdCorrArticleEntity) => if (a1.dcNr > a2.dcNr) true else false

          case ("ordDayLnk") if ascendingSort => (a1: StkOrdCorrArticleEntity, a2: StkOrdCorrArticleEntity) => if ((a1.ordDay).before(a2.ordDay)) true else false
          case ("ordDayLnk") => (a1: StkOrdCorrArticleEntity, a2: StkOrdCorrArticleEntity) => if ((a1.ordDay).after(a2.ordDay)) true else false

          case ("delDayLnk") if ascendingSort => (a1: StkOrdCorrArticleEntity, a2: StkOrdCorrArticleEntity) => if ((a1.delDay).before(a2.delDay)) true else false
          case ("delDayLnk") => (a1: StkOrdCorrArticleEntity, a2: StkOrdCorrArticleEntity) => if ((a1.delDay).after(a2.delDay)) true else false

          case ("ordQtyLnk") if ascendingSort => (a1: StkOrdCorrArticleEntity, a2: StkOrdCorrArticleEntity) => if (a1.ordQty < a2.ordQty) true else false
          case ("ordQtyLnk") => (a1: StkOrdCorrArticleEntity, a2: StkOrdCorrArticleEntity) => if (a1.ordQty > a2.ordQty) true else false

          case ("ordNrLnk") if ascendingSort => (a1: StkOrdCorrArticleEntity, a2: StkOrdCorrArticleEntity) => if (a1.ordNr < a2.ordNr) true else false
          case ("ordNrLnk") => (a1: StkOrdCorrArticleEntity, a2: StkOrdCorrArticleEntity) => if (a1.ordNr > a2.ordNr) true else false

          case ("ufmpriceLnk") if ascendingSort => (a1: StkOrdCorrArticleEntity, a2: StkOrdCorrArticleEntity) => if (a1.price < a2.price) true else false
          case ("ufmpriceLnk") => (a1: StkOrdCorrArticleEntity, a2: StkOrdCorrArticleEntity) => if (a1.price > a2.price) true else false

          case ("dcMoqLnk") if ascendingSort => (a1: StkOrdCorrArticleEntity, a2: StkOrdCorrArticleEntity) => if (a1.dcMoq < a2.dcMoq) true else false
          case ("dcMoqLnk") => (a1: StkOrdCorrArticleEntity, a2: StkOrdCorrArticleEntity) => if (a1.dcMoq > a2.dcMoq) true else false
          /*
		   *  The Moq dc , factor labels must be replaced with  Order Factor 
		   */

          /*case ("dcMoqFactorLnk") if ascendingSort => (a1: StkOrdCorrArticleEntity, a2: StkOrdCorrArticleEntity) => if (a1.dcMoqFactor < a2.dcMoqFactor) true else false
            case ("dcMoqFactorLnk") => (a1: StkOrdCorrArticleEntity, a2: StkOrdCorrArticleEntity) => if (a1.dcMoqFactor > a2.dcMoqFactor) true else false
           */

          case ("grQtyLnk") if ascendingSort => (a1: StkOrdCorrArticleEntity, a2: StkOrdCorrArticleEntity) => if (a1.grQty.asInstanceOf[Option[Float]].getOrElse(0f) < a2.grQty.asInstanceOf[Option[Float]].getOrElse(0f)) true else false
          case ("grQtyLnk") => (a1: StkOrdCorrArticleEntity, a2: StkOrdCorrArticleEntity) => if (a1.grQty.asInstanceOf[Option[Float]].getOrElse(0f) > a2.grQty.asInstanceOf[Option[Float]].getOrElse(0f)) true else false
          
          case ("boxInfoLnk") if ascendingSort => (a1: StkOrdCorrArticleEntity, a2: StkOrdCorrArticleEntity) => if(a1.boxInfo < a2.boxInfo) true else false
          case ("boxInfoLnk") => (a1: StkOrdCorrArticleEntity, a2: StkOrdCorrArticleEntity) => if(a1.boxInfo > a2.boxInfo) true else false

          case ("distQtyLnk") if ascendingSort => (a1: StkOrdCorrArticleEntity, a2: StkOrdCorrArticleEntity) => if (a1.distQty < a2.distQty) true else false
          case ("distQtyLnk") => (a1: StkOrdCorrArticleEntity, a2: StkOrdCorrArticleEntity) => if (a1.distQty > a2.distQty) true else false

          case ("remQtyLnk") if ascendingSort => (a1: StkOrdCorrArticleEntity, a2: StkOrdCorrArticleEntity) => if (a1.remQty < a2.remQty) true else false
          case ("remQtyLnk") => (a1: StkOrdCorrArticleEntity, a2: StkOrdCorrArticleEntity) => if (a1.remQty > a2.remQty) true else false

          case ("totalRemQtyLnk") if ascendingSort => (a1: StkOrdCorrArticleEntity, a2: StkOrdCorrArticleEntity) => if (a1.totalRemQty < a2.totalRemQty) true else false
          case ("totalRemQtyLnk") => (a1: StkOrdCorrArticleEntity, a2: StkOrdCorrArticleEntity) => if (a1.totalRemQty > a2.totalRemQty) true else false

          case ("artStatusLnk") if ascendingSort => (a1: StkOrdCorrArticleEntity, a2: StkOrdCorrArticleEntity) => if (a1.artStatus < a2.artStatus) true else false
          case ("artStatusLnk") => (a1: StkOrdCorrArticleEntity, a2: StkOrdCorrArticleEntity) => if (a1.artStatus > a2.artStatus) true else false

          case ("promotionLnk") if ascendingSort => (a1: StkOrdCorrArticleEntity, a2: StkOrdCorrArticleEntity) =>
            if (a1.promotion == null) false else if (a2.promotion == null) true else if (a1.promotion < a2.promotion) true else false
          case ("promotionLnk") => (a1: StkOrdCorrArticleEntity, a2: StkOrdCorrArticleEntity) =>
            if (a1.promotion == null) true else if (a2.promotion == null) false else if (a1.promotion > a2.promotion) true else false

          case _ => (a1: StkOrdCorrArticleEntity, a2: StkOrdCorrArticleEntity) => true
        } //end of match

        /* switch sorting order so that next time sorting will be done the other way round */
        ascendingSort = !ascendingSort
        _masterList.appendAll(masterList.sortWith(sortingAlg))

        /* now add/replace the data view anew and by doing this the newly created sorted list will be taken. */
        //        mainwmc.addOrReplace(artListDataView)

        /* tell the AJAX request target to render the container anew */
        target.add(mainwmc)
        target.appendJavaScript("$('input[tabindex=1]').select();")
      } //end of onClick
    } //end of MSIndicatingAjaxLink

    
      //to set user preferred column in panel 
    mainPage.rootSession.setUserPreferedColInPanel(msiAjaxLink,id, this)
    msiAjaxLink.setOutputMarkupId(true)
    linkMap += (id -> msiAjaxLink)
    msiAjaxLink
  } //end of createIndicatingAjaxLink

  /* To create the article list data view */
  var ldv = new ListDataProvider[StkOrdCorrArticleEntity](_masterList)

  var artListDataView = new DataView[StkOrdCorrArticleEntity]("artList", ldv) {
    val serialVersionUID = 1L
    add(new setTabFocusOnLoad())

    @Override
    def populateItem(item: Item[StkOrdCorrArticleEntity]) {
      /* Reassign the page size, if user changes the page size */
      var isPageChanged = false
      var itemsPerPage = getItemsPerPage
      if (pageSize != itemsPerPage) {
        isPageChanged = true
        pageSize = itemsPerPage.toInt
      } //end of page size change check.

      /* This WebMarkupContainer will hold a master record and all of the detail records
	         this is necessary if one needs to do something which shall effect a master record 
	         and all its detail records e.g. even/odd colorscheme */
      val wmc = new RowWMC("wmc", item, () => {
        val absoluteIndex = _masterList.indexOf(selectedArticle)
        val relIndex = absoluteIndex % (getItemsPerPage())
        relIndex.toInt
      })
      wmc.setOutputMarkupId(true)
      item add wmc

      val StkOrdCorrArticleEntity = item.getModelObject()
      /* Creating columns for the master record in the article table. 
	         dummy columns are necessary, as some columns will have no values in the master record, 
	         but it is needed to be able to hide and show the columns. */
      MSLabel("sortgroup", VarModel(if(StkOrdCorrArticleEntity.sortGrp==0)"" else StkOrdCorrArticleEntity.sortGrp ), wmc) { MSCompSettings(linkMap.get("sortgroupLnk").get.isVisible) }
      wmc.add(new MSLabel("artnr", VarModel(StkOrdCorrArticleEntity.artNr)).setVisible(linkMap.get("artnoLnk").get.isVisible))
      wmc.add(new MSLabel("varnr", VarModel(StkOrdCorrArticleEntity.varNr)).setVisible(linkMap.get("varnoLnk").get.isVisible))
      wmc.add(new MSLabel("bundleNr", VarModel(StkOrdCorrArticleEntity.gebiNr)).setVisible(linkMap.get("bundleNumberLnk").get.isVisible))
      wmc.add(new MSLabel("subsysNr", VarModel(if(StkOrdCorrArticleEntity.subSysNr==0)"" else StkOrdCorrArticleEntity.subSysNr)).setVisible(linkMap.get("subsysNumberLnk").get.isVisible))
      wmc.add(new MSLabel("cbb", VarModel(StkOrdCorrArticleEntity.cbb)).setVisible(linkMap.get("contentBuyingBundleLnk").get.isVisible))

      /*
         * display article description update 29 charactors as like stock order
         */
      wmc.add(new MSLabel("artDesc", VarModel(if (StkOrdCorrArticleEntity.artDesc.size < 29) {
        StkOrdCorrArticleEntity.artDesc
      } else {
        StkOrdCorrArticleEntity.artDesc.substring(0, 29)
      })).setVisible(linkMap.get("articleDescriptionLnk").get.isVisible))

      wmc.add(new MSLabel("sortText", VarModel(StkOrdCorrArticleEntity.sortText)).setVisible(linkMap.get("sortTextLnk").get.isVisible))
      wmc.add(new MSLabel("sizeText", VarModel(StkOrdCorrArticleEntity.sizeText)).setVisible(linkMap.get("sizeTextLnk").get.isVisible))
      
      wmc.add(new MSLabel("suppNr", VarModel(StkOrdCorrArticleEntity.suppNr)).setVisible(linkMap.get("suppNrLnk").get.isVisible))
      wmc.add(new MSLabel("dcNr", VarModel(StkOrdCorrArticleEntity.dcNr)).setVisible(linkMap.get("dcNrLnk").get.isVisible))
      wmc.add(new MSLabel("ordDay", VarModel(session.dateFormat.format(StkOrdCorrArticleEntity.ordDay))).setVisible(linkMap.get("ordDayLnk").get.isVisible))
      wmc.add(new MSLabel("delDay", VarModel(session.dateFormat.format(StkOrdCorrArticleEntity.delDay))).setVisible(linkMap.get("delDayLnk").get.isVisible))
      wmc.add(new MSLabel("ordQty", VarModel(StkOrdCorrArticleEntity.ordQty)).setVisible(linkMap.get("ordQtyLnk").get.isVisible))
      wmc.add(new MSLabel("ordNr", VarModel(StkOrdCorrArticleEntity.ordNr)).setVisible(linkMap.get("ordNrLnk").get.isVisible))
      wmc.add(new MSLabel("dcMoq", VarModel(StkOrdCorrArticleEntity.dcMoq)).setVisible(linkMap.get("dcMoqLnk").get.isVisible))

      /*
		   *  The Moq dc , factor labels must be replaced with  Order Factor 
		   */
      // wmc.add(new CheckBox("dcMoqFactor", VarModel(StkOrdCorrArticleEntity.dcMoqFactor)).setVisible(linkMap.get("dcMoqFactorLnk").get.isVisible))        

      wmc.add(new CheckBox("dcMoqFactor", VarModel(StkOrdCorrArticleEntity.dcMoqFactor)).setVisible(linkMap.get("dcMoqLnk").get.isVisible))

      wmc.add(new MSCurrencyLabel("ufmprice", VarModel(StkOrdCorrArticleEntity.price)).setVisible(linkMap.get("ufmpriceLnk").get.isVisible))
      wmc.add(new MSLabel("boxInfo", VarModel( if( StkOrdCorrArticleEntity.boxInfo == -1) "" else StkOrdCorrArticleEntity.boxInfo) ).setVisible(linkMap.get("boxInfoLnk").get.isVisible))
      wmc.add(new MSLabel("distQty", VarModel(StkOrdCorrArticleEntity.distQty)).setVisible(linkMap.get("distQtyLnk").get.isVisible))
      wmc.add(new MSLabel("remQty", VarModel(StkOrdCorrArticleEntity.remQty)).setVisible(linkMap.get("remQtyLnk").get.isVisible))

      wmc.add(new MSLabel("totalRemQty", VarModel(if (StkOrdCorrArticleEntity.artStatus.equalsIgnoreCase("GRE") || StkOrdCorrArticleEntity.artStatus.equalsIgnoreCase("EXP")) StkOrdCorrArticleEntity.totalRemQty
      else null)).setVisible(linkMap.get("totalRemQtyLnk").get.isVisible))

      wmc.add(new MSLabel("promotion", VarModel(StkOrdCorrArticleEntity.promotion)).setVisible(linkMap.get("promotionLnk").get.isVisible))
      wmc.add(new MSLabel("artStatus", VarModel(StkOrdCorrArticleEntity.artStatus)).setVisible(linkMap.get("artStatusLnk").get.isVisible))

      //val txt = textBox("grQty", StkOrdCorrArticleEntity.grQty, StkOrdCorrArticleEntity.grQty_= , classOf[Float],StkOrdCorrArticleEntity)
        //var vModel = VarModel(StkOrdCorrArticleEntity.grQty, StkOrdCorrArticleEntity.grQty_=, (s: String) => UFMUtils.getFloatOption(s.toString,locale),floatFormatter,locale)

       var vModel = VarModel(StkOrdCorrArticleEntity.grQty, StkOrdCorrArticleEntity.grQty_=, (s: String) => UFMUtils.getFloatOption(s.toString, locale), (opt: Any) => {
        val f = opt match {
          case x: Float => x
          case _ => opt.asInstanceOf[Float]
        }
        floatFormatter.convertToString(f, locale)
      })

        
        var txt = createTextField("grQty", vModel,wmc)
        
      item add wmc
    } //end of populateItem
  } //end of art list DataView object
	/*UFM-524 Usability - Ease up screen handling by saving number of lines user-screen individual*/
  val userPreferedRows=mainPage.rootSession.getUserPreferedRowsInDB(this.getClass.getSimpleName)
  if(userPreferedRows!=0)pageSize=userPreferedRows
  artListDataView.setItemsPerPage(pageSize)
//  artListDataView
  //end of createDataView  
  mainwmc.add(artListDataView)

  // the second parameter ensures that onClick on the table row the input field is selected
  // if that click is on the callStorePanelLnk, a flag is set for this event, then the focus is set via this select, and in the onFocus 
  // the event for clicking on the link is handled

//  mainwmc.add(new TableClickSelectionBehavior("#pageList", "", "$(this).find('input.inputdefault').select();"))
  mainwmc.add(new TableClickSelectionBehavior("#pageList"))
  mainwmc.add(new TableHighlightBehavior("#pageList"))

  /** This method creates an ajax enabled input field */
  def createTextField[T](markupid: String, model: IModel[T], container: WebMarkupContainer): MSRichGenTextField[T] = {
    val textField = MSRichGenTextField(markupid, model,container){MSCompSettings(()=>linkMap.get("grQtyLnk").get.isVisible, ()=>blnGREdit)}


    textField.add(new AjaxFormComponentUpdatingBehavior("onchange") {
      def onUpdate(target: AjaxRequestTarget) {
        /*Enable the Save button*/
        mainPage.btnPanel.setSaveBtnStatus(true, target)

        /*
	    	   * After clarification following moq check need to be enable. 
	    	   */
        /*	    	  
	    	  
	    	  /*
	    	   * implementing moq factor for the entered grQty 
	    	   */
	    	  if (ordEnt.dcMoqFactor) {
    		  		val resultMoq= getRounded2MOQ(ordEnt.grQty,ordEnt.dcMoq,ordEnt.dcMoqFactor)
		    	     ordEnt.grQty = (resultMoq)
		    	     ordEnt.grQty_= (resultMoq)
		    	     target.add(textField)
		    	     
    		  	}else {
   						if ( ordEnt.grQty < ordEnt.dcMoq ) {
   						  ordEnt.ordQty = ordEnt.dcMoq 
   						  ordEnt.ordQty_= (ordEnt.dcMoq )
   						  target.add(textField)
   						}
   	    		}
  */

      }
    })
    
    textField
  } //end of createTextField
  /*
   * Definition of the textBox 
   */

  /*
  def textBox[T](markupid: String, getter: => T, setter: T => Unit, cls: java.lang.Class[T],ordEnt:StkOrdCorrArticleEntity): MSRichGenTextField[T] = {
        val textField = MSRichGenTextField(markupid, VarModel(getter, setter), cls)
        textField.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    	def onUpdate(target: AjaxRequestTarget) {
	    	  /*Enable the Save button*/
	    	  mainPage.btnPanel.setSaveBtnStatus(true,target)

	    	  /*
	    	   * After clarification following moq check need to be enable. 
	    	   */
	   /*	    	  
	    	  
	    	  /*
	    	   * implementing moq factor for the entered grQty 
	    	   */
	    	  if (ordEnt.dcMoqFactor) {
    		  		val resultMoq= getRounded2MOQ(ordEnt.grQty,ordEnt.dcMoq,ordEnt.dcMoqFactor)
		    	     ordEnt.grQty = (resultMoq)
		    	     ordEnt.grQty_= (resultMoq)
		    	     target.add(textField)
		    	     
    		  	}else {
   						if ( ordEnt.grQty < ordEnt.dcMoq ) {
   						  ordEnt.ordQty = ordEnt.dcMoq 
   						  ordEnt.ordQty_= (ordEnt.dcMoq )
   						  target.add(textField)
   						}
   	    		}
  */
	    	  
    		}
         })
    textField.setEnabled(blnGREdit)
    textField
  }//end of textBox  

  */

  /*
   * This method is used to get possible value w.r.t MOQ and factor  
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

  def getOneDicimal(value: Float) = {
    import scala.math._
    round(value * 10000).toFloat / 10000
  } // end of getOneDicimal       

  /**
   * Respond on button panel ArtDC view refresh button
   * To refresh/sync the data with DB, unsaved changes are lost
   */
  def doRefresh(target: AjaxRequestTarget, artList: List[StkOrdCorrArticleEntity]) {
    log.debug("Start art dc refresh")
    try {
      _masterList.clear
      _masterList.appendAll(artList.sortWith((a, b) => (a.artNr < b.artNr)))
      doInitialize
      target.add(mainwmc)
      //      target.appendJavaScript("document.getElementsByName('first')[0].click();$('input.[tabIndex=1').select();")
    } catch {
      case e: Exception => {
        log.error("Re-sync article and dc with DB is failed, reason:" ,e)
         mainPage.showErrorMsg(mainPage.getKeyVal("refreshArtDCViewFailed") + ":" + e.getMessage(), target)
      }
    } //end of try
  } //end of doRefresh

  /** Adding the article list pager */
  var artListPager = new MSPagingNavigatorWithSizeControl("pager", artListDataView, linkMap.values.toList, false,
    (c: AjaxLink[String] with java.io.Serializable) => c.getId(),
    (c: AjaxLink[String]) => c.isVisible,
    (c: AjaxLink[String], s: Boolean)=>{
      /* When the user changes his preferences in the column selector then capture his preferences and store in map.  
      To re render the screen with same columns when user launches the screen next time.   */
     mainPage.rootSession.captureAndSetUserPreferenceinMap(c,s,this)
      c.setVisible(s)
    },this.getClass.getSimpleName)  {

    override protected def onAjaxEvent(target: AjaxRequestTarget): Unit = {
      super.onAjaxEvent(target)
      /* Set the proper parent once the page is changed.*/
      //      setProperParent(true, target)
      <!-- MBO201204-->
      doInitialize
      //      mainwmc.add(artListDataView)
      target add mainwmc

      // First record in the current page is treated as selected parent
      // this is necessary to jump to first Row after changing to a new page
      target.appendJavaScript("$('input[tabindex=1]').select();")
    } //end of onAjaxEvent 
  }
  mainwmc.add(artListPager)

  /**
   * For any initialization operations.
   */
  def doInitialize = {
    try {
      if (_masterList.size > 0) {
        selectedArticle = _masterList.head
      } //end of size check.

    } catch {
      case e: Exception => log.error(" Aricle list initialization failed:" ,e)
    }
  } //end of doInitialize

  /**
   * To know whether any article is added or updated in the list
   */
  def isArtListChanged(): Boolean = {
    true
    //    _masterList.filter(artEnty => artEnty.getChangeType == StateChangeType.ADD || artEnty.isArtleUpdated()).size > 0
  }

}//end of class.