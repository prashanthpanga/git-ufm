package net.metrosystems.ufm.multisupplierassign.comp

import org.apache.wicket.model.IModel
import net.metrosystems.ufm.multisupplierassign.entity.MultiSupplierAssignEntity
import org.apache.wicket.markup.html.panel.Panel
import net.metrosystems.base.web.model.VarModel
import org.apache.wicket.markup.repeater.Item
import scala.collection.JavaConversions.bufferAsJavaList
import net.metrosystems.base.web.session.RootSession
import net.metrosystems.base.web.component.label.MSLabel
import net.metrosystems.ufm.multisupplierassign.MultiSupplierAssignScreen
import scala.collection.mutable.ListBuffer
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.markup.html.WebMarkupContainer
import scala.collection.mutable.LinkedHashMap
import org.apache.wicket.ajax.markup.html.AjaxLink
import org.apache.wicket.ajax.AjaxRequestTarget
import net.metrosystems.base.web.component.link.MSIndicatingAjaxLink
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.behavior.TableClickSelectionBehavior
import net.metrosystems.base.web.behavior.TableHighlightBehavior
import org.apache.wicket.markup.repeater.data.DataView
import org.apache.wicket.markup.repeater.data.ListDataProvider
import net.metrosystems.base.web.behavior.setTabFocusOnLoad
import net.metrosystems.base.web.component.textfield.MSRichGenTextField
import net.metrosystems.base.web.component.util.MSCompSettings
import net.metrosystems.base.web.component.wmc.RowWMC
import net.metrosystems.base.web.component.label.MSLabel
import net.metrosystems.base.web.component.link.MSAjaxLink
import net.metrosystems.base.web.component.link.MSIndicatingAjaxLink
import net.metrosystems.base.web.component.MSPagingNavigatorWithSizeControl
import org.apache.wicket.ajax.AjaxEventBehavior
import org.apache.wicket.markup.html.list.ListView
import net.metrosystems.ufm.multisupplierassign.entity.MultiSupplierEntity
import org.apache.wicket.markup.html.list.ListItem
import org.apache.wicket.AttributeModifier
import org.apache.wicket.ajax.form.AjaxFormComponentUpdatingBehavior
import org.apache.wicket.ajax.{ AbstractDefaultAjaxBehavior, AjaxRequestTarget }
import net.metrosystems.base.web.component.image.TrafficLight
import net.metrosystems.base.web.component.wmc.MSWebMarkupContainer
import org.apache.wicket.model.Model
import net.metrosystems.ufm.common.util.UFMUtils
import net.metrosystems.base.web.component.textfield.MSNumberTextField



class MultiSupplierAssignArtPanel (id: String, var masterList: ListBuffer[MultiSupplierAssignEntity],var mainPage: MultiSupplierAssignScreen) extends Panel(id){
  
  val _masterList: ListBuffer[MultiSupplierAssignEntity] = new ListBuffer()
  masterList.foreach(ele=>{
    ele.getSignalCodeForPerCentCheck()
	    if(ele.traficLightequal100 == true){
         val supWithQuantity = ele.suppList.filter(ele => ele.percentage>0.00).sortWith((x, y) => x.percentage > y.percentage) 
         val supWithOutQuantity = ele.suppList.filter(ele => ele.percentage ==0.00).sortBy(_.supNo )
         ele.suppList.clear()
         ele.suppList ++=(supWithQuantity++=supWithOutQuantity)
       }else{
        ele.suppList= ele.suppList.sortBy(_.supNo)}
  })
   masterList= masterList.sortBy { ele =>( ele.artNr,ele.varNr,ele.gebiNr,ele.dcNr)}
  _masterList.++=:(masterList.sortBy(!_.traficLightequal100==true))
  
  var maxTextFiledsPerpage=0
  
      _masterList.toList
  var pageSize = 20
  
  /** To get the max supplier list Count for text field generation*/
  var maxSupplistSuppAssignEnty=ListBuffer[MultiSupplierAssignEntity]()
  _masterList.foreach(ele=> if(maxSupplistSuppAssignEnty.isEmpty) maxSupplistSuppAssignEnty+=ele
  else if(ele.suppList.size > maxSupplistSuppAssignEnty.get(0).suppList.size)
  {
    maxSupplistSuppAssignEnty.clear()
    maxSupplistSuppAssignEnty+=ele
  })
  
  
  var index = 1
  val saArtListForm = new Form("multiSaArtListForm")
  this add (saArtListForm)
  saArtListForm.setOutputMarkupId(true)

   var selectedArticle: MultiSupplierAssignEntity = null
    var doCallNextButton = false
   /* To capture the page number of Article list data view pager */
  var currArtListPage = 1
  var selArtRow = 1
  var selectedRow: MultiSupplierAssignEntity = null
  
    /* callback Wicket from Javascript after the tab Event on last Textfield ...
     Why like that?
     Form update did not happen when SimpleAttributeModifier is called - so the value from the Textfield is not updated
     therefore in the wicketAjaxGet we pass the value of the Textfield via Javascipt as a Requestparameter and read it here.
    We only update if the new value differs from the old ones. */
  val abstrBehave = new AbstractDefaultAjaxBehavior() {
    override def respond(target: AjaxRequestTarget) {
      log.debug("called AbstactDefaultBehavior ... ")
      target.appendJavaScript("$('input[name=next]').click();")
      doCallNextButton = true
    }
  }
  this add (abstrBehave)
  
  val mainwmc = new WebMarkupContainer("mainwmc")

  saArtListForm.add(mainwmc)
  mainwmc.setOutputMarkupId(true)
  
   var linkMap = LinkedHashMap[String, AjaxLink[String] with java.io.Serializable]()
  
  mainwmc add createIndicatingAjaxLink("artNoLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("varnoLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("bundleNoLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("articleDescriptionLink", linkMap)
  mainwmc add createIndicatingAjaxLink("dcNumberLink", linkMap)
  mainwmc add createIndicatingAjaxLink("suppAssignPerCheckLnk", linkMap)


  def createIndicatingAjaxLink(id: String, linkMap: LinkedHashMap[String, AjaxLink[String] with java.io.Serializable]) = {
     /*The ascendingSort variable stores the sorting order and switches to the other value after a 
      sorting has been done. */
    var ascendingSort = true

     /*A new Link is being created with the sorting mechanism inside the onClick method */
    val msiAjaxLink = new MSIndicatingAjaxLink[String](id) with java.io.Serializable {
      def onClick(target: AjaxRequestTarget) {

       /*  Clear the master list */
        masterList.clear(); masterList.++=(_masterList.toList);
        _masterList.clear();

        
          var sortingAlg = this.getId() match {
                      
            case ("artNoLnk") if ascendingSort => (a1: MultiSupplierAssignEntity, a2: MultiSupplierAssignEntity) => if (a1.artNr < a2.artNr) true else false
            case ("artNoLnk") => (a1: MultiSupplierAssignEntity, a2: MultiSupplierAssignEntity) => if (a1.artNr > a2.artNr) true else false
           
            case ("varnoLnk") if ascendingSort => (a1: MultiSupplierAssignEntity, a2: MultiSupplierAssignEntity) => if (a1.varNr < a2.varNr) true else false
            case ("varnoLnk") => (a1: MultiSupplierAssignEntity, a2: MultiSupplierAssignEntity) => if (a1.varNr > a2.varNr) true else false
          
            case ("bundleNoLnk") if ascendingSort => (a1: MultiSupplierAssignEntity, a2: MultiSupplierAssignEntity) => if (a1.gebiNr < a2.gebiNr) true else false
            case ("bundleNoLnk") => (a1: MultiSupplierAssignEntity, a2: MultiSupplierAssignEntity) => if (a1.gebiNr > a2.gebiNr) true else false
           
            case ("articleDescriptionLink") => (a1: MultiSupplierAssignEntity, a2: MultiSupplierAssignEntity) => {
              if (a1.artDesc == null) false else if (a2.artDesc == null) true else if (a1.artDesc > a2.artDesc) true else false
            }
           
            case ("dcNumberLink") if ascendingSort => (a1: MultiSupplierAssignEntity, a2: MultiSupplierAssignEntity) => if (a1.dcNr < a2.dcNr) true else false
            case ("dcNumberLink") => (a1: MultiSupplierAssignEntity, a2: MultiSupplierAssignEntity) => if (a1.dcNr > a2.dcNr) true else false
            
            case ("suppAssignPerCheckLnk")=>(a1: MultiSupplierAssignEntity, a2: MultiSupplierAssignEntity) => true  
            
            case ("supNoLnk") => (a1: MultiSupplierAssignEntity, a2: MultiSupplierAssignEntity) => true
            
            case _ => (a1: MultiSupplierAssignEntity, a2: MultiSupplierAssignEntity) => true
          } //end of match
         

       /*  switch sorting order so that next time sorting will be done the other way round */
        ascendingSort = !ascendingSort

        /* now add/replace the data view anew and by doing this the newly created sorted list will be taken. */
                
         _masterList.appendAll(masterList.sortWith(sortingAlg))
          mainwmc.addOrReplace(artListDataView)

         /*tell the AJAX request target to render the container anew */
        target.add(mainwmc)
        //target.appendJavaScript("$('input[tabindex=1]').select();")
          target.appendJavaScript("$('input:text:visible:enabled:first').select();")
       
      } //end of onClick
    } //end of MSIndicatingAjaxLink

    //to set user preferred column in panel 
    mainPage.rootSession.setUserPreferedColInPanel(msiAjaxLink,id, this)
      
    msiAjaxLink.setOutputMarkupId(true)
    linkMap += (id -> msiAjaxLink)
    msiAjaxLink
  } //end of createIndicatingAjaxLink
  
  val suphrv = new ListView("suphrv", maxSupplistSuppAssignEnty.head.suppList) {
        def populateItem(item: ListItem[MultiSupplierEntity]) {
        val enty = item.getModelObject()
        item.add(createIndicatingAjaxLink("supNoLnk", linkMap))
      
         item.setVisible(linkMap.get("supNoLnk").get.isVisible)
      }
    }
    mainwmc.add(suphrv)  
  
   /* To create the article list data view */
  var ldv = new ListDataProvider[MultiSupplierAssignEntity](_masterList)

  var artListDataView = new DataView[MultiSupplierAssignEntity]("artList", ldv) {
      val serialVersionUID = 1L
      add(new setTabFocusOnLoad())

      @Override
      def populateItem(item: Item[MultiSupplierAssignEntity]) {
        // Reassign the page size, if user changes the page size 
        var isPageChanged = false
        var itemsPerPage = getItemsPerPage
        if (pageSize != itemsPerPage) {
          isPageChanged = true
          pageSize = itemsPerPage.toInt
        } // end of page size change check.
        
         /* To capture the selected row/object */
      item.add(new AjaxEventBehavior("onclick") {
        def onEvent(target: AjaxRequestTarget) {
          selectedArticle = item.getModelObject()
          selArtRow = item.getIndex() + 1
          
        }
      })
        val wmc = new RowWMC("wmc", item, () => {
        val absoluteIndex = _masterList.indexOf(selectedArticle)
        val relIndex = absoluteIndex % (getItemsPerPage())
        relIndex.toInt
      })
      
        wmc.setOutputMarkupId(true)
        item add wmc
      
        //** Redistributed percentage record will be displayed in red color*/  
         val suppArtEnty = item.getModelObject()
         suppArtEnty.reDiststatusCheck match {
        case 2=> wmc.add(getReDistActive2AttModifier())
       case _ => {}
      }
        wmc.setOutputMarkupId(true)
        val sqaEntity = item.getModelObject()
        maxTextFiledsPerpage += sqaEntity.suppList.filter { ele =>  ele.supNo!=0}.size
        //** Supplier percentage check */
         sqaEntity.getSignalCodeForPerCentCheck()
        val noOfTxtBoxes = sqaEntity.suppList.size
        var greenLight =MSAjaxLink("img_green_circle", (target: AjaxRequestTarget) => (), (target: AjaxRequestTarget) => ())(MSCompSettings(() => (sqaEntity.traficLightequal100 && linkMap.get("suppAssignPerCheckLnk").get.isVisible), () => true))
        greenLight.setOutputMarkupId(true)
        greenLight.setOutputMarkupPlaceholderTag(true)
        
        
        var greenLightZero =MSAjaxLink("img_green_circleWithZero", (target: AjaxRequestTarget) => (), (target: AjaxRequestTarget) => ())(MSCompSettings(() => (sqaEntity.traficLightequalsZero && linkMap.get("suppAssignPerCheckLnk").get.isVisible), () => true))
        greenLightZero.setOutputMarkupId(true)
        greenLightZero.setOutputMarkupPlaceholderTag(true)
        
        
        var redLight = MSAjaxLink("img_red_circle", (target: AjaxRequestTarget) => (), (target: AjaxRequestTarget) => ())(MSCompSettings(() => (sqaEntity.traficLightgreater100 && linkMap.get("suppAssignPerCheckLnk").get.isVisible), () => true))
        redLight.setOutputMarkupId(true)
        redLight.setOutputMarkupPlaceholderTag(true)
        var yellowLight= MSAjaxLink("img_yellow_circle", (target: AjaxRequestTarget) => (), (target: AjaxRequestTarget) => ())(MSCompSettings(() => (sqaEntity.traficLightlesser100 && linkMap.get("suppAssignPerCheckLnk").get.isVisible), () => true))
        yellowLight.setOutputMarkupId(true)
        yellowLight.setOutputMarkupPlaceholderTag(true)
       
        wmc.add(new MSLabel("artnr", VarModel(if(sqaEntity.artNr != 0)sqaEntity.artNr else "")).setVisible(linkMap.get("artNoLnk").get.isVisible))
        wmc.add(new MSLabel("varNr", VarModel(if(sqaEntity.varNr != 0)sqaEntity.varNr else "")).setVisible(linkMap.get("varnoLnk").get.isVisible))
        wmc.add(new MSLabel("gebiNr", VarModel(if(sqaEntity.gebiNr != 0)sqaEntity.gebiNr else "")).setVisible(linkMap.get("bundleNoLnk").get.isVisible))
        wmc.add(new MSLabel("articleDescription", VarModel(if(sqaEntity.artDesc != 0)sqaEntity.artDesc else "")).setVisible(linkMap.get("articleDescriptionLink").get.isVisible))
        wmc.add(new MSLabel("dcNo", VarModel(if(sqaEntity.dcNr != 0)sqaEntity.dcNr else "")).setVisible(linkMap.get("dcNumberLink").get.isVisible))
        wmc.add(greenLight)
        wmc.add(greenLightZero)
        wmc.add(yellowLight)
        wmc.add(redLight)
       // wmc.add(yellowLight)
     var sizeDiff= (maxSupplistSuppAssignEnty.head.suppList.size-noOfTxtBoxes)
     
     while(sizeDiff>=1)
     {
        val suppEnty= new MultiSupplierEntity(0,0,"",0,false)
        sqaEntity.suppList+=suppEnty
       sizeDiff=sizeDiff-1
     }
          val suprv = new ListView("suprv", sqaEntity.suppList) {
          def populateItem(item1: ListItem[MultiSupplierEntity]) {
           val supEnty = item1.getModelObject()
           val supNameWmc = MSWebMarkupContainer("suppNameWmc", supEnty.supName)
           supNameWmc.setOutputMarkupId(true)
           supNameWmc.setOutputMarkupPlaceholderTag(true) 
           val   suppNo =new MSLabel("supNum", VarModel(if(supEnty.supNo != 0)supEnty.supNo else ""))
           supNameWmc.add(suppNo)
            //textbox creation
            val txtField = textBox[Integer]("supplierPercentage", VarModel(supEnty.percentage, supEnty.percentage_=),sqaEntity,  supEnty, noOfTxtBoxes,wmc,greenLight,redLight,greenLightZero,yellowLight,item)
            txtField._1.setOutputMarkupId(true)
           
            item1.add(txtField._1)
            item1 add supNameWmc
            item.setVisible(linkMap.get("supNoLnk").get.isVisible)
          }
       }
       wmc.add(suprv)
         item add wmc
      } // end of populateItem
    } // end of art list DataView object
  /*UFM-524 Usability - Ease up screen handling by saving number of lines user-screen individual*/
  val userPreferedRows=mainPage.rootSession.getUserPreferedRowsInDB(this.getClass.getSimpleName)
  if(userPreferedRows!=0)pageSize=userPreferedRows
    artListDataView.setItemsPerPage(pageSize)
  // end of createDataView  
  mainwmc.add(artListDataView)
  // mainwmc.add(new TableClickSelectionBehavior("#pageList", "", "$(this).find('input.inputdefaultqty1').select();"))
  //  mainwmc.add(new TableClickSelectionBehavior("#pageList", "", "$(this).select();"))
  mainwmc.add(new TableClickSelectionBehavior("#pageList"))
  mainwmc.add(new TableHighlightBehavior("#pageList"))  

  
  
  /**//** Adding the article list pager *//*
*/  var artListPager = new MSPagingNavigatorWithSizeControl("pager", artListDataView, linkMap.values.toList, false,
    (c: AjaxLink[String] with java.io.Serializable) => c.getId(),
    (c: AjaxLink[String]) => c.isVisible,
    (c: AjaxLink[String], s: Boolean) => {
    /*    When the user changes his preferences in the column selector then capture his preferences and store in map.  
      To re render the screen with same columns when user launches the screen next time.  */
     mainPage.rootSession.captureAndSetUserPreferenceinMap(c,s,this)
     c.setVisible(s)
    },this.getClass.getSimpleName)  {

    override protected def onAjaxEvent(target: AjaxRequestTarget): Unit = {
      super.onAjaxEvent(target)
      //* Reintialize the maxTextFiledsPerpage and index value to zero for the next page max text field count*/
       maxTextFiledsPerpage=0 
       index=1
      doInitialize
      target add mainwmc
      // First record in the current page is treated as selected parent
      // this is necessary to jump to first Row after changing to a new page
     // target.appendJavaScript("$('input[tabindex=1]').select();")
      target.appendJavaScript("$('input:text:visible:enabled:first').select();")
    } // end of onAjaxEvent 
  
  }
  mainwmc.add(artListPager)
  artListPager.getPageable().setCurrentPage(setArtPage)
  
  /**//** To set page number based on selected article row *//*
*/  def setArtPage(): Int = {
    if(selectedArticle == null && _masterList.size > 0)selectedArticle = _masterList.head
    val index = _masterList.indexOf(selectedArticle) + 1
    currArtListPage = index > pageSize match {
      case true => if (index % pageSize == 0) (index / pageSize) - 1 else (index / pageSize)
      case false => 0
    }
    currArtListPage
  }
  
  def textBox[Integer](markupid: String, model: IModel[Integer], sqaEntity:MultiSupplierAssignEntity, suppEnty: MultiSupplierEntity, noOfTxtBoxes:Int, wmc: RowWMC[_], greenLight:MSAjaxLink[_],redLight:MSAjaxLink[_],greenLightZero:MSAjaxLink[_],yellowLight:MSAjaxLink[_],item: Item[MultiSupplierAssignEntity]): (MSNumberTextField[Integer],Int) = {
    val textField = MSNumberTextField(markupid,model)(MSCompSettings(() => true, () => (suppEnty.supNo!=0)))
    if(suppEnty.supNo!=0)
      {
      var sum=0      
      textField.add(new AttributeModifier("tabindex", (index) + ""))
      suppEnty.tabIndexValue=index
      index=index+1
        }
        textField.setOutputMarkupId(true)
        textField.setEnabled(if(suppEnty.supNo!=0) true else false)
         textField.add(new AjaxFormComponentUpdatingBehavior("onchange") {
          
              def onUpdate(target: AjaxRequestTarget) {
                var sum=0
                if(suppEnty.percentage==null)suppEnty.percentage=0
                sqaEntity.getSignalCodeForPerCentCheck()
                sqaEntity.suppList.foreach { ele => sum += ele.percentage.toInt }
                if(sum==100) sqaEntity.roundStatus= true else sqaEntity.roundStatus= false
                sqaEntity.stateChange=true
                suppEnty.updateStatus=true
               target.add(textField)
              
              /* To set the save button enable status */
                  mainPage.buttonPanel.setSaveBtnStatus(true, target)
             
              target.add(greenLight)
              target.add(redLight)
              target.add(yellowLight)
              target.add(greenLightZero)
               } 
              //target.appendJavaScript("$('input[tabindex="+ ((suppEnty.tabIndexValue)+1) +"]').select();")
              //end of onUpdate
            })
    
            
            if (item.getIndex() + 1 == pageSize ) {
              
            }
     if (item.getIndex() + 1 == pageSize ) {
      val javaScript =
        " if(event.keyCode == 9){ " +
          abstrBehave.getCallbackScript() +
          " } "
    if(suppEnty.tabIndexValue==maxTextFiledsPerpage) textField.add(new AttributeModifier("onkeydown", VarModel(javaScript)))
    }

    //QC41922: Row selection and highlighting on Tabbing through fields    
    val js = "{$('table').find('.selected').removeClass('selected');$(this).parent().parent().addClass('selected');$(this).select(); }" 
    textField.add(new AttributeModifier("onfocus", VarModel(js))) 
    
       
       (textField, index)
  } //end of textBox
     
   def getSumOfPercentage(ele:MultiSupplierAssignEntity):Int={
       var sum=0
     ele.suppList.foreach({ele=>
     sum += ele.percentage.toInt
      })
   sum
   }
   
   /**
   * To set the red color font to Redistributed percentage row.
   */
  def getReDistActive2AttModifier(): AttributeModifier = {
    var style = "background-color: #ff1000"
    new AttributeModifier("style", new Model[String](style))
  }
   
/* *//**
  * For any initialization operations.
  *//*
*/  def doInitialize = {
      (_masterList.size > 0) match {
      case true => selectedArticle = _masterList.head 
      case _ => /* Nothing to do */
    }
  } // end of doInitialize
}//end of MultiSupplierAssignArtPanel