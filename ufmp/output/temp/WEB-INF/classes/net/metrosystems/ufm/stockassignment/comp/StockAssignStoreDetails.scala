package net.metrosystems.ufm.stockassignment.comp

import java.lang.Override
import scala.annotation.serializable
import scala.collection.JavaConversions.bufferAsJavaList
import scala.collection.mutable.{ListBuffer, ListMap}
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.extensions.ajax.markup.html.modal.ModalWindow
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.markup.html.panel.Panel
import org.apache.wicket.markup.repeater.Item
import org.apache.wicket.markup.repeater.data.{DataView, ListDataProvider}
import net.metrosystems.base.web.component.label.MSLabel
import net.metrosystems.base.web.component.link.MSIndicatingAjaxSortLink
import net.metrosystems.base.web.component.wmc.RowWMC
import net.metrosystems.base.web.model.VarModel
import net.metrosystems.ufm.stockassignment.entity.{StockAssignStoreDetailsEntity, StockAssignStoreEntity, StockAssignStoreGlue}
import org.apache.wicket.ajax.markup.html.AjaxLink
//import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.util.UFMLogger
import StockAssignStoreDetails.log 

object StockAssignStoreDetails {
	val log = UFMLogger.namedLog(classOf[StockAssignStoreDetails].getCanonicalName())	
}

class StockAssignStoreDetails (headerLabel: String, selStEnty: StockAssignStoreEntity, 
		                    model: ModalWindow, id:String, parent: StockAssignStorePanel) extends Panel(id) {	
	val form = new Form("SaStDetailsForm")
  add(form)
  
	/* Get the required glue class instance */
	val glue = new StockAssignStoreGlue()
	
  val _masterList = new ListBuffer[StockAssignStoreDetailsEntity]()
	getEntityData
  val wmc = new WebMarkupContainer("sastdetailswmc")  
	wmc.setOutputMarkupId(true) 
  form.add(wmc)
 
  /* Create table header List */
  var linkMap = ListMap[String, AjaxLink[String] with java.io.Serializable]();
  wmc add createIndicatingAjaxLink("commentLink", linkMap, classOf[Boolean])
    
  /* To handle ajax links click operation*/
  def createIndicatingAjaxLink(id: String, linkMap: ListMap[String, AjaxLink[String] with java.io.Serializable], classType: Class[_]) = {
    val result = new MSIndicatingAjaxSortLink[String](id, classType) with java.io.Serializable {
      def onClick(target: AjaxRequestTarget) {      	
	      /* Nothing to do with sorting */       	
        target.add(wmc)
      }//end of onClick
    }//end of MSIndicatingAjaxSortLink
    result.setOutputMarkupId(true)
    linkMap += (id -> result)
    result
  }//end of createIndicatingAjaxLink

  /* Data provider for the table */
  var ldv = new ListDataProvider[StockAssignStoreDetailsEntity](_masterList)
  
  /* Data view for the table */
  var sasdDataView = prepareDataView(ldv)
  wmc.add(sasdDataView)
  
  
  var stDetailscaption = new MSLabel("SASTDetialsCaption", VarModel(headerLabel)) 
	wmc add stDetailscaption
  
  /**
   * To get the DataView object based on the given ListDataProvider
   */
  def prepareDataView(ldv:ListDataProvider[StockAssignStoreDetailsEntity]): DataView[StockAssignStoreDetailsEntity] = {
	  var sasdDataView = new DataView[StockAssignStoreDetailsEntity]("SASTDTable", ldv) {
		  val serialVersionUID = 1L

		  @Override
		  def populateItem(item: Item[StockAssignStoreDetailsEntity]) {			  
			  /* This WebMarkupContainer will hold a master record and all of the detail records
	       * this is necessary if one needs to do something which shall effect a master record
	       * and all its detail records e.g. even/odd colorscheme  */	      
	      val rowwmc = new RowWMC("rowwmc", item)
	      item add rowwmc	 
			  		  
			  /* Wicket binding and column binding value object */			  
			  val sastdEntity = item.getModelObject()			  
			  rowwmc.add(new MSLabel("comment", VarModel(sastdEntity.comment)).setVisible(linkMap.get("commentLink").get.isVisible))
		  }//end of populateItem
	  }//end of DataView
	  
	  sasdDataView
  }//end of creating a DataView. 
  
  /**
   * To get the entity data from the DB
   */
  def getEntityData() = {  	    	  	
  	try {
  	    val artDCPnl = parent.getStockAssignmentArtListPanel
 	    val selectedArticle =  artDCPnl.getCurrentIndexArticle
 	    val filterEntity = parent.getSelectedFilterEntity()
  		_masterList.++=:(glue.getStoreDetails(selStEnty, filterEntity.orderDay, selStEnty.hier_lfd, selectedArticle.projArtId))  			
  	} catch {
	  	case e: Exception => log.error("Fetching stock details failed:" , e)	  			  	
  	}  	  	
  }//end of getEntityData
}//end of class.