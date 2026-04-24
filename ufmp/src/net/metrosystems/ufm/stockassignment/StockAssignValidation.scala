
package net.metrosystems.ufm.stockassignment

import scala.annotation.serializable
import scala.collection.mutable.{HashMap, ListBuffer}

import net.metrosystems.base.util.StateChangeType
import net.metrosystems.ufm.stockassignment.entity.{StockAssignArticleEntity, StockAssignSelectedEntity}
import org.apache.wicket.ajax.AjaxRequestTarget
import net.metrosystems.base.web.RootApp
//import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.util.UFMLogger
import StockAssignValidation.log 

object StockAssignValidation {
	val log = UFMLogger.namedLog(classOf[StockAssignValidation].getCanonicalName())	
}

@serializable
class StockAssignValidation(parent: StockAssignmentScreen) {
	
	val ZERO = 0

  /**
   * To check whether the given additional filter criteria is valid or not
   */
  def isValidAdlCriteriaString(criteria: String): StringBuffer = {
    var sb = new StringBuffer(); val msg = parent.getKeyVal("additialCriteriaIsNotValid")
    var isNum = true
    val wordsArray = criteria.split("[ ,;]+")
    for (word <- wordsArray) try { word.toInt } catch { case e: Throwable => { isNum = false } }
    isNum match { case true => sb; case false => sb.append(msg)}
  } //end of isValidAdlFilterString

  /**
   * To check whether the given additional filter criteria is valid or not
   * for
   */
  def isValidAdlFilterCriteria(sasEntity: StockAssignSelectedEntity): StringBuffer = {
    var sb = new StringBuffer()

    if (sasEntity.sgNo != null && !(sasEntity.sgNo.trim().equals(""))) {
      var sb = isValidAdlCriteriaString(sasEntity.sgNo)
    }

    if (sb.length == 0 && sasEntity.artNo != null && !(sasEntity.artNo.trim().equals(""))) {
      var sb = isValidAdlCriteriaString(sasEntity.artNo)
    }

    if (sb.length == 0 && sasEntity.subSysNo != null && !(sasEntity.subSysNo.trim().equals(""))) {
      var sb = isValidAdlCriteriaString(sasEntity.subSysNo)
    }

    sb
  }//end of isValidAdlFilterCriteria
	
	/**
	 * To check whether the given additional filter criteria is valid or not  
	 * for 
	 */
	def isAdlFilterCriteriaExists (sasEntity: StockAssignSelectedEntity): Boolean = {
		var isExists = false				
		if(sasEntity.sgNo != null && !(sasEntity.sgNo.trim().equals(""))) isExists = true		
		if(sasEntity.artNo != null && !(sasEntity.artNo.trim().equals(""))) isExists = true			
		if(sasEntity.subSysNo != null && !(sasEntity.subSysNo.trim().equals(""))) isExists = true
		if(sasEntity.artDesc != null && !(sasEntity.artDesc.trim().equals(""))) isExists = true
  	    if(sasEntity.merchGrp != null && !(sasEntity.merchGrp.trim().equals(""))) isExists = true
		if(sasEntity.remStockCriteria != null && !(sasEntity.remStockCriteria.trim().equals(""))) isExists = true
		isExists 
	}//end of isValidCorrLeadtimeBBXDOrder
	
	
	/**
   * To know whether the given filter criteria is having mandatory  values or not.
   * @return false - if either orderDay, deliveryDay or cutofftime is missing 
   *         true  - if all mandatory values are provided in criteria. 
   */
  def isMandatoryCriteriaExists(sasEntity: StockAssignSelectedEntity): StringBuffer = { 	
  	var sb = new StringBuffer(parent.getKeyVal("saMandatoryParams")) 	  	
    if(sasEntity.orderDay == null || sasEntity.deliveryDaySID == null || sasEntity.cutOffTime == null || 
    		sasEntity.deliveryDaySID.trim().equals("") ||  sasEntity.cutOffTime.trim().equals("")) {
    	return sb
    }  	
    sb.delete(0, sb.length())
  }//end of isValidCriteria.
	
	/**
   * To check the validity of StockAssignArticleEntity list
   */
	def isValidArticleList(artEntList: ListBuffer[StockAssignArticleEntity]): StringBuffer = {	
		var sbResult = new StringBuffer(parent.getKeyVal("newlyAddedArticleDoesnotHaveOrders")) 
		
		var artLb = ListBuffer[Int]()
		artEntList.filter(_.getChangeType == StateChangeType.ADD).foreach(newArtEle => {
			newArtEle.dcEntities.foreach(dcEle => { 
				if(dcEle.orderList.length == 0 && !(artLb.contains(newArtEle.artNo))) artLb.append(newArtEle.artNo)}) 				
		})
		
		if(artLb.nonEmpty) sbResult.append(artLb.mkString(", "))
		else sbResult.delete(0, sbResult.length()) 
		
		
		sbResult
	} //To validate the articles

  /**
   * To check the whether the article has any deleted orders befors save.
   */
  def isArtHasDelOrds(artEntList: ListBuffer[StockAssignArticleEntity], stLevelArt: StockAssignArticleEntity = null): ListBuffer[String] = {
    var ordMsg = ""
    val ordMsgList = ListBuffer[String]()
    stLevelArt match {
      case null => {
        artEntList.foreach(artEnty => {
          val params = HashMap[String, String]("avg" -> artEnty.avg.toString)
          var ordStr = new StringBuffer()
          artEnty.dcEntities.foreach(dcEnty => {
            RootApp.getDeleteOrdList.foreach(delEle => {
              dcEnty.orderList.filter(ordEle => ordEle.ordNo == delEle.ordNo && delEle.avg == artEnty.avg).headOption match {
                case Some(x) => ordStr.append(delEle.ordNo).append(",")
                case _ => //nothing to do
              }
            })
          })
          if (ordStr != null && ordStr.length() > 0) {

            ordStr.deleteCharAt(ordStr.lastIndexOf(","))
            params.+=("orders" -> ordStr.toString)
            ordMsg = parent.getKeyValue("deletedOrdersOfArticle", params)
            //            ordMsg = "Please Check distribution quantity for article " + artEnty.avg + " as the order's " + ordStr + " has been deleted. Please do refresh screen."
            ordMsgList.+=(ordMsg)
          }
        })
      }
      case _ => {
        var ordStr = new StringBuffer()
        val params = HashMap[String, String]("avg" -> stLevelArt.avg.toString)
        stLevelArt.dcEntities.foreach(dcEnty => {
          RootApp.getDeleteOrdList.foreach(delEle => {
            dcEnty.orderList.filter(ordEle => ordEle.ordNo == delEle.ordNo && delEle.avg == stLevelArt.avg).headOption match {
              case Some(x) => {
                ordStr.append(delEle.ordNo).append(",")
                RootApp.getDeleteOrdList.-=(delEle)
              }
              case _ => //nothing to do
            }
          })
        })
        if (ordStr != null && ordStr.length() > 0) {

          ordStr.deleteCharAt(ordStr.lastIndexOf(","))
          params.+=("orders" -> ordStr.toString)
          ordMsg = parent.getKeyValue("deletedOrdersOfArticle", params)
          //          ordMsg = "Please Check distribution quantity for article " + stLevelArt.avg + " as the order's " + ordStr + " has been deleted. Please do refresh screen."
          ordMsgList.+=(ordMsg)
        }

      }
    }

    ordMsgList
  }
  /**
   * To check the whether the calc is done for the dcs which are modified by chaninging the order list
   */
  def isCalcDone(artEntList: ListBuffer[StockAssignArticleEntity]): StringBuffer = {
    var sbResult = new StringBuffer(); val msg = parent.getKeyVal("orderListChanged")

    var sbCalcReq = new StringBuffer()
    artEntList.foreach(artEnty => {
      artEnty.dcEntities.foreach(dcEnty => {
        if (dcEnty.isCalcRequired) sbCalcReq.append("Art:" + artEnty.artNo + " --> DC:" + dcEnty.dcno + " ")
      })
    })
    /* If calc need to be done for some dcs */
    if (sbCalcReq.length() > 0) { sbResult.append(msg + sbCalcReq.toString()) } 

    sbResult
  }//end of isCalcDone
	
	def isValidArticle(artEntity: StockAssignArticleEntity): Boolean = {
		true
	}

  /**
   * To know the selected assortment is valid or not.
   * @return false - if not a valid stock assignment assortment ex: 0 or 1
   *         true  - if it is a valid stock assignment assortment ex: 2
   */
  def isValidAssortment(sasEntity: StockAssignSelectedEntity, assTypeMap: HashMap[String, Int]): StringBuffer = {
    var sb = new StringBuffer();  val msg = parent.getKeyVal("saSelectedAssortmentIsNotValid")
    if (sasEntity.assrtName == null || sasEntity.assrtName.trim() == "" || assTypeMap.get(sasEntity.assrtName).get != 2) {
      sb.append(msg)
    }
    sb
  } //end of isValidAssortment.		

  /**
   * To know whether the export is already done or not, true if it is already done, false other wise.
   */
  def isDataChangeAllowed(sasEntity: StockAssignSelectedEntity, target: AjaxRequestTarget):Boolean = {
    var dataExported = false
    (sasEntity != null) match {
      case true  => { dataExported = parent.stAssExpGlue.chkExpStatus(sasEntity.orderDay, sasEntity.deliveryDaySID, sasEntity.cutOffTime, sasEntity.projektID, sasEntity.selDC) }  
      case false => log.info("isExportDone check input parameter is null" )
    }

    dataExported match {
      case true => {
        log.info("Expot is already done...")
        parent.showError("exportIsAlreadyDone", target)
        parent.isHistoryData = true; parent.btnPanel.setHistoryBtnStatus(parent.isHistoryData, target)
      }
      
      case fase => /* Do nothing */
    }
    
    !dataExported  //if data is exported data change is not allowed 
  }
  
  	/**
   * To check whether the given exchange filter criteria is valid or not  with combination of sgNr,artNr,artDesc and varNr
   */
  def isValidExcahngeArtCriteriaString(artNr: String, artDesc: String, varNr: String, sgNr: String): StringBuffer = {
    var sb = new StringBuffer();  val msg = parent.getKeyVal("exchangeArtCriteriaMandatory")
    if ((sgNr == null || sgNr.equals("")) && (artNr == null || artNr.equals("")) && (varNr == null || varNr.equals("")) && (artDesc == null || artDesc.equals(""))) {
      sb.append(msg)
    }
    sb
  } //end of isValidAdlFilterString

  /**
   * To check whether the given exchange filter criteria is valid or not  with combination of varNr and artNr
   */
  def isValidExcahngeArtVarCriteriaString(artNr: String, varNr: String, artDesc: String): StringBuffer = {
    var sb = new StringBuffer();  val msg = parent.getKeyVal("exchangeArtVarientCriteria")
    if ((varNr != null && !(varNr.equals(""))) && ((artNr == null || artNr.equals("")) && (artDesc == null || artDesc.equals("")))) {
      sb.append(msg)
    }
    sb
  }//end of isValidAdlFilterString 	
  
}//end class