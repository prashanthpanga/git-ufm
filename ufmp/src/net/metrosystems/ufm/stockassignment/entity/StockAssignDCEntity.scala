package net.metrosystems.ufm.stockassignment.entity
import net.metrosystems.base.persistence.Persistable
import java.lang.{Boolean => JBoolean}
import net.metrosystems.base.util.StateChangeType
import scala.collection.mutable.ListBuffer
import net.metrosystems.base.util.StateChange
import scala.collection.mutable.HashMap

@serializable
case class StockAssignDCEntity (var _dcno: Int
			, var _dc: String			
			, var _moq : Float	
			, var _orderFactor : JBoolean					
			, var _wishQty : Float
			, var _assQty : Float
			, var _quantityGap : Float
			, var _remQty : Float
			, var _nfp : String
			, var distOrderNos:List[Int] = List()
			, var stEntities: ListBuffer[StockAssignStoreEntity] = new ListBuffer() 
			, var orderList: ListBuffer[StockOrderEntity] = new ListBuffer()
      , var ordStMap: HashMap[Int, ListBuffer[SplitEntity]] = new HashMap()) extends Persistable[StockAssignDCEntity] with StateChange {
	val tablename =""
	var _canSelAddlStock = false
	var _isCalcRequired = false
	private var _exDCAllocate    = 0f
  var _assQtyTemp = 0f
  var _wishQtyTemp = 0f
		
	private var _tmpDCExAllocate = 0f
  
  var _ufmStock  : Float = 0f
  var kgPiece : Int = 0
	
	def sperrStatus ()={if (stEntities.filter(_.sperrStatus <2).isEmpty) 2 else 0}
	
	def tmpDCExAllocate =  _tmpDCExAllocate
	def tmpDCExAllocate_=(f: Float): Unit = {		
		_tmpDCExAllocate = f
	}  
	
	def dcno = _dcno
	def dcno_=(i: Int): Unit = {	
		_dcno = i
	}
	
	def dc = _dc
	def dc_=(s: String): Unit = {		
		_dc = s
	}
	
	def moq =  _moq
	def moqmultipleInt_=(f: Float): Unit = {		
		_moq = f
	}
  
    def getKgPiece = kgPiece
  def setKgPiece_= (value: Int): Unit = {   
    kgPiece = value
  }
	
	def orderFactor =  _orderFactor
	def orderFactor_=(b: JBoolean): Unit = {		
		_orderFactor = b
	}
	
	def wishQty =  _wishQty 
	def wishQty_=(f: Float): Unit = {		
		_wishQty = f
	}
  
  def wishQtyTemp = _wishQtyTemp 
  def wishQtyTemp_=(f: Float): Unit = {
   // setChangeType(StateChangeType.UPDATE)
    _wishQtyTemp = f
  }
	
	def assQty = _assQty 
	def assQty_=(f: Float): Unit = {
		setChangeType(StateChangeType.UPDATE)
		_assQty = f
	}
  
  def assQtyTemp = _assQtyTemp 
  def assQtyTemp_=(f: Float): Unit = {
    setChangeType(StateChangeType.UPDATE)
    _assQtyTemp = f
  }
	
	def quantityGap =  _quantityGap
	def quantityGap_=(f: Float): Unit = {		
		_quantityGap = f
	}
	
	def remQty = _remQty
	def remQty_=(f: Float): Unit = {		
		_remQty = f
	}
	
  def ufmStock =  _ufmStock
  def ufmStock_=(f: Float): Unit = {    
    _ufmStock = f
  }
  
	def nfp =  _nfp
	def nfp_=(s: String): Unit = {		
		_nfp = s
	}	
	
	def canSelAddlStock = _canSelAddlStock
	def canSelAddlStock_=(isExists: Boolean): Unit = {
		_canSelAddlStock = isExists
	}		
	
	def isCalcRequired = _isCalcRequired
	def isCalcRequired_=(isRequired: Boolean):Unit = {
		_isCalcRequired = isRequired
	}
	
    def exDCAllocate =  _exDCAllocate
	def exDCAllocate_=(f: Float): Unit = {		
		_exDCAllocate = f
	}	
	
	/**
	 * To set the calculation fields related to the DC, like wish, assigned, qty gap and remaining stock etc... 
	 */
	def evaluateCalcFields(): Unit = {
		/* To set it for dcs */				
		stEntities.foreach(_.evaluateCalcFields)
		
		_wishQty = stEntities.foldLeft(0f)(_+_.wishQty)
		_assQty  = stEntities.foldLeft(0f)(_+_.assQty)		
		_quantityGap  = (_assQty - _wishQty)
		
		/* To set the remaining stock of each DC */
		remQty_=(getDCRemStock(orderList.toList))		
		nfp_=(getNFP(orderList.toList) + "")
    		ufmStock_=(getDcUfmStock(orderList.toList)) 
    
	}	
	
	/**
	 * To know whether the given order splits are taken any assigned quantity form that order or not
	 * if true - quantity is assigned from that order to at least one split
	 * false - quantity is not assigned from this order  
	 */
	def isOrderQtyAssigned(ordNo: Int, orderStoreMap: HashMap[Int, ListBuffer[SplitEntity]]) : Boolean = {
		orderStoreMap.getOrElse(ordNo, new ListBuffer[SplitEntity]()).filter(_.isQtyAssigned).size > 0
	}//end of getOrderAssignedQty
	
	/**
   * To get the remaining stock of a DC
   */ 	
	def getDCRemStock(ordLi: List[StockOrderEntity]): Float = {
		var remStock = 0f	
		ordLi.foreach(ele => {			
			if(ele.isSelected && !(ele.getChangeType == StateChangeType.DELETE)) {
				/* Only selected order list has to be considered */
			  ele.phyQty.isNaN() match {
					case true => { remStock += (ele.ordQty - ele.distQty) }
					case _    => { 
						/* If rem.stock is 0 also remove the distQty */
					  	remStock += (ele.phyQty - ele.distQty)
					  }
					}
			}//end of selection check.
		})		  
		remStock
	}//end of getDCRemStock
  
  /**
   * To get the remaining UFM stock of a DCS
   */ 
  
 def getDcUfmStock(ordLi: List[StockOrderEntity]): Float = {
    var ufmDCStock = 0f 
    ordLi.foreach(ele => {      
      if(ele.isSelected && !(ele.getChangeType == StateChangeType.DELETE)) {
        // Only selected order list has to be considered 
        ele.phyQty.isNaN() match {
          case true => { ufmDCStock += 0f }
          case _    => { 
              ufmDCStock += (ele.phyQty - ele.giQty)
            }
          }
      }//end of selection check.
    })      
    ufmDCStock
  }//end of getDcUfmStock
	
	/**
   * To get the remaining stock of a DC
   */ 	
	def getNFP(ordLi: List[StockOrderEntity]): Float = {
		var nfp = 0f; var count: Int =  0;
		ordLi.foreach(ele => {			
			if(ele.isSelected && !(ele.getChangeType == StateChangeType.DELETE)) {				
			  nfp += (ele.nnbp)	
			  count = (count + 1) 
			}//end of selection check.
		})						
		/* Avg of nfp */
		nfp = (nfp / count)				
		/* Rounded to 2 digits */
    nfp = Math.round(nfp*100)/100f    
		nfp
	}//end of getDCRemStock
	
	/**
   * To set the change type to None for the parent as well as for all its childs (both dc and store lists)
   * Generally this will be used when you save individual article entity.
   */
  def doResetChangeType(): Unit = {
  	this.resetChangeType  	
  	stEntities.foreach(_.resetChangeType)
  	
  	/* Reset the change type of order entities */
  	orderList.foreach(ordEnty => ordEnty.setChangeType(StateChangeType.NONE))
  }//end of doResetChangeType
  
  /**
   * To get the remaining stock for stock order creation.
   */
  lazy val stocOrdRemQty = () => {
    var remStock = 0f
    orderList.foreach(ele => {
      if (!(ele.getChangeType == StateChangeType.DELETE)) {
        /* Only selected order list has to be considered */
        ele.phyQty.isNaN() match {
          case true => { remStock += (ele.ordQty - ele.distQty) }
          case _ => {
            /* If rem.stock is 0 also remove the distQty */
            remStock += (ele.phyQty - ele.distQty)
          }
        }
      } //end of selection check.
    })
    remStock
  }//end of getDCRemStock
  
   /**
   * For each store verify whether there is a quantity gap <0
   * if so then it is not balanced overall and needs
   * user intervention for adjustment
   */

  def isQuantityGapBalanced = {
    quantityGap >= 0 && stEntities.forall(_.quantityGap >= 0)
  }
//TODO evaluate whether this method is useful as it is not used for display
  def quantityGapForDisplay() = {
    if (isQuantityGapBalanced) {
      quantityGap_=(quantityGap)
      quantityGap
    } else {    
      quantityGap_=(stEntities.filter(_.quantityGap<0).foldLeft(0f)(_ + _.quantityGap) )
      quantityGap
    }
  }
  
  
  def getStockOrdQty():Float = {
    (quantityGap < 0f) match {
      case true => Math.abs(quantityGap)
      case _    => 0f
    }
  }
}//end of class.