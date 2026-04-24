package net.metrosystems.ufm.stockassignment.entity

import net.metrosystems.base.persistence.Persistable
import java.lang.{Boolean => JBoolean}
import java.util.Date
import net.metrosystems.base.util.StateChangeType
import net.metrosystems.base.util.StateChange
import net.metrosystems.ufm.common.calc.ArtVarGeb
import scala.runtime.RichFloat

@serializable
case class StockAssignStockDetailsEntity (
             var artNr: Int
            , var varNr: Int
            , var gebiNr: Int
            , var dcNr: Int
            //, var vlHLfd: Int //QC19351: removed NNBP fetching from stock details screen
            , var vorbestArtId: Int
            , var _tid: Int
		    , var _orderNo: Int
			, var _deliveryDay: Date
			, var _suppName : String
			, var _suppNo   : Int
			, var _orderQuantity : Float
			, var _ufmPrice : Float
			, var _physicalStock : Option[Float]
			, var _openStock : Float
			, var _assignedStock : Float
			, var _remainQuantity : Float	
			//, var _nnbp:Float //QC19351: removed NNBP fetching from stock details screen
			, var ordArtId:Int 
			, var _isSelected : JBoolean 
      ) extends Persistable[StockAssignStockDetailsEntity] {
	
	val tablename = ""
	var strDelDay = ""
  
  var _giQty : Option[Float] = Some(0f)
  
  def giQty =  _giQty
  def giQty_=(f: Option[Float]): Unit = {    
    _giQty = f
  }

	def tid = _tid
  	def tid_=(i: Int): Unit = {
		_tid = i
	}	
	
	def orderNo = _orderNo
	def orderNo_=(i: Int): Unit = {		
		_orderNo = i
	}
	
	def deliveryDay = _deliveryDay
	def deliveryDay_=(dt: Date): Unit = {		
		_deliveryDay = dt
	}
	
	def strDeliveryDay = strDelDay
	def strDeliveryDay_=(st: String): Unit = {		
		strDelDay = st
	} 
	
	def suppName = _suppName
	def suppName_=(s: String): Unit = {		
		_suppName = s
	}
	
	def suppNo = _suppNo
	def suppNo_=(i: Int): Unit = {		
		_suppNo = i
	}
	
	def orderQuantity = _orderQuantity
	def orderQuantity_=(f: Float): Unit = {
		_orderQuantity = f
	}
	
	def ufmPrice = _ufmPrice
	def ufmPrice_=(f: Float): Unit = {
		_ufmPrice = f
	}
	
	def physicalStock = _physicalStock
	def physicalStock_=(f: Option[Float]): Unit = {
		_physicalStock = f
	}
	
	def openStock = _openStock
	def openStock_=(f: Float): Unit = {
		_openStock = f
	}
	
	def assignedStock = _assignedStock
	def assignedStock_=(f: Float): Unit = {
		_assignedStock = f
	}
	
	def remainQuantity = _remainQuantity
	def remainQuantity_=(f: Float): Unit = {
		_remainQuantity = f
	}
/*  QC19351: removed NNBP fetching from stock details screen	
	def nnbp = _nnbp
	def nnbp_=(f: Float): Unit = {
		_nnbp = f
	} */
	
	def isSelected = _isSelected
	def isSelected_=(b: JBoolean): Unit = {
		_isSelected = b
	}	
			
	def evaluateCalcFields(): Unit = {
    _physicalStock == None match {
      case true => {
        _remainQuantity = (_orderQuantity - _assignedStock)
        _openStock = _orderQuantity
       _giQty = Some(0f)
        
      }
      case _ => {
      	_remainQuantity = (_physicalStock.get - _assignedStock)
        _giQty = Some((_physicalStock.get - _giQty.get))
        if (_physicalStock.get == 0) {
          _openStock = 0f
        }                 
      }
    }//end of null check		
	} 
}
