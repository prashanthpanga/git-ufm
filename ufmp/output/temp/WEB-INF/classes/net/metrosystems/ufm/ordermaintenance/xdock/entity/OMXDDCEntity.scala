package net.metrosystems.ufm.ordermaintenance.xdock.entity
import net.metrosystems.base.persistence.Persistable
import java.lang.{Boolean => JBoolean}
import net.metrosystems.base.util.StateChangeType
import scala.collection.mutable.ListBuffer
import net.metrosystems.base.util.StateChange
import scala.collection.mutable.HashMap
import java.util.Date
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.MarkupContainer

@serializable
case class OMXDDCEntity (var _dcno: Int
			, var _dc: String			
			, var _moq : Float	
			, var _orderFactor : JBoolean					
			, var _wishQty : Float
			, var _assQty : Float
			, var _quantityGap : Float
			, var _remQty : Float
			, var _nfp : String
   , var _tid:Long
		, var _distOrderNo:Long = 0L
, var stEntities: ListBuffer[OMXDStoreEntity] = new ListBuffer() 
) extends Persistable[OMXDDCEntity] with StateChange {
	val tablename =""
  var _ordStatus: String =""    //zb_bestullung.bestell_status
  var _distOrdStatus: String ="" //zb_bkz_vertililung.exprot_to_mdls 
	var _canSelAddlStock = false
	var _isCalcRequired = false
	private var _exDCAllocate    = 0f
  var dcDelDate:Date=null
  var isDcDelDayPastDate= false
		var modifiedAssignQty:MarkupContainer  =null
	private var _tmpDCExAllocate = 0f
	private var _distUpdStatus = ""
	private var _supplierNo: Int =_
	private var _distDelDay:Date = _
  var ordFlagWWS=0
  var _ufmStock  : Float = 0f
	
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
	
	def orderFactor =  _orderFactor
	def orderFactor_=(b: JBoolean): Unit = {		
		_orderFactor = b
	}
	
	def wishQty =  _wishQty 
	def wishQty_=(f: Float): Unit = {		
		_wishQty = f
	}
	
	def assQty = _assQty 
	def assQty_=(f: Float): Unit = {
		setChangeType(StateChangeType.UPDATE)
		_assQty = f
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
    
    def distOrderNo =  _distOrderNo
  def distOrderNo_=(l: Long): Unit = {    
    _distOrderNo = l
  }
  def ordStatus =  _ordStatus
  def ordStatus_=(s: String): Unit = {    
    _ordStatus = s
  }
  def distOrdStatus =  _distOrdStatus
  def distOrdStatus_=(s: String): Unit = {    
    _distOrdStatus = s
  }
  
  def getStockOrdQty():Float = {
    (quantityGap < 0f) match {
      case true => Math.abs(quantityGap)
      case _    => 0f
    }
  }
   def getUpdStatus = _distUpdStatus
  def setUpdStatus_=(s: String): Unit = {
    _distUpdStatus = s
  }
  
  def getSupplierNo = _supplierNo
  def setSupplierNo_=(value: Int): Unit = {
    _supplierNo = value
  }
  def getDistDelDate = _distDelDay
  def setDistDelDate_=(date: Date): Unit = {
    _distDelDay = date
  }
}//end of class.