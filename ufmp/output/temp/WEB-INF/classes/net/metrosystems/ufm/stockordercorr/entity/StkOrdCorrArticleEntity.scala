package net.metrosystems.ufm.stockordercorr.entity

import java.util.Date
import scala.annotation.serializable
import net.metrosystems.base.persistence.Persistable
import net.metrosystems.base.util.{StateChange, StateChangeType}
import net.metrosystems.ufm.common.calc.ArtVarGeb

@serializable
case class StkOrdCorrArticleEntity(	
								var artNr:    Int,
                                var varNr:    Int,
                                var gebiNr:   Int,
                                var sortGrp:  Int = 0,
                                var subSysNr: Int,
                                var cbb:      Int = 0,
                                var artDesc:  String,
                                var projektId:    Long,
                                var suppNr: Int,
                                var dcNr: Int,
                                var ordDay: Date,
                                var delDay: Date,
                                var ordQty:   Float,                                
                                var ordNr: Long,
                                var price: BigDecimal,
                                var _grQty: Option[Any],     //LIEFER_MENGE
                                var boxInfo: Int,
                                var distQty: Float,    //VERTEILTE_MENGE
                                var remQty: Float   ,  // (nvl(zlb.LIEFER_MENGE,0) - nvl(zlb.VERTEILTE_MENGE, 0) )      as   remQty
                                var totalRemQty: Float  , // nvl(sum ( decode(zlb.LIEFER_MENGE, NULL, (nvl(zlb.BESTELL_MENGE, 0) - nvl(zlb.VERTEILTE_MENGE, 0)), (nvl(zlb.LIEFER_MENGE, 0) - nvl(zlb.VERTEILTE_MENGE, 0))) ),0) 
                                var ordStatus: String, // "EXP"
                                var artStatus: String  // "GRE"
				) extends Persistable[StkOrdCorrArticleEntity] with StateChange{
  val tablename = ""

  private  var _tid     = 0L  
  private  var _originalGrQty:Option[Any] =None
  private  var _dcMoq = 0f
  private  var _dcMoqFactor =false
  var sortText = ""
  var sizeText = ""
  var promotion = ""

  
  
  
   
  
  def avg = new ArtVarGeb(artNr, varNr, gebiNr)
  
    /* Getter and Setter methods for grQty (LIEFER_MENGE ) */	
    def grQty = _grQty 
	def grQty_=(f: Option[Any]): Unit = {
		 setChangeType(StateChangeType.UPDATE)
//		 if (f < 0f ) _grQty = grQty 
//		 else 
		   _grQty = f
	}    

  
    def tid = _tid
	def tid_=(value: Long): Unit = {		
		_tid = value
	}   
  
    def originalGrQty = _originalGrQty 
	def originalGrQty_=(f: Option[Any]): Unit = {
		_originalGrQty = f
	}  

    def dcMoq = _dcMoq 
	def dcMoq_=(f: Float): Unit = {
		_dcMoq = f
	}      
    
    
    def dcMoqFactor = _dcMoqFactor
	def dcMoqFactor_=(f: Boolean): Unit = {
		_dcMoqFactor = f
	}     
    
    
    
  /** To set the required change type */
  override def setChangeType(state: StateChangeType.Value): Unit = {
    changeType = state		
    
  }//end of setChangeType
  
  
} //end of class