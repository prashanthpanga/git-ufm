package net.metrosystems.ufm.common.calc

import net.metrosystems.base.persistence.Persistable
import java.util.Date
import scala.collection.immutable.HashMap

@serializable
case class CalcBaseEntity (
            var avg: ArtVarGeb
            , var stkRefDate : Date //Order day of SD(Delivery date of stock orders)
            , var wishQty : Float = 0   
            , var distQty : Float 
            , var remQty: Float //Stock order in case of SA
            , var distEntity: List[CalcDistributionEntity]
            , var suppNr:Int = 0
            , var orderNo: Long =0
            , var isSACalc: Boolean = false
            , var ordTyp: Int = 0
            , var isFromRecalc:Boolean= false
            , var isFromOMPrefSt:Boolean = false
            , var isKeyDist:Boolean = false)//end of class

@serializable
case class CalcDistributionEntity (
            var suppNr : Int //LIEF_NR
            , var dcNr : Int //LAGER_LIEF_NR
            , var moq : Float //MIAB_MENGE
            , var moqFlag : Boolean //VIELFACH_KZ
            , var wishQty : Float = 0 //Sum of Store wish            
            , var distQty : Float //Sum of Store wish
            , var remQty : Float //Sum of remaining stock from orders
            , var ordInfo : Option[List[CalcOrderEntity]]
            , var storeInfo : Option[List[CalcStoreEntity]]
            , var ordStMap : HashMap[Long, List[CalcStoreBaseEntity]] = new HashMap[Long, List[CalcStoreBaseEntity]]()
            , var isCalcRequired: Boolean = false) //end of class

@serializable
case class CalcStoreBaseEntity (
            var storeId : Int
            , var dist1 : Float //AKT_MENGE_1
            , var dist2 : Float //AKT_MENGE_2
            , var dist3 : Float //AKT_MENGE_3
            , var dist4 : Float //AKT_MENGE_4
            ) //end of class            
            
@serializable
case class CalcStoreEntity (
            var storeId : Int
            , var fixedStore : Boolean //VERTEIL_KZ
            , var wish: Float
            , var split1 : Float //SOLL_MENGE_1
            , var split2 : Float //SOLL_MENGE_2
            , var split3 : Float //SOLL_MENGE_3
            , var split4 : Float //SOLL_MENGE_4
            , var dist : Float
            , var dist1 : Float //AKT_MENGE_1
            , var dist2 : Float //AKT_MENGE_2
            , var dist3 : Float //AKT_MENGE_3
            , var dist4 : Float //AKT_MENGE_4
            , var suppNr : Int //LIEF_NR
            , var dcNr : Int // LAGER_LIEF_NR
            , var orderNo: Long =0
            ,var BC:Int =0
            ,var shareValue:Float=0f
            ,var akt_menge :Float =0f
            ,var artDistPerct:Float =0f
            ) //end of class

@serializable
case class CalcOrderEntity (
            var orderNo : Long
            , var deliveryDate : Date
            , var orderedStock: Float = 0f //BESTELL_MANGE            
            , var assignedStock: Float = 0f //VERTEILTE_MENGE
            , var physicalStock: Float = 0f //LIEFER_MANGE
            , var remStock : Float = 0 //LIEFER_MANGE
            , var suppNr: Int //LIEF_NR
            , var dcNr : Int // LAGER_LIEF_NR
            , var ordTyp: Int = 0,
            var maxAllowedQty: Option[Float] = None) //end of class
            
@serializable
case class CalcDcBaseEntity(var wish: Float, var dist: Float ,var balDist:Float) //end of class 