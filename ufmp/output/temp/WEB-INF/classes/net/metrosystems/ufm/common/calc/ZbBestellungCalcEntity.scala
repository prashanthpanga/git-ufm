package net.metrosystems.ufm.common.calc

import net.metrosystems.base.persistence.Persistable
import java.util.Date

@serializable
case class ZbBestellungCalcEntity (var tid: Long 
            , var orderType: String //BESTELL_TYPE
            , var orderDate: Date //BESTELL_DATE
            , var deliveryDate: Date //LIEFER_DAT
            , var cutOff : Byte //ERSTE_ZWEITE_LIEF_KZ
            , var suplierNr_bundleNumber : Int //LIEF_NR
            , var dcNr: Int //LAGER_LIEF_NR
            ) extends Persistable[ZbBestellungCalcEntity]  { 
     
  val tablename ="ZB_BESTELLUNG"
    

}//end of class