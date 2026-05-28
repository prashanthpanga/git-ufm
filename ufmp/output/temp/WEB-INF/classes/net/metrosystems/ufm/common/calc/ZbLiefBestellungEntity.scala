package net.metrosystems.ufm.common.calc

import net.metrosystems.base.persistence.Persistable
import java.util.Date

@serializable
case class ZbLiefBestellungEntity (var tid: Long
            , var orderType: String //BESTELL_NR    
            , var artNr: Int //ART_NR
            , var artVar: Short //VAR
            , var artGebi: Short //LIEFER_DAT
            , var totalWishQty : Float //SOLL_MENGE
            , var orderQty : Float //BESTELL_MENGE
            , var deliveredQty : Float //LIEFER_MENGE
            , var distributedQty : Float //VERTEILTE_MENGE
            ) extends Persistable[ZbLiefBestellungEntity]  { 
     
  val tablename ="ZB_BKZ_VERTEILUNG"
    

}//end of class