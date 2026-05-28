package net.metrosystems.ufm.common.calc

import net.metrosystems.base.persistence.Persistable
import java.util.Date

@serializable
case class ZbBkzVerteilungCalcEntity (var tid: Long
            , var tidSupp: Long // TID_LIEF
            , var artNr: Int //ART_NR
            , var artVar: Short //VAR
            , var artGebi: Short //LIEFER_DAT
            , var stOrdQty1 : Float //SOLL_MENGE_1
            , var stOrdQty2 : Float //SOLL_MENGE_2
            , var stOrdQty3 : Float //SOLL_MENGE_3
            , var stOrdQty4 : Float //SOLL_MENGE_4
            , var totalStOrdQtyBeforeUpdate: Float //LETZTE_GES_MENGE
            , var moq: Float //MIAB_MENGE
            , var moqFlag: Byte //MIAB_MENGE
            , var closed: Byte //MIAB_MENGE
            , var distFlag: Byte //MIAB_MENGE            
            , var suplierNr_bundleNumber : Int //LIEF_NR
            , var dcNr: Int //LAGER_LIEF_NR
            ) extends Persistable[ZbBkzVerteilungCalcEntity]  { 
     
  val tablename ="ZB_BKZ_VERTEILUNG"
    

}//end of class