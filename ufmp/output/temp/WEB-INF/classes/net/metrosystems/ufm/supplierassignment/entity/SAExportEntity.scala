package net.metrosystems.ufm.supplierassignment.entity

import java.lang.{Boolean => JBoolean}
import java.util.Date
import net.metrosystems.ufm.common.calc.ArtVarGeb
//import net.metrosystems.ufm.common.calc.


/**
 * An entity which will be used to hold the data related to SA attributes,
 * Ex: This will be used to read the initial data of SA
 */
@serializable
class SAExportEntity (var  ordType:String,
                   var  distType:String,
                    var art:      Int
                     , var variant:    Int
                  , var gebi:     Int
                  , var dcNo:     Int 
                  , var ordNo:    Long
                  , var expMdls:String //zb_bkz_vertililung.exprot_to_mdls 
                  , var expStore:String //zb_bkz_vertililung.status_export_store
                  , var suppNo:       Int
                  , var soll_menge_1  :   Float
                    , var akt_menge_1  :  Float
                    , var projArtId:  Int 
                    , var stHierLfd:  Int = -1
                    , var tid:      Long = -1l //sales order tid
                    , var tid_lief:   Long = -1l  // salse order tid_lef
                    ,var projId:Int = -1
                    ,var IBC_KZ:Boolean
                    ,var ordDate:java.util.Date
                    ,var delDate:java.util.Date
) {
 def avg = new ArtVarGeb(art, variant, gebi)
}
