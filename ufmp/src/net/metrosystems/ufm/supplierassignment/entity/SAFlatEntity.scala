package net.metrosystems.ufm.supplierassignment.entity

import java.lang.{Boolean => JBoolean}
import java.util.Date
import net.metrosystems.ufm.common.calc.ArtVarGeb

/**
 * An entity which will be used to hold the data related to SA attributes,
 * Ex: This will be used to read the initial data of SA
 */
@serializable
class SAFlatEntity (	 		     var  ordType:String,
									 var  salesType:String,
								      var art: 			Int
                                    , var variant: 		Int
									, var gebi: 		Int
									, var subSys: 		Int
									, var dcMoq : 		Float	
			                        , var dcOrdFactor : JBoolean	
									, var dcNo: 		Int 
									, var ordNo:		Long
									, var expMdls:String //zb_bkz_vertililung.exprot_to_mdls 
									, var expStore:String //zb_bkz_vertililung.status_export_store
									, var salesOrdDay: 	Date
									, var salesDelDay: 	Date
									//, var distOrdDay:Date      //zb_bestullung.bestell_dat for distribution
									, var suppNo:       Int
									, var soll_menge_1  : 	Float
		    						/*, var soll_menge_2  : 	Float
		    						, var soll_menge_3  : 	Float
		    						, var soll_menge_4  : 	Float*/
		    						, var akt_menge_1  : 	Float
		    						/*, var akt_menge_2  : 	Float
		    						, var akt_menge_3  : 	Float
		    						, var akt_menge_4  : 	Float*/
		    						, var projArtId: 	Int 
		    						, var stOrdNr1: 	Long
		    						, var stOrdPos1: 	Long
		    						, var stHierLfd: 	Int = -1
	    						    , var sid:Int
	    						    , var stName:String
		    						, var tid: 			Long = -1l //sales order tid
		    						, var tid_lief: 	Long = -1l  // salse order tid_lef
		    						, var dsdRef:    String
		    						, var ordStatus:String = "" //zb_bestullung.bestell_status
		    						, var fixed:Boolean = false
                    , var IBCheck:Boolean = false
) {
  def avg = new ArtVarGeb(art, variant, gebi)
}
