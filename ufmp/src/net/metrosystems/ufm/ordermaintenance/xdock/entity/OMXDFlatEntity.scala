package net.metrosystems.ufm.ordermaintenance.xdock.entity

import java.util.Date
import net.metrosystems.base.util.StateChange
import java.lang.{Boolean => JBoolean}

/**
 * An entity which will be used to hold the data related to OMSD attributes,
 * Ex: This will be used to read the initial data of OMSD
 */
@serializable
class OMXDFlatEntity (	 		  
								      var art: 			Int
                                    , var variant: 		Int
									, var gebi: 		Int
									, var subSys: 		Int
									, var dcMoq : 		Float	
			                        , var dcOrdFactor : JBoolean	
									, var dcNo: 		Int 
									, var ufmOrdPrice:	Float
									, var ordNo:		Long
									, var ordStatus:String //zb_bestullung.bestell_status
									, var distOrdStatus:String //zb_bkz_vertililung.exprot_to_mdls 
									, var distUpdStatus:String //zb_bkz_vertililung.status
									, var stocOrdDay: 	Date
									, var stocDelDay: 	Date
									, var distDelDay:	Date
									, var distOrdDay:Date      //zb_bestullung.bestell_dat for distribution
									, var suppNo:       Int
									, var suppName:      String
		    						, var distQty1  : 	Float
		    						, var distQty2  : 	Float
		    						, var distQty3  : 	Float
		    						, var distQty4  : 	Float
		    						, var projArtId: 	Int 
		    						, var salesOrdNo: 	Long
		    						, var orgDistQty:    Float
		    						, var expNr:        Int
		    						, var ordType:      String   
	    						    , var stHierLfd: 	Int = -1
		    						, var tid: 			Long = -1l
		    						, var tid_lief: 	Long = -1l
		    						, var projId:       Long= 0l  
		    						,var oldStocDelDay: Date = null
		    						,var IBCcheck:Boolean=false
		    						,var wws_head_status:Int=0
                    ,var wws_child_status:Int=0
)extends StateChange {

}// end of OMSDFlatEntity
