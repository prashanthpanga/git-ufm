package net.metrosystems.ufm.ordermaintenance.stocdist.entity

import java.util.Date
import net.metrosystems.base.util.StateChange
import java.lang.{Boolean => JBoolean}

/**
 * An entity which will be used to hold the data related to OMSD attributes,
 * Ex: This will be used to read the initial data of OMSD
 */
@serializable
class OMSDFlatEntity (	 		  
								      var art: 			Int
                                    , var variant: 		Int
									, var gebi: 		Int
									, var subSys: 		Int
									, var dcNo: 		Int 
									, var moq : 		Float	
			                        , var ordFactor : JBoolean
									, var ufmOrdPrice:	Float
									, var ordNo:		Long
									, var distOrdStatus:String
									, var distUpdStatus:String
									, var stocOrdDay: 	Date
									, var stocDelDay: 	Date
									, var distDelDay:	Date
									, var distOrdDay:   Date
									, var suppNo:       Int
									, var suppName:      String
									, var phyQty: 		Option[Float]
									, var ordQty: 		Float
									, var distQty: 		Float
		    						, var distQty1  : 	Float
		    						, var distQty2  : 	Float
		    						, var distQty3  : 	Float
		    						, var distQty4  : 	Float
		    						, var projArtId: 	Int 
		    						, var salesOrdNo: 	Long
		    						, var orgAssQty:    Float
		    						, var expNr:        Int
		    						, var legacyId:     Long   
	    						    , var stHierLfd: 	Int = -1
		    						, var tid: 			Long = -1l
		    						, var tid_lief: 	Long = -1l
		    						, var projVLId: 	Int = -1
		    						, var projId: 		Long = 0l
		    						,var oldDistDelDay: Date = null
		    						,var distBestellTyp: String = null
                    ,var artStatus : String
		    						
                    ,var IBCcheck:Boolean=false
)extends StateChange {

}// end of OMSDFlatEntity
