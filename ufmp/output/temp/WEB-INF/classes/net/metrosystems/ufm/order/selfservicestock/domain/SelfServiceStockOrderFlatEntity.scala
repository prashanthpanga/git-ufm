package net.metrosystems.ufm.order.selfservicestock.domain
import java.util.Date
import java.lang.{Boolean => JBoolean}



/**
 * An entity which will be used to hold the data related to SSSO attributes,
 * Ex: This will be used to read the initial data of SSSO
 */
@serializable
class SelfServiceStockOrderFlatEntity (        
                    var articleNumber:      Int
                  , var variant:    Int
                  , var gebi:     Int
                  , var subSysNumber:     Int
                  , var dcNumber:     Int 
                  , var moq :     Float 
                  , var ordFactor : JBoolean
                  , var ufmOrderPrice:  Float
                  , var ordNo:    Int
                  , var distOrdStatus:String
                  , var distUpdStatus:String
                  , var stockOrderDay:   Date
                  , var stockDeliveryDay:   Date
                  , var distributionDeliveryDay: Date
                  , var distributionOrderDay:   Date
                  , var supplierNumber:       Int
                  , var supplierName:      String
                  , var physicalQuantity:     Option[Float]
                  , var orderQuantity:     Float
                  , var distributedQuantity:    Float
                  , var distributedQuantity1  :   Float
                  , var distributedQuantity2  :   Float
                  , var distributedQuantity3  :   Float
                  , var distributedQuantity4  :   Float
                  , var projectArticleId:  Int 
                  , var salesOrderNumber:   Long
                  , var orgAssignedQuantity:    Float
                  , var exportNumber:        Int
                  , var legacyId:     Long   
                  , var stHierLfd:  Int = -1
                  , var tid:      Long = -1l
                  , var tid_lief:   Long = -1l
                  , var projectVLId:   Int = -1
                  , var projectId:     Long = 0l
                  ,var oldDistributionDeliveryDay: Date = null
                  ,var distributionBestellType: String = null
                    

) {

}// end of OMSDFlatEntity

