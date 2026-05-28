package net.metrosystems.ufm.supplierassignment.entity

import java.lang.{Boolean => JBoolean}
import java.util.Date
import scala.annotation.serializable
import net.metrosystems.base.util.DateUtil.getDate
import net.metrosystems.base.util.DateUtil.getQueryDate
import net.metrosystems.base.web.RootAppConstants
import net.metrosystems.base.util.DateUtil
import scala.collection.mutable.ListBuffer

@serializable 
case class SuppAssSelectedEntity( var sg: Int
                                 ,var puar : Int
                                 ,var projektID: Int
                                 ,var artNo : Int
								 ,var varNo : Int
								 ,var bundleNo : Int
                 ,var sortText : String
                 ,var sizeText : String
                 ,var subSys: Int
								 ,var desc: String = ""
                 ,var cbb: Int
								 ,var orderDate: Date
								 ,var deliveryDaySID : Date = new Date()
								 ,var cutOffTime : Int = 1
								 ,var dc: Int = 0
								 ,var dcmoq: Float = 0 
								 ,var dcMoqFactor:Boolean =false
								 ,var storeQty: Float = 0f
								 ,var orderQty: Float = 0f
								 ,var remStock: Float = 0f
               					 ,var merchGrp:String=""
								 ,var storeList :List[SuppAssStoreEntity] = List()
    ) {
	

	
}//end of entity class.