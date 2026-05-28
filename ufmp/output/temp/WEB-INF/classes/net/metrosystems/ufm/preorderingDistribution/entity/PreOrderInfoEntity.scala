package net.metrosystems.ufm.preorderingDistribution.entity

import java.util.Date
import net.metrosystems.ufm.common.calc.ArtVarGeb
import scala.collection.mutable.ArrayBuffer
import net.metrosystems.base.util.DateUtil
import com.google.gson.Gson
import scala.collection.mutable.ListBuffer
@serializable
case class PreOrderInfoEntity(var Id:Int,
  var salesDateTO:Date,
  var salesDateFrom:Date,
  var cw:Int,
  var storeCaptureTo:Date,
  var storeCaptureFrom:Date,
  var cot:String,
  var description:String,
  var osOrFixed: String,
  var status:String
  
  ) {
  
  var artInfo: ListBuffer[PreOrderArticleInfo] = ListBuffer[PreOrderArticleInfo] ()
  var calculatedStrDelDay=new  java.util.HashMap[Date, Date]()
 
}



