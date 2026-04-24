package net.metrosystems.ufm.storeordertransfer.entity
import scala.annotation.serializable
import java.util.Date

@serializable
case class StOrdTransEntity(var timeFlag:Int ,
							var cutOffTime1:String ,
							var cutOffTime2:String ,
							var sid:Int ,
              var strLieflfd:Int,
              var boxInfo:Int,
							var storeName:String,
              var storeImpCot1Check:Boolean,
               var storeImpCot2Check:Boolean,
               var savedCutOffTime1:String="" ,
               var savedCutOffTime2:String="" 
               )  {
  var box1:Int = 0
  var box2:Int = 0
}