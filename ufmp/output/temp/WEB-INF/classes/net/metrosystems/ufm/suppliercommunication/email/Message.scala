package net.metrosystems.ufm.suppliercommunication.email

import java.util.{ArrayList,List,Arrays}
import scala.collection.JavaConversions._

@serializable
case class Message(var msg:String, var params:Array[String]){
	
}
