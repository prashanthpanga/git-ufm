package net.metrosystems.ufm.suppliercommunication.email

import scala.collection.JavaConversions._

/*object MailPart {
  
  def apply() = {
    var data: Array[Byte] = null
    var mime_typ: String = null
    var descr: String=null
    new MailPart(data, mime_typ,descr)
  }

}*/

case class MailPart(data: Array[Byte], mimeTyp: String, description: String) { //extends MailPartIF {

 /* def getData() = data

  def getDescription() = descr

  def getMimetype() = mime_typ*/
}

