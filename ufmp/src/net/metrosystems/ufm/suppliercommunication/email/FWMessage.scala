package net.metrosystems.ufm.suppliercommunication.email

import org.apache.wicket.MarkupContainer
import org.apache.wicket.model.IModel
import java.io.{DataInputStream,InputStream}
import net.metrosystems.base.web.component.util.{ MSCompEnabled, MSCompOnConfigure, MSCompSettings,MSCompVisibility}
import net.metrosystems.base.web.component.util.MSCompSettings.settings
import java.net.{URL,URLConnection}
import scala.collection.JavaConversions._
import scala.collection.mutable.ListBuffer

@serializable
case class FWMessage(var to: String, var from: String, var subject: String, var text: String, var bcc: String, var cc: String, var username: String) {

  val documents = ListBuffer[DocumentHolder]()
  def addDocument(oDocHolder: DocumentHolder) = documents.+=(oDocHolder)

  /*
 def getBcc() = mailVo.bcc
  val faxDocTyp: String = null
  val faxNumber: String = null

 // var from = ""
  //var mailVo = MailVO()
  //var username: String = null

  def getCc() = mailVo.cc

  def getSubject() =  mailVo.subject

  def getText() = mailVo.text

  def getTo() = mailVo.to
  
  def getFrom() = from

  def setBcc(bcc: String) = mailVo.bcc_=(bcc)

  def setCc(cc: String) =  mailVo.cc_=(cc)

  def setSubject(subject: String) = mailVo.subject_=(subject)

  def setText(text: String) = mailVo.text_=(text)

  def setTo(to: String) = mailVo.to_=(to)
  
  def setFrom(from: String)  = this.from = from*/
  
}

