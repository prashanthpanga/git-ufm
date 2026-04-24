package net.metrosystems.ufm.suppliercommunication.email

import org.apache.wicket.MarkupContainer
import org.apache.wicket.model.IModel
import java.util.{ ArrayList, List }
import java.io.{ DataInputStream, InputStream }
import java.net.{ URL, URLConnection }
import net.metrosystems.base.web.component.util.{ MSCompEnabled, MSCompOnConfigure, MSCompSettings, MSCompVisibility }
import net.metrosystems.base.web.component.util.MSCompSettings.settings
import scala.collection.JavaConversions._
import scala.collection.mutable.ListBuffer

object MailMessage {
  def apply(recipientTo: String) = new MailMessage(recipientTo)
  def apply(): MailMessage = MailMessage(null)
  }

@serializable
class MailMessage(recipientTo: String) {

  var recipient = Array[String]()

  /**Add the recipient when create the class*/
  if (recipientTo != null) addRecipient(recipientTo)

  var bccRecipient = Array[String]()

  var ccRecipient = Array[String]()

  var from = ""

  var mailPartArr: Array[MailPart] = null

  var message = ""

  var subject = ""

  def addBCCRecipient(rec: String) = {
    if (MailUtility.isValidMailAddress(rec)) {
    val old_size: Int = 0
    var tmp_arr: Array[String] = new Array[String](old_size + 1)
    for (i <- 1 to old_size) {
      tmp_arr(i) = bccRecipient(i)
    }
    tmp_arr(old_size) = rec
    bccRecipient = tmp_arr
    } else MailUtility.warn("Address >" + rec + "< is no valid InternetAddress.")
  }

  def addCCRecipient(rec: String) = {
    if (MailUtility.isValidMailAddress(rec)) {
    val old_size: Int = 0
    val tmp_arr: Array[String] = new Array[String](old_size + 1)
      for (i <- 1 to old_size) tmp_arr(i) = ccRecipient(i)
    tmp_arr(old_size) = rec
    ccRecipient = tmp_arr
    } else MailUtility.warn("Address >" + rec + "< is no valid InternetAddress.")
  }

  def addMailPart(mp: MailPart) = {
    val size_old: Int = 0
    val tmp: Array[MailPart] = new Array(size_old + 1)
    for (i <- 1 to size_old) tmp(i) = mailPartArr(i)
    tmp(size_old) = mp
    mailPartArr = tmp
  }

  def addRecipient(rec: String) = {
    if (MailUtility.isValidMailAddress(rec)) {
    val old_size: Int = 0
    val tmp_arr: Array[String] = new Array[String](old_size + 1)
      for (i <- 1 to old_size) tmp_arr(i) = recipient(i)
    tmp_arr(old_size) = rec
    recipient = tmp_arr
    } else MailUtility.warn("Address >" + rec + "< is no valid InternetAddress.")
    
  }
    
  /*  def addRecipients(rec: String) = {
     if (MailUtility.isValidMailAddress(rec)) {
   recipient.addString(new StringBuilder(rec))
    } else MailUtility.warn("Address >" + rec + "< is no valid InternetAddress.")
  }
*/
  def addRecipients(mailids: String) =
    {
      val lis = mailids.split(';')
      lis.foreach({ ele =>
        if (MailUtility.isValidMailAddress(ele)) {
          recipient = recipient :+ ele
        } else MailUtility.warn("Address >" + ele + "< is no valid InternetAddress.")
      })
}  
  
  
  

}
