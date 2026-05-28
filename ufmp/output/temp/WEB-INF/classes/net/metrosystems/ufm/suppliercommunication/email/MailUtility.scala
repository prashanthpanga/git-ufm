package net.metrosystems.ufm.suppliercommunication.email

import org.apache.wicket.MarkupContainer
import org.apache.wicket.model.IModel
import java.net.{ URL, URLConnection }
import net.metrosystems.base.web.component.util.{ MSCompEnabled, MSCompOnConfigure, MSCompSettings, MSCompVisibility }
import scala.collection.mutable.{ ListBuffer, HashMap }
import java.io.{ InputStream, DataInputStream }
import javax.mail.internet.{ MimeBodyPart, MimeMultipart, InternetAddress, MimeMessage, MimeUtility }
import java.util.{ Iterator, Properties, Date }
import net.metrosystems.base.web.component.util.MSCompSettings.settings
import net.metrosystems.base.web.{ RootApp, RootAppConstants }
import scala.collection.JavaConversions._
import net.metrosystems.base.util.UFMLogger.log
import javax.mail.Session
import javax.activation.DataHandler
import javax.mail.Authenticator // For authentication
import javax.mail.PasswordAuthentication // For credentials

object MailUtility {

  //var service: MailService = MailService()
  var mailSession: Session = null

  /**Create mail and send to the recipient*/
  def createAndSend(to: String, cc: Array[String], from: String, subject: String, msg: String):ListBuffer[String] = {
    try {
      val msgs = ListBuffer[String]()
      val mail = MailMessage(to)
      mail.subject_=(subject)
      mail.message_=(msg)
      mail.from_=(from)
      if (cc != null) for (i <- 1 to cc.length) mail.addCCRecipient(cc(i))
      msgs.++=(sendMail(mail))
    } catch {
      case e: Exception => {
        log.error("createAndSend is failed")
        var host = ""
        if (mailSession != null && mailSession.getProperties() != null) {
          val props = mailSession.getProperties()
          if (props != null) host = props.getProperty(EmailConstants.MAIL_SMTP_HOST)
          }
        log.error("Exception occurred in createAndSend")
        throw e
      }
    }
  }

  /**Create the mail and send to the recipient */
  //Not used method
  def createAndSend(to: String, cc: Array[String], from: String, subject: String, msg: String, mailService: String) = {
    try {
      val mail = MailMessage(to)
      mail.subject_=(subject)
      mail.message_=(msg)
      mail.from_=(from)
      if (cc != null) for (i <- 1 to cc.length) mail.addCCRecipient(cc(i))
      sendMail(mail)
    } catch {
      case e: Exception => {
        log.error("createAndSend is failed")
        var host = ""
        if (mailSession != null
          && mailSession.getProperties() != null) {
          val props = mailSession.getProperties()
          if (props != null) host = props.getProperty(EmailConstants.MAIL_SMTP_HOST)
          }
        log.error("Exception occurred in createAndSend of MailUtility" ,e)
        }
      }
    }

  def creteMailMessage(to: String) = MailMessage(to)

  def error(obj: Object, th: Throwable) {
    try {
      var message = obj.toString()
      if (th != null) {
        message += "Exc.:" + th.getMessage()
      }
      log.error(EmailConstants.CLAZZNAME + ".error:" + obj.toString())
    } catch {
      case e: Exception => log.error("Creating probelm in MailUtility")
    }
  }

  def info(obj: Object) {
    try {
      log.info(EmailConstants.CLAZZNAME + ".info:" + obj.toString())
    } catch {
      case e: Exception => log.error("Creating probelm in MailUtility",e)
    }

  }

  def warn(obj: Object): Unit = {
    try {
      log.warn(EmailConstants.CLAZZNAME + ".warn:" + obj.toString())
    } catch {
      case e: Exception => log.error("Creating probelm in warn of MailUtility",e)
    }
  }

  def isValidMailAddress(addr: String): Boolean = {
    var isvalid = true
    try {
      new InternetAddress(addr)
    } catch {
      case e: Exception => {
        log.error("Not valid Mail Address :" ,e)
        isvalid = false
      } // address is not valid
    }
    isvalid
  }

  def mailService() = {
    /*if (service == null) {
      log.error("EmailConstants.CLAZZNAME MailService isNull")
    }*/
    val mailSmtpHost = System.getProperty(EmailConstants.MAIL_SMTP_HOST)
    val props = new Properties()
    props.put(EmailConstants.MAIL_SMTP_HOST, mailSmtpHost)
    mailSession = Session.getDefaultInstance(props, null)
    //service
  }

  def mailService(mailSmtpHost: String) = {
    //if (service == null) log.error("EmailConstants.CLAZZNAME MailService is Null")
    val props = new Properties()
    props.put(EmailConstants.MAIL_SMTP_HOST, mailSmtpHost)
    mailSession = Session.getDefaultInstance(props, null)
    //service
  }

  /**Create the mail and send to the recipient */
  def createAndSend(document: FWMessage, ack: Boolean): ListBuffer[String] = {
    var msgs = ListBuffer[String]()
    try {
      val mail = MailMessage()
      mail.subject_=(document.subject)
      mail.message_=(document.text)
      mail.from_=(document.from)
	  if(document.to.contains(';')) mail.addRecipients(document.to) 
	  else mail.addRecipient(document.to)          
    if (document.cc != null) mail.addCCRecipient(document.cc)
      if (document.bcc != null) mail.addBCCRecipient(document.bcc)
      if (document.documents != null) {
        var iter: Iterator[DocumentHolder] = document.documents.iterator()
        while (iter.hasNext()) {
          val element = iter.next()
          //var part = MailPart(element.aData, element.sDocTyp, element.desc)
          mail.addMailPart(MailPart(element.aData, element.sDocTyp, element.desc))
        }
      }
      sendMail(mail)
      if (ack) createAndSend(document.from, null, document.from, "Your email send succesfull!", "Congratulation! Your e-mail was send to: " + document.to)
    } catch {
      case e: Exception => {
        if (document != null)
          try {
            msgs = createAndSend(document.from, null, document.from, "Your email  bounced!", "Check you recipient: " + document.to)
          } catch {
            case e1: Exception => log.error("Error while trying to send mail.",e1)
          }
      }
    }
    msgs
  }

  //def registerService(serv: MailService) = service = serv

  /**Send Mail with Message*/
  def sendMail(mail: MailMessage): ListBuffer[String] = {
    val msgs = ListBuffer[String]()
    var msg: javax.mail.Message=null
   
    try {
      if(!RootApp.isMailConsiderSmtpHost.equals("J")){
        val mailSmtpHost = RootApp.isMailSmtpHost
        val mailSmtpPort = RootApp.isMailSmtpPort
        val mailSmtpUserID = RootApp.isMailSmtpUserID
        val mailSmtpPassword = RootApp.isMailSmtpPassword
        val decryptPassword = CryptoUtil.decrypt(mailSmtpPassword)
        val props = new Properties()
        props.put(EmailConstants.MAIL_SMTP_HOST, mailSmtpHost)
        props.put(EmailConstants.MAIL_SMTP_PORT, mailSmtpPort)
        props.put(EmailConstants.MAIL_SMTP_STARTTLS_ENABLE, "true")
        props.put(EmailConstants.MAIL_SMTP_SSL_PROTOCOLS, "TLSv1.2")
        props.put(EmailConstants.MAIL_SMTP_AUTH, "true")
        val session = Session.getInstance(props, new Authenticator {
          override def getPasswordAuthentication = {
            new PasswordAuthentication(mailSmtpUserID, decryptPassword)
          }
        })
        msg = new MimeMessage(session)
        log.info("send mail with message through:" + RootApp.isMailSmtpHost)
      }
      else{
        // get Mailsession
        val session: Session = mailSession
        // create a message
        msg = new MimeMessage(session)
        log.info("send mail with message through:" + RootApp.isMailSmtpHost)
      }

      //************************************************************************
      //DCA: new encoding for foreign characters
      val encoding = "8bit"
      val charset = "UTF-8"
      val contentType = "text/plain"
      val subjectEncoding = "Q"

      msg.setHeader("Content-Type", contentType + "; charset=" + charset)
      msg.setHeader("Content-Transfer-Encoding", encoding)
     if (mail.from != null) msg.setHeader("Disposition-Notification-To", mail.from)
      //************************************************************************

      // ---------------------------------
      // set addresses
      // ---------------------------------
      if (mail.from != null) msg.setFrom(new javax.mail.internet.InternetAddress(mail.from))

      for (i <- 1 to mail.recipient.length) {
        var adr = mail.recipient(i - 1)
        msg.addRecipient(javax.mail.Message.RecipientType.TO, new javax.mail.internet.InternetAddress(adr))
      }
      for (i <- 1 to mail.ccRecipient.length) {
        var adr = mail.ccRecipient(i - 1)
        if (adr != null)
          msg.addRecipient(javax.mail.Message.RecipientType.CC, new javax.mail.internet.InternetAddress(adr))
      }
      for (i <- 1 to mail.bccRecipient.length) {
        var adr = mail.bccRecipient(i - 1)
        if (adr != null)
          msg.addRecipient(javax.mail.Message.RecipientType.BCC, new InternetAddress(adr))
      }

      // actual date
      msg.setSentDate(new Date())

      // Setting the Subject and Content Type
      if (mail.subject != null) {
        //************************************************************************
        //DCA: new encoding for foreign characters
        msg.setSubject(MimeUtility.encodeText(mail.subject, charset, subjectEncoding))
        //************************************************************************
      }
      // -------------------------------------
      // create bodies
      // -------------------------------------
      val mp: javax.mail.Multipart = new MimeMultipart()

      // -------------------------------------
      // Text
      // -------------------------------------
      if (mail.message != null) {
        val bp1: javax.mail.BodyPart = new MimeBodyPart()

        //************************************************************************
        //DCA: new encoding for foreign characters
        bp1.setHeader("Content-Type", contentType + "; charset=" + charset)
        bp1.setHeader("Content-Transfer-Encoding", encoding)
        bp1.setContent(mail.message, contentType + "; charset=" + charset)
        //************************************************************************
        mp.addBodyPart(bp1)
      }

      // -------------------------------------
      // additional Attachments
      // -------------------------------------
       if(mail.mailPartArr != null) {
        val tmpArr: Array[MailPart] = mail.mailPartArr

        for (i <- 1 to tmpArr.length) {
          val tmp: MailPart = tmpArr(i - 1)
          val bp: javax.mail.BodyPart = new MimeBodyPart()

          if (checkMimeType(tmp.mimeTyp)) {
            bp.setDataHandler(new DataHandler(ByteArrayDataSource(tmp.data, tmp.mimeTyp)))
            bp.setFileName(tmp.description)
          } else log.error("Bad attachment mime Type")

          bp.setDescription(tmp.description)
          mp.addBodyPart(bp)
        }
      }
      msg.setSentDate(new Date())
      msg.setContent(mp)
      javax.mail.Transport.send(msg)

    } catch {
      case ex: Exception => {
        log.error("Error while trying to send mail.(Previous Message:" ,ex)
        msgs.+=("Your email is bounced!, Please Check you recipient")
      }
    }
    msgs
  }

  /**Check Mime Type or File type Extention*/

  def checkMimeType(typ: String): Boolean = {
    var isSameType = false
    typ match {
      case EmailConstants.DOCTYP_DOC => isSameType = true
      case EmailConstants.DOCTYP_PDF => isSameType = true
      case EmailConstants.DOCTYP_PNG => isSameType = true
      case EmailConstants.DOCTYP_XLS => isSameType = true
      case EmailConstants.DOCTYP_ZIP => isSameType = true
      case EmailConstants.DOCTYP_GIF => isSameType = true
      case EmailConstants.DOCTYP_JPG => isSameType = true
      case EmailConstants.DOCTYP_HTM => isSameType = true
      case EmailConstants.DOCTYP_PS => isSameType = true
      case EmailConstants.DOCTYP_RTF => isSameType = true
      case EmailConstants.DOCTYP_TIF => isSameType = true
      case EmailConstants.TIF => isSameType = true
      case EmailConstants.TXT => isSameType = true
      case _ => isSameType = false
    } //end of match
    isSameType
  }

}
