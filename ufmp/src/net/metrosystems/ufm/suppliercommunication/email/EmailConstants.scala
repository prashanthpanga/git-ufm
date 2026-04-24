package net.metrosystems.ufm.suppliercommunication.email

object EmailConstants extends Enumeration {

  
  val DOCTYP_DOC = "application/msword"

  val DOCTYP_GIF = "image/gif"
    
  val DOCTYP_HTM = "text/html"

  val DOCTYP_JPG = "image/jpeg"

  val DOCTYP_PDF = "application/pdf"
    
  val DOCTYP_PNG = "image/png"
    
  val DOCTYP_PS = "application/postscript"
    
  val DOCTYP_RTF = "application/rtf"
    
  val DOCTYP_TIF = "image/tiff"

  val DOCTYP_TXT = "text/plain"
    
  val DOCTYP_XLS = "application/vnd.ms-excel"

  val DOCTYP_ZIP = "application/x-zip-compressed"
    
  val serialVersionUID = 660355928050598881L

  val FWserialVersionUID = 3670245157854983067L

  val MVserialVersionUID = -7446634635752883926L

  val MMserialVersionUID = -4534801256350100352L

  val TIF = "image/tiff"

  val TXT = "txt/plain"

  val CLAZZNAME = "MailUtility"

  val MAIL_SMTP_HOST = "mail.smtp.host"
  val MAIL_SMTP_PORT = "mail.smtp.port"
  val MAIL_SMTP_STARTTLS_ENABLE = "mail.smtp.starttls.enable"
  val MAIL_SMTP_SSL_PROTOCOLS  = "mail.smtp.ssl.protocols"
  val MAIL_SMTP_AUTH  = "mail.smtp.auth"

  val SERVICE_NOT_IN_REGISTRY = "BusinessServiceLocator.service_not_in_registry"

  val SERVICE_NOT_AVAILABLE = "BusinessServiceLocator.service_not_available"

}
