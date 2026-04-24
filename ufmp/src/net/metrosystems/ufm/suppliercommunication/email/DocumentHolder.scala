package net.metrosystems.ufm.suppliercommunication.email

import org.apache.wicket.MarkupContainer
import org.apache.wicket.model.IModel
import java.io.{DataInputStream,InputStream}
import net.metrosystems.base.web.component.util.{ MSCompEnabled, MSCompOnConfigure, MSCompSettings,MSCompVisibility }
import net.metrosystems.base.web.component.util.MSCompSettings.settings
import java.net.{URL,URLConnection}
import scala.collection.JavaConversions._
import net.metrosystems.base.util.UFMLogger.log

object DocumentHolder {

  def apply(sDocTyp: String, aData: Array[Byte], desc: String) = {
    if (sDocTyp == null) throw new RuntimeException("A Doctyp can't be null")
    if (aData == null || aData.length == 0) throw new RuntimeException("A Document to be send must have data")
    new DocumentHolder(sDocTyp, aData, desc)
  }

  def apply(sDocTyp: String, url: URL): DocumentHolder = {
    var aData: Array[Byte] = null
    var desc: String = null
    try {
      aData = url2Buf(url)
      desc = url.getFile().substring(url.getFile().lastIndexOf('/') + 1)
    } catch {
      case e: Exception => log.error("Error in " ,e)
    }
    DocumentHolder(sDocTyp, aData, desc)
  }

  def url2Buf(url: URL): Array[Byte] = {
    val uc = url.openConnection()
    val length = uc.getContentLength()
    val stream = uc.getInputStream()
    val b = Array[Byte]()
    val in = new DataInputStream(stream)
    in.readFully(b)
    if (in != null) in.close()
    b
  }

}

@serializable
class DocumentHolder(var sDocTyp: String, var aData: Array[Byte], var desc: String) {
}



