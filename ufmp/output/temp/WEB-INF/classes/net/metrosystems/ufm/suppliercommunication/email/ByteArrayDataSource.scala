package net.metrosystems.ufm.suppliercommunication.email

import org.apache.wicket.MarkupContainer
import org.apache.wicket.model.IModel
import net.metrosystems.base.web.component.util.{ MSCompEnabled, MSCompOnConfigure, MSCompSettings }
import java.io.{DataInputStream,InputStream,ByteArrayInputStream,IOException,OutputStream,ByteArrayOutputStream}
import java.util.{ArrayList,List,Date}
import javax.activation.{DataHandler,DataSource}
import net.metrosystems.base.web.component.util.MSCompSettings.settings
import net.metrosystems.base.web.component.util.MSCompVisibility
import java.net.{URL,URLConnection}
import scala.collection.JavaConversions._
import scala.collection.mutable.ListBuffer
import net.metrosystems.base.util.UFMLogger.log
import javax.mail.Address
import javax.mail.internet._

object ByteArrayDataSource {

 def apply(data: Array[Byte], types: String) =  new ByteArrayDataSource(data, types)
  
 /* def apply(): ByteArrayDataSource = {
    var types: String = null
    var data: Array[Byte] = null
    ByteArrayDataSource(data, types)
  }*/
  }

@serializable
class ByteArrayDataSource(var data: Array[Byte], var types: String) extends DataSource {
 
  def getContentType() =  types
 
  def getInputStream() = {
    if (data == null) log.error("ByteArrayDataSource.getInputStream have no data") 
    new ByteArrayInputStream(data)
  }

  def getName() = "dummy" 

  def getOutputStream() = new ByteArrayOutputStream()
}
