package net.metrosystems.base.web.model

import scala.annotation.serializable
import scala.collection.JavaConversions.{ bufferAsJavaList, collectionAsScalaIterable }
import scala.collection.mutable.ArrayBuffer
import org.apache.wicket.model.IModel
import scala.collection.mutable.ListBuffer

final object VarModel {
  def apply[T](getter: => T) = new VarModel[T](getter, null)

  /*
   * Use this to WRAP  a ArrayBuffer in a VarModel
   * Background: Wicket uses ArraLists - which do not have the power of scala Collections ... .
   * as e.g. ListMultipleChoice :
   * public class ListMultipleChoice<T> extends AbstractChoice<Collection<T>,T>
   * the problem is that a Collection is expected, but all Scala Collection classes do NOT extend Collection...
   * 
   * the conversion to Java is done on every getter call  
   * 
   * HINT if you have a real big amount of data (more than 1000 Values), use instead a ArrayList of Scala
   * to avoid the conversion 
   */
  def forList[T](getter: => ArrayBuffer[T]) = {
    val scalaList = getter
		def newGetter(): java.util.List[T] = {
			scalaList
    }
    def newSetter(newlist: java.util.Collection[T]): Unit = {
    	val tmp = ArrayBuffer[T]()
    	tmp.appendAll(newlist)
		scalaList.clear;
		scalaList.addAll(tmp)
    }
		new VarModel[java.util.List[T]](newGetter, newSetter)
  }

	def apply[T](getter: => T, setter: T => Unit) = new VarModel[T](getter, setter)

  def apply[T](getter: => Option[T], setter: Option[T] => Unit, converter: (String) => Option[T]) = {
    def get = {
			
      getter match {
        case None => ""
				case Some(a: String) => a
        case _ => getter.get.toString()
      }
    }
    val set = (str: java.lang.String) => {
      val opt = try {
        converter(str)
      } catch {
				case conversionException: Throwable => { conversionException.printStackTrace(); None }
      }
      setter(opt)
    }

    new VarModel[String](get, set)
  } //end of apply  

	def apply[T](getter: => Option[T], setter: Option[T] => Unit, converter: (String) => Option[T], formatter: (T) => String) = {
      def get = {
      getter match {
        case None => ""
        case Some(a) => formatter(a)
				//        case Some(a) => formatter(a.asInstanceOf[T])        
      }
    }
    val set = (str: java.lang.String) => {
      val opt = try {
        converter(str)
      } catch {
				case _: Throwable => None
      }
      setter(opt)
    }

    new VarModel[String](get, set)
  } //end of apply  

} //end of VarModel object

// implement if you know how to determine the class of T ...
// with IObjectClassAwareModel[T]
// def getObjectClass() = {   
//	val a = manifest[getter.getClass]
//	
//  }
@serializable
@SerialVersionUID(1L)
protected[model] class VarModel[T](getter: => T, setter: T => Unit) //(implicit man: Manifest[T]) 
	extends CoreModel(getter, setter) with KeepPreviousObject[T] //with IObjectClassAwareModel[T]
	{
  // this class just extends the core model which is already generic.
  // Special functionality e.g. formatting and converting is being done in the companion object
  // thus this class body is empty. 
}

