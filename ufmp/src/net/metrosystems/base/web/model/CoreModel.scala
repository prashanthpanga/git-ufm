package net.metrosystems.base.web.model
import org.apache.wicket.model.IModel
import scala.collection.mutable.ListBuffer

protected[model]
class CoreModel[T](getter: => T, setter: T => Unit) //(implicit man: Manifest[T]) 
  extends IModel[T]  {
  def getObject: T = getter
  def setObject(v: T) {
    if (setter == null)
      throw new UnsupportedOperationException("Tried to set readonly model!")
    setter(v)
  }
  val detach = ()
}
trait KeepPreviousObject[T] extends CoreModel[T] {
  self: IModel[T] =>
  protected var oldVal = getObject
  def getPreviousObject = oldVal
  override def setObject(v: T) {
    oldVal = getObject()
    super.setObject(v)
  } 
}

/**
 * with the below trait one could have a list of old values. 
 * but currently there is no good way how to implement it in a way that the traits can be mixed in during 
 * the creation of the VarModel in the business logic. 
 * nevertheless the code is below so if there is a need to have such a functionality one might use the code 
 * below as a starting point 
 */
//
//trait KeepPreviousObjectList[T] extends KeepPreviousObject[T] {
//  self: IModel[T] =>
//  private var prevList = new ListBuffer[T]()
//  def getPreviousObjectList = prevList  
//  override def setObject(v: T) {
//    super.setObject(v)
//    prevList.+=:( oldVal)
//  }
//}
