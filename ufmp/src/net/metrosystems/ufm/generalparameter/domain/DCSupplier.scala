package net.metrosystems.ufm.generalparameter.domain
import net.metrosystems.base.util.StateChange
import net.metrosystems.base.persistence.Persistable
import net.metrosystems.base.util.StateChangeType
import java.lang.{Boolean => JBoolean}
object DCSupplier {
  val DC_NAME_MAX_LENGTH = 255
  val DC_NUMBER_MAX_LENGTH = 19

  def apply() = new DCSupplier(None, None, None, None,false,false, false, false, false)

}

@serializable /**
   * This class maps the ZB_LAEGER class for DCSupplier screen
   */
case class DCSupplier(_dcSupplierId: Option[Long],
  var _supplierName: Option[String],
  var _supplierNumber: Option[Long], var _storeNumber: Option[Long], var _aggregateStas:JBoolean,var _stasBc:JBoolean, var _dcSatday: JBoolean,var _dcSunday: JBoolean,var _dcHoliday: JBoolean )  
 extends StateChange {

  def supplierName: String = _supplierName match {
    case None => ""
    case Some(s) => s
  }
  def supplierName_(newDCSupplierName: String) = {
    if (getChangeType != StateChangeType.ADD) setChangeType(StateChangeType.UPDATE)
    _supplierName = Option(newDCSupplierName)
  }

  def supplierNumber: Long = _supplierNumber match {
    case None => 0
    case Some(s) => s
  }
  def supplierNumber_(newDCSupplierNumber: Long) = {
    setChangeType(StateChangeType.UPDATE)
    _supplierNumber = Option(newDCSupplierNumber)
  }

   def aggregateStas = _aggregateStas
  def aggregateStas_=(b: JBoolean) : Unit = {
    setChangeType(StateChangeType.UPDATE)
    _aggregateStas = b
  }
   
   def stasBc = _stasBc
  def stasBc_=(b: JBoolean) : Unit = {
    setChangeType(StateChangeType.UPDATE)
    _stasBc = b
  }
   
   def dcSatday=_dcSatday
   
   def dcSatday_=(b: JBoolean) : Unit = {
    setChangeType(StateChangeType.UPDATE)
    _dcSatday = b
  }
    def dcSunday=_dcSunday
   
   def dcSunday_=(b: JBoolean) : Unit = {
    setChangeType(StateChangeType.UPDATE)
    _dcSunday = b
  }
    
     def dcHoliday=_dcHoliday
   
   def dcHoliday_=(b: JBoolean) : Unit = {
    setChangeType(StateChangeType.UPDATE)
    _dcHoliday = b
  }
  def storeNumber: Long = _storeNumber match {
    case None => 0
    case Some(s) => s
  }

  def storeNumber_(newDCStoreNumber: Long) = {
    setChangeType(StateChangeType.UPDATE)
    _storeNumber = Option(newDCStoreNumber)
  }

  

  override def toString = "DC supplier with number " + supplierNumber + " and name " + supplierName +" having store id"+ storeNumber+"stas to mdls"+aggregateStas
}
