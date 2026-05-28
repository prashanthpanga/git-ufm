package net.metrosystems.ufm.generalparameter.web

import net.metrosystems.ufm.generalparameter.domain.DCSupplier
import net.metrosystems.base.util.StateChange
import net.metrosystems.base.util.StateChangeType
import java.lang.{Boolean => JBoolean}
object DCSupplierWeb {
  def apply() = new DCSupplierWeb(None, None, None, None, None, true,false,false,false,false)
  def apply(dcSupplier: DCSupplier) = {
    new DCSupplierWeb(dcSupplier._dcSupplierId, dcSupplier._supplierName, dcSupplier._supplierNumber, dcSupplier._storeNumber, None,dcSupplier._aggregateStas,dcSupplier._stasBc,dcSupplier._dcSatday,dcSupplier._dcSunday,dcSupplier._dcHoliday)
  }
}

class DCSupplierWeb(_dcSupplierId: Option[Long],
  _supplierName: Option[String],
  _supplierNumber: Option[Long],
  _storeNumber: Option[Long],
  var _storeName: Option[String], 
   _aggregateStas:JBoolean, 
   _stasBc:JBoolean,
   _dcSatday: Boolean ,
    _dcSunday: Boolean,  _dcHoliday: Boolean )  extends DCSupplier(_dcSupplierId,
    _supplierName,
    _supplierNumber,
    _storeNumber,
    _aggregateStas,
    _stasBc,
    _dcSatday,
    _dcSunday,
    _dcHoliday) with StateChange {
 val dcSupplier = DCSupplier(_dcSupplierId,
    _supplierName,
    _supplierNumber, _storeNumber,_aggregateStas,_stasBc,_dcSatday,_dcSunday,_dcHoliday)


  def storeName: String = _storeName match {
    case None => ""
    case Some(s) => s
  }
  def storeName_(newDCstoreName: String) = {
    if (getChangeType != StateChangeType.ADD){ 
     setChangeType(StateChangeType.UPDATE)
    }
     _storeName = Option(newDCstoreName)
    
  }
  
    
  def storeNumberString = {
   
    if(storeNumber==0){
      ""
    }   else{
      storeNumber.toString
    } 
  }
}