package net.metrosystems.ufm.common.util

import java.util.Date

import net.metrosystems.base.util.{StateChange, StateChangeType}

/**
 * trait to be mixed in in Entities to remove boiler plate code
 * It is intendet to use VALs - use it functionally - create a new Entity if the validity changes!
 *
 * Marcus
 */
trait ValidFromTo extends StateChange {

  var fromDate: Option[Date]=None
  def isFromDateExists() = (fromDate != None)
  def from(): Date = if (isFromDateExists)
    fromDate.get
  else
    throw new Exception(" ... cannot read an unset date - use isFromDateGiven() to check")

  def from_=(d: Date) {
//    val changeType = if (fromDate == None) StateChangeType.ADD else StateChangeType.UPDATE
    setChangeType(StateChangeType.UPDATE)
    fromDate = Some(d)
  }

  var toDate: Option[Date]=None
  def isToDateExists() = (toDate != None)
  def to(): Date = if (isToDateExists)
    toDate.get
  else
    throw new Exception(" ... cannot read an unset date - use isToDateGiven() to check")

  def to_=(d: Date) {
//    val changeType = if (toDate == None) StateChangeType.ADD else StateChangeType.UPDATE
    setChangeType(StateChangeType.UPDATE)
    toDate = Some(d)
  }

  def isDateValid(checkDate: Date): Boolean = {
    if (fromDate == None || toDate == None)
      if (from.before(checkDate) && checkDate.after(to))
        true
      else
        false
    else
      false 
      // maybe itwould be a good idea to throw an exception instead?
  }

}