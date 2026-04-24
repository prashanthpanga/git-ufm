package net.metrosystems.ufm.common.util

import net.metrosystems.base.util.StateChange
import net.metrosystems.base.util.StateChangeType
import net.metrosystems.base.persistence.DBGlue

/**
 * u can NOT pass days as a parameter to constructor (traits do not have a constructor),
 * but u can create the new class as abstractInnerclass and pass the values
 * e.g.  new Store with LeadTimes("bkz", ... ){
 * var _bestelltag_Mo = rs.getInt("Column1"),
 * var _bestelltag_Di = rs.getInt("Column2"),
 * ... }
 * like that you set the values without a constructor
 *
 */
trait OrderDays extends StateChange {
//  this: DBGlue[_] =>

//  var _bestelltag_Mo2So: String = "0000000"
//  def bestelltag_Mo2So() = _bestelltag_Mo2So
//  def bestelltag_Mo2So(offset: String) = { if (_bestelltag_Mo2So == "0000000") setChangeType(StateChangeType.ADD) else setChangeType(StateChangeType.UPDATE); _bestelltag_Mo2So = offset }
//
//  var _zweitelief_Mo2So: String = "0000000"
//  def zweitelief_Mo2So() = _zweitelief_Mo2So
//  def zweitelief_Mo2So(offset: String) = { if (_zweitelief_Mo2So == "0000000") setChangeType(StateChangeType.ADD) else setChangeType(StateChangeType.UPDATE); _zweitelief_Mo2So = offset }
//
//  def getBestellTag(weekDay: Int): Boolean =  if(_bestelltag_Mo2So.charAt(weekDay) == 1) true else false
//  def getZweiteLief(weekDay: Int): Boolean =  if(_bestelltag_Mo2So.charAt(weekDay) == 1) true else false
  
  var _bestelltag_Mo: Boolean=false
  def bestelltag_Mo() = _bestelltag_Mo
  def bestelltag_Mo_=(flag: Boolean) = {setChangeType(StateChangeType.UPDATE); _bestelltag_Mo = flag }

  var _bestelltag_Di: Boolean=false
  def bestelltag_Di() = _bestelltag_Di
  def bestelltag_Di_=(flag: Boolean) = {setChangeType(StateChangeType.UPDATE); _bestelltag_Di = flag }

  var _bestelltag_Mi: Boolean=false
  def bestelltag_Mi() = _bestelltag_Mi
  def bestelltag_Mi_=(flag: Boolean) = {setChangeType(StateChangeType.UPDATE); _bestelltag_Mi = flag }

  var _bestelltag_Do: Boolean=false
  def bestelltag_Do = _bestelltag_Do
  def bestelltag_Do_=(flag: Boolean) = {setChangeType(StateChangeType.UPDATE); _bestelltag_Do = flag }

  var _bestelltag_Fr: Boolean=false
  def bestelltag_Fr() = _bestelltag_Fr
  def bestelltag_Fr_=(flag: Boolean) = {setChangeType(StateChangeType.UPDATE); _bestelltag_Fr = flag }

  var _bestelltag_Sa: Boolean=false
  def bestelltag_Sa() = _bestelltag_Sa
  def bestelltag_Sa_=(flag: Boolean) = {setChangeType(StateChangeType.UPDATE); _bestelltag_Sa = flag }

  var _bestelltag_So: Boolean=false
  def bestelltag_So() = _bestelltag_So
  def bestelltag_So_=(flag: Boolean) = {setChangeType(StateChangeType.UPDATE); _bestelltag_So = flag }

  var _zweitelief_Mo: Boolean=false
  def zweitelief_Mo() = _zweitelief_Mo
  def zweitelief_Mo_=(flag: Boolean) = {setChangeType(StateChangeType.UPDATE); _zweitelief_Mo = flag }

  var _zweitelief_Di: Boolean=false
  def zweitelief_Di() = _zweitelief_Di
  def zweitelief_Di_=(flag: Boolean) = {setChangeType(StateChangeType.UPDATE); _zweitelief_Di = flag }

  var _zweitelief_Mi: Boolean=false
  def zweitelief_Mi() = _zweitelief_Mi
  def zweitelief_Mi_=(flag: Boolean) = {setChangeType(StateChangeType.UPDATE); _zweitelief_Mi = flag }

  var _zweitelief_Do: Boolean=false
  def zweitelief_Do() = _zweitelief_Do
  def zweitelief_Do_=(flag: Boolean) = {setChangeType(StateChangeType.UPDATE); _zweitelief_Do = flag }

  var _zweitelief_Fr: Boolean=false
  def zweitelief_Fr() = _zweitelief_Fr
  def zweitelief_Fr_=(flag: Boolean) = {setChangeType(StateChangeType.UPDATE); _zweitelief_Fr = flag }

  var _zweitelief_Sa: Boolean=false
  def zweitelief_Sa() = _zweitelief_Sa
  def zweitelief_Sa_=(flag: Boolean) = {setChangeType(StateChangeType.UPDATE); _zweitelief_Sa = flag }

  var _zweitelief_So: Boolean=false
  def zweitelief_So() = _zweitelief_So
  def zweitelief_So_=(flag: Boolean) = {setChangeType(StateChangeType.UPDATE); _zweitelief_So = flag }

}