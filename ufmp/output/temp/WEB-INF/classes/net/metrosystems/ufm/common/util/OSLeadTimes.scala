package net.metrosystems.ufm.common.util

import net.metrosystems.base.util.{StateChange, StateChangeType}

/**
 * u can NOT pass days as a parameter to constructor (traits do not have a constructor),
 * but u can create the new class as abstractInnerclass and pass the values
 * e.g.  new Store with LeadTimes("bkz", ... ){
 * var _lieferzeit1_Mo = rs.getInt("Column1"),
 * var _lieferzeit1_Di = rs.getInt("Column2"),
 * ... }
 * like that you set the values without a constructor
 *
 */
trait OSLeadTimes extends StateChange {
//  this: DBGlue[_] =>

  var _lieferzeit1_Mo: Option[Int] = None
  def lieferzeit1_Mo() = _lieferzeit1_Mo
  def lieferzeit1_Mo(offset: Option[Int]) = {setChangeType(StateChangeType.UPDATE); _lieferzeit1_Mo = offset }

  var _lieferzeit1_Di: Option[Int] = None
  def lieferzeit1_Di() = _lieferzeit1_Di
  def lieferzeit1_Di(offset: Option[Int]) = {setChangeType(StateChangeType.UPDATE); _lieferzeit1_Di = offset }

  var _lieferzeit1_Mi: Option[Int] = None
  def lieferzeit1_Mi() = _lieferzeit1_Mi
  def lieferzeit1_Mi(offset: Option[Int]) = {setChangeType(StateChangeType.UPDATE); _lieferzeit1_Mi = offset }

  var _lieferzeit1_Do: Option[Int] = None
  def lieferzeit1_Do = _lieferzeit1_Do
  def lieferzeit1_Do(offset: Option[Int]) = {setChangeType(StateChangeType.UPDATE); _lieferzeit1_Do = offset }

  var _lieferzeit1_Fr: Option[Int] = None
  def lieferzeit1_Fr() = _lieferzeit1_Fr
  def lieferzeit1_Fr(offset: Option[Int]) = {setChangeType(StateChangeType.UPDATE); _lieferzeit1_Fr = offset }

  var _lieferzeit1_Sa: Option[Int] = None
  def lieferzeit1_Sa() = _lieferzeit1_Sa
  def lieferzeit1_Sa(offset: Option[Int]) = {setChangeType(StateChangeType.UPDATE); _lieferzeit1_Sa = offset }

  var _lieferzeit1_So: Option[Int] = None
  def lieferzeit1_So() = _lieferzeit1_So
  def lieferzeit1_So(offset: Option[Int]) = {setChangeType(StateChangeType.UPDATE); _lieferzeit1_So = offset }

  var _lieferzeit2_Mo: Option[Int] = None
  def lieferzeit2_Mo() = _lieferzeit2_Mo
  def lieferzeit2_Mo(offset: Option[Int]) = {setChangeType(StateChangeType.UPDATE); _lieferzeit2_Mo = offset }

  var _lieferzeit2_Di: Option[Int] = None
  def lieferzeit2_Di() = _lieferzeit2_Di
  def lieferzeit2_Di(offset: Option[Int]) = {setChangeType(StateChangeType.UPDATE); _lieferzeit2_Di = offset }

  var _lieferzeit2_Mi: Option[Int] = None
  def lieferzeit2_Mi() = _lieferzeit2_Mi
  def lieferzeit2_Mi(offset: Option[Int]) = {setChangeType(StateChangeType.UPDATE); _lieferzeit2_Mi = offset }

  var _lieferzeit2_Do: Option[Int] = None
  def lieferzeit2_Do() = _lieferzeit2_Do
  def lieferzeit2_Do(offset: Option[Int]) = {setChangeType(StateChangeType.UPDATE); _lieferzeit2_Do = offset }

  var _lieferzeit2_Fr: Option[Int] = None
  def lieferzeit2_Fr() = _lieferzeit2_Fr 
  def lieferzeit2_Fr(offset: Option[Int]) = {setChangeType(StateChangeType.UPDATE); _lieferzeit2_Fr = offset }

  var _lieferzeit2_Sa: Option[Int] = None
  def lieferzeit2_Sa() = _lieferzeit2_Sa
  def lieferzeit2_Sa(offset: Option[Int]) = {setChangeType(StateChangeType.UPDATE); _lieferzeit2_Sa = offset }

  var _lieferzeit2_So: Option[Int] = None
  def lieferzeit2_So() = _lieferzeit2_So
  def lieferzeit2_So(offset: Option[Int]) = {setChangeType(StateChangeType.UPDATE); _lieferzeit2_So = offset }

}