package net.metrosystems.ufm.common.util

import net.metrosystems.base.util.{ StateChange, StateChangeType }
import java.util.Date
import java.util.Calendar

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
trait LeadTimes extends StateChange {
  this: OrderDays =>

  def LT1: Option[Int]
  def LT1_=(i: Option[Int]): Unit

  def LT2: Option[Int]
  def LT2_=(i: Option[Int]): Unit

  def getLeadTime(d: Date): (Option[Int], Option[Int],Option[Int]) = {
    var cal = Calendar.getInstance
    cal.setTime(d)

    val (templt1, templt2,templt3) = cal.get(Calendar.DAY_OF_WEEK) match {
      case Calendar.MONDAY =>
        (if (bestelltag_Mo) {
          lieferzeit1_Mo match {
            case Some(x) => Some(x)
            case None => LT1
          }
        } else None,
          if (zweitelief_Mo) {
            lieferzeit2_Mo match {
              case Some(x) => Some(x)
              case None => LT2
            }
          } else None, 
          bestelltag_Mo match {
            case true => None
            case false => LT1
          })
      case Calendar.TUESDAY =>
        (if (bestelltag_Di) {
          lieferzeit1_Di match {
            case Some(x) => Some(x)
            case None => LT1
          }
        } else None,
          if (zweitelief_Di) {
            lieferzeit2_Di match {
              case Some(x) => Some(x)
              case None => LT2
            }
          } else None,
            bestelltag_Di match {
            case true => None
            case false => LT1
          })
      case Calendar.WEDNESDAY =>
        (if (bestelltag_Mi) {
          lieferzeit1_Mi match {
            case Some(x) => Some(x)
            case None => LT1
          }
        } else None,
          if (zweitelief_Mi) {
            lieferzeit2_Mi match {
              case Some(x) => Some(x)
              case None => LT2
            }
          } else None,
          bestelltag_Mi match {
            case true => None
            case false => LT1
          })
      case Calendar.THURSDAY =>
        (if (bestelltag_Do) {
          lieferzeit1_Do match {
            case Some(x) => Some(x)
            case None => LT1
          }
        } else None,
          if (zweitelief_Do) {
            lieferzeit2_Do match {
              case Some(x) => Some(x)
              case None => LT2
            }
          } else None,
           bestelltag_Do match {
            case true => None
            case false => LT1
          })
      case Calendar.FRIDAY =>
        (if (bestelltag_Fr) {
          lieferzeit1_Fr match {
            case Some(x) => Some(x)
            case None => LT1
          }
        } else None,
          if (zweitelief_Fr) {
            lieferzeit2_Fr match {
              case Some(x) => Some(x)
              case None => LT2
            }
          } else None,
          bestelltag_Fr match {
            case true => None
            case false => LT1
          })
      case Calendar.SATURDAY =>
        (if (bestelltag_Sa) {
          lieferzeit1_Sa match {
            case Some(x) => Some(x)
            case None => LT1
          }
        } else None,
          if (zweitelief_Sa) {
            lieferzeit2_Sa match {
              case Some(x) => Some(x)
              case None => LT2
            }
          } else None,
           bestelltag_Sa match {
            case true => None
            case false => LT1
          })
      case Calendar.SUNDAY =>
        (if (bestelltag_So) {
          lieferzeit1_So match {
            case Some(x) => Some(x)
            case None => LT1
          }
        } else None,
          if (zweitelief_So) {
            lieferzeit2_So match {
              case Some(x) => Some(x)
              case None => LT2
            }
          } else None,
          bestelltag_So match {
            case true => None
            case false => LT1
          })
    }
    (templt1, templt2,templt3)
  }

  var _lieferzeit1_Mo: Option[Int] = None
  def lieferzeit1_Mo() = _lieferzeit1_Mo
  def lieferzeit1_Mo_=(i: Option[Int]) = { setChangeType(StateChangeType.UPDATE); _lieferzeit1_Mo = i }

  var _lieferzeit1_Di: Option[Int] = None
  def lieferzeit1_Di() = _lieferzeit1_Di
  def lieferzeit1_Di_=(i: Option[Int]) = { setChangeType(StateChangeType.UPDATE); _lieferzeit1_Di = i }

  var _lieferzeit1_Mi: Option[Int] = None
  def lieferzeit1_Mi() = _lieferzeit1_Mi
  def lieferzeit1_Mi_=(i: Option[Int]) = { setChangeType(StateChangeType.UPDATE); _lieferzeit1_Mi = i }

  var _lieferzeit1_Do: Option[Int] = None
  def lieferzeit1_Do = _lieferzeit1_Do
  def lieferzeit1_Do_=(i: Option[Int]) = { setChangeType(StateChangeType.UPDATE); _lieferzeit1_Do = i }

  var _lieferzeit1_Fr: Option[Int] = None
  def lieferzeit1_Fr() = _lieferzeit1_Fr
  def lieferzeit1_Fr_=(i: Option[Int]) = { setChangeType(StateChangeType.UPDATE); _lieferzeit1_Fr = i }

  var _lieferzeit1_Sa: Option[Int] = None
  def lieferzeit1_Sa() = _lieferzeit1_Sa
  def lieferzeit1_Sa_=(i: Option[Int]) = { setChangeType(StateChangeType.UPDATE); _lieferzeit1_Sa = i }

  var _lieferzeit1_So: Option[Int] = None
  def lieferzeit1_So() = _lieferzeit1_So
  def lieferzeit1_So_=(i: Option[Int]) = { setChangeType(StateChangeType.UPDATE); _lieferzeit1_So = i }

  var _lieferzeit2_Mo: Option[Int] = None
  def lieferzeit2_Mo() = _lieferzeit2_Mo
  def lieferzeit2_Mo_=(i: Option[Int]) = { setChangeType(StateChangeType.UPDATE); _lieferzeit2_Mo = i }

  var _lieferzeit2_Di: Option[Int] = None
  def lieferzeit2_Di() = _lieferzeit2_Di
  def lieferzeit2_Di_=(i: Option[Int]) = { setChangeType(StateChangeType.UPDATE); _lieferzeit2_Di = i }

  var _lieferzeit2_Mi: Option[Int] = None
  def lieferzeit2_Mi() = _lieferzeit2_Mi
  def lieferzeit2_Mi_=(i: Option[Int]) = { setChangeType(StateChangeType.UPDATE); _lieferzeit2_Mi = i }

  var _lieferzeit2_Do: Option[Int] = None
  def lieferzeit2_Do() = _lieferzeit2_Do
  def lieferzeit2_Do_=(i: Option[Int]) = { setChangeType(StateChangeType.UPDATE); _lieferzeit2_Do = i }

  var _lieferzeit2_Fr: Option[Int] = None
  def lieferzeit2_Fr() = _lieferzeit2_Fr
  def lieferzeit2_Fr_=(i: Option[Int]) = { setChangeType(StateChangeType.UPDATE); _lieferzeit2_Fr = i }

  var _lieferzeit2_Sa: Option[Int] = None
  def lieferzeit2_Sa() = _lieferzeit2_Sa
  def lieferzeit2_Sa_=(i: Option[Int]) = { setChangeType(StateChangeType.UPDATE); _lieferzeit2_Sa = i }

  var _lieferzeit2_So: Option[Int] = None
  def lieferzeit2_So() = _lieferzeit2_So
  def lieferzeit2_So_=(i: Option[Int]) = { setChangeType(StateChangeType.UPDATE); _lieferzeit2_So = i }

}