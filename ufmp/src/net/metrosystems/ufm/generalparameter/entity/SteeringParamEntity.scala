package net.metrosystems.ufm.generalparameter.entity

import java.lang.{ Boolean => JBoolean }
import net.metrosystems.base.persistence.Persistable
import scala.collection.mutable.ListBuffer

@serializable
case class SteeringParamEntity(var satIsOrderDay: JBoolean, var satIsDeliveryDay: JBoolean,
  var sunIsOrderDay: JBoolean, var sunIsDeliveryDay: JBoolean,
  var subsysArtNo: JBoolean, var ediForDSD: JBoolean, var noDeliveryOnHoliday99: JBoolean, var noDeliveryOnHoliday: JBoolean,var DispoDayHoliday99: JBoolean,
  var articleLevel: JBoolean, var dcLevel: JBoolean, var canEdit: JBoolean,var satIsHolidayShift: JBoolean,var comsorder:Int ) extends Persistable[SteeringParamEntity] {
  val tablename = "c02_parameters"

  val ORDERDAY_SATURDAY = "ORDERDAY_SATURDAY"
  val ORDERDAY_SUNDAY = "ORDERDAY_SUNDAY"
  val DELIVERYDAY_SATURDAY = "DELIVERYDAY_SATURDAY"
  val DELIVERYDAY_SUNDAY = "DELIVERYDAY_SUNDAY"
  val NO_DELIVERY_ON99 = "NO_DELIVERY_ON99"
  val NO_DELIVERY_ON_HOLIDAY = "NO_DELIVERY_ON_HOLIDAY"
  val DISPODAY_HOLIDAY99 = "DISPODAY_HOLIDAY99"
  val CONSIDER_SATURDAY_FOR_OPL_SHIFTING = "CONSIDER_SATURDAY_FOR_OPL_SHIFTING"
  val COMS_ORDER_NUM="COMS_ORDER_NUMBER"
  
  var corrLeadtimeBBXD = -1
  var considerSunLeadtimeCorr = true
  var suplrAssignStoreLevel = false
  var suplrAssignQtyVals = false
  var priceOnOrds = true
  var printForeignCurr = true
  var printHeaderInLocalAndEng = false
  var ordComment = ""
  var ordCommentforforeign = ""
  var ediExportAllowed = false
  var emailLOV = ""
  var farmerConceptEnbld = false
  var totAmtOnOrds = true
  var showMDLSArtNr = false

  /**
   * To identify which attributes of the steering parameter are changed by user
   */
  def getChangedAttributeList(dbEntity: SteeringParamEntity): ListBuffer[String] = {
    var lb = new ListBuffer[String]

    if ((dbEntity.satIsOrderDay.booleanValue != this.satIsOrderDay.booleanValue) ||
      (dbEntity.satIsDeliveryDay.booleanValue != this.satIsDeliveryDay.booleanValue) ||
      (dbEntity.sunIsOrderDay.booleanValue != this.sunIsOrderDay.booleanValue) ||
      (dbEntity.sunIsDeliveryDay.booleanValue != this.sunIsDeliveryDay.booleanValue) ||
      (dbEntity.noDeliveryOnHoliday99.booleanValue != this.noDeliveryOnHoliday99.booleanValue) ||
      (dbEntity.noDeliveryOnHoliday.booleanValue != this.noDeliveryOnHoliday.booleanValue) ||
      (dbEntity.DispoDayHoliday99.booleanValue != this.DispoDayHoliday99.booleanValue) ||
      (dbEntity.satIsHolidayShift.booleanValue != this.satIsHolidayShift.booleanValue) ||
      (dbEntity.comsorder != this.comsorder ) ) {

      if (dbEntity.satIsOrderDay.booleanValue != this.satIsOrderDay.booleanValue) {
        lb.append(ORDERDAY_SATURDAY);
      }
      if (dbEntity.satIsDeliveryDay.booleanValue != this.satIsDeliveryDay.booleanValue) {
        lb.append(DELIVERYDAY_SATURDAY);
      }
      if (dbEntity.sunIsOrderDay.booleanValue != this.sunIsOrderDay.booleanValue) {
        lb.append(ORDERDAY_SUNDAY);
      }
      if (dbEntity.sunIsDeliveryDay.booleanValue != this.sunIsDeliveryDay.booleanValue) {
        lb.append(DELIVERYDAY_SUNDAY);
      }
      if (dbEntity.noDeliveryOnHoliday99.booleanValue != this.noDeliveryOnHoliday99.booleanValue) {
        lb.append(NO_DELIVERY_ON99);
      }
      if (dbEntity.noDeliveryOnHoliday.booleanValue != this.noDeliveryOnHoliday.booleanValue) {
        lb.append(NO_DELIVERY_ON_HOLIDAY);
      }
      if (dbEntity.DispoDayHoliday99.booleanValue != this.DispoDayHoliday99.booleanValue) {
        lb.append(DISPODAY_HOLIDAY99);
      }
      if (dbEntity.satIsHolidayShift.booleanValue != this.satIsHolidayShift.booleanValue) {
        lb.append(CONSIDER_SATURDAY_FOR_OPL_SHIFTING);
      }
	  if (dbEntity.comsorder!= this.comsorder) {
        lb.append(COMS_ORDER_NUM);
      }
      
    } //end of changed check.

    lb
  } //end of changed check.

  /**
   * To know whether the OS export is required or not
   */
  def isOrderSchemeExportRequired(changeAttrLi: ListBuffer[String]): Boolean = {
    var isRequired = false
    if (changeAttrLi.contains(ORDERDAY_SATURDAY) || changeAttrLi.contains(ORDERDAY_SUNDAY) ||
      changeAttrLi.contains(DELIVERYDAY_SATURDAY) || changeAttrLi.contains(DELIVERYDAY_SUNDAY)) {
      isRequired = true
    }

    isRequired
  } //end of os export req check  

  /* To know whether the article level check box is selected or not */
  def isArtLevelSelected(): Boolean = if (this.articleLevel != null && this.articleLevel.booleanValue) true else false

  /* To know whether the dc level check box is selected or not */
  def isDCLevelSelected(): Boolean = if (this.dcLevel != null && this.dcLevel.booleanValue) true else false
}//end of SteeringParamVO
