package net.metrosystems.ufm.suppliercommunication.entity

import net.metrosystems.base.util.StateChange
import scala.annotation.serializable
import java.util.Date
////In place of CommunicationVO, use this class 
@serializable
case class SCEntity(var supNo : Long ,
					var supName:String="" ,
					var supEmailInfo:String="",
					var supFaxCInfo:String = "",
					var supFaxInfo:String = "",
					var supEDI:Boolean,
					var addressStreet:String,
					var houseNumber:String,
					var postalCode:String,
					var city:String,
					var comment:String="",
					var ordNo:String,
					var dcNo:String) extends StateChange {
  var fax = ""
  var isEmailCheck = false
  var isPdfCheck = false
  var isFaxCheck = false
  var isPaxdSupplier = false
  var isEdiCheck = false
  var isEdiAllow = false
  var ediExpSuccess = true
  var ediExpNotSuccessCounter = 0
  var ordNumInCond = ""
  var frmEmailLOV = false
  var ordSuccess = false
  var isPdfEnable = true
  var isFaxEnable = true 
  var isOrdCommentEnable = true
  var isEDIAllowed = false
  var faxStatus = "OPEN"
  var isFromStockOrder=false
  var commWayStatus= 0

  var othrCommPartnerForSuplr = false
  var isVTOService =false
  var isVTOSupplier = false
  var isVTOCheck = false
  var isVTOAllowed = false
  var vtoExpSuccess = true
  var vtoExpNotSuccessCounter = 0
  var area:String=""
  var tradingOfcType =""
  var isMultipleDCs: Boolean = _
  var selectedDCs: String =_
}

@serializable
case class ProjectEntity(var proName: String,
  var puar: Int,
  var validUntil: Date,
  var validFrom: Date,
  var status: String,
  var proId: Long,
  var proVl: Long,
  var holApproval: Boolean,
  var proType: Int) extends StateChange {
  var period = ""
  var projectType = ""
  var isActiveSl = true
  var isSelectedRow = false
  var oldValidUntil: Date = null

}