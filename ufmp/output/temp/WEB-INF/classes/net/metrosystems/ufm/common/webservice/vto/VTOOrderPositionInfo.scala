package net.metrosystems.ufm.common.webservice.vto

import java.util.Date

case class VTOOrderPositionInfo(tid: Long, orderNo: Long, suppNo: Int, dcNo: Int,
                                delday: Date, eksg_xd_id: Int, projectId: Long,
                                project_vl_xd_id: Int, art: Int, varient: Int,
                                gebi: Int, subsysNo: Int, ordQty: Float, distQty: Float, projArtikel_xd_id: Int,
                                ordType: String, orderDate: Date, erst_lief_kz: Int, status: String,
                                orderStatus: String, bestell_art: Int, fax_status: String) {
  private var _ek_pries_eur: Float = 0f
  private var _mrp: Float = 0f
  private var _ststz: Float = 0f
  private var _ek_mwst: Int = 0
  private var _hsn: String = ""
  private var _cgst: Float = 0f
  private var _igst: Float = 0f
  private var _sgst: Float = 0f
  private var _cess: Float = 0f
  
  def getEK_Pries_Eur= _ek_pries_eur
  def setEK_Pries_Eur_=(value: Float): Unit = {
    _ek_pries_eur = value
  }

  def getMRP = _mrp
  def setMRP_=(value: Float): Unit = {
    _mrp = value
  }

  def getSTSTZ = _ststz
  def setSTSTZ_=(value: Float): Unit = {
    _ststz = value
  }

  def getEK_MWST = _ek_mwst
  def setEK_MWST_=(value: Int): Unit = {
    _ek_mwst = value
  }

  def getHSN = _hsn
  def setHSN_=(value: String): Unit = {
    _hsn = value
  }

  def getCGST = _cgst
  def setCGST_=(value: Float): Unit = {
    _cgst = value
  }

  def getIGST = _igst
  def setIGST_=(value: Float): Unit = {
    _igst = value
  }

  def getSGST = _sgst
  def setSGST_=(value: Float): Unit = {
    _sgst = value
  }

  def getCESS = _cess
  def setCESS_=(value: Float): Unit = {
    _cess = value
  }

}