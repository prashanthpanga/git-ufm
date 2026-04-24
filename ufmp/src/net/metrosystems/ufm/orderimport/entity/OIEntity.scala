package net.metrosystems.ufm.orderimport.entity

import java.util.Date
import java.lang.{ Boolean => JBoolean }
import scala.annotation.serializable
import scala.collection.mutable.ListBuffer
import net.metrosystems.ufm.common.util.UFMUtils
import scala.collection.mutable.HashMap
import net.metrosystems.base.web.RootAppConstants._
import net.metrosystems.ufm.common.masterdata.AssortmentEntity
import net.metrosystems.ufm.common.calc.ArtVarGeb
import net.metrosystems.base.web.RootAppConstants


/**
 * Entity which holds the information related to OMFilter criteria.
 */
@serializable
case class OIEntity(var puar: Int,  
  var fileName: String,  
  var loadedDate:Date, 
  var art: Int,
  var variant: Int,
  var gebi: Int,
  var sid : Int,
  var ordQty:Float,
  var suppNo:Option[Int],
  var delDay:Date,
  var remarks:String,
  
  var status:String = STATUS_OPE,  
  var execId:Long= -1l,
  var createdBy:String = "-1",
  var hier_lfd: Int    = -1,
  val liErrorCode:ListBuffer[String] = ListBuffer()) {

  var uniqueErrCode = ""
  var assortType: Int = -1
  var projID: Long = -1l
  def avg = new ArtVarGeb(art, variant, gebi)
  var projektartikelId: Int = -1
  var dcNr: Int = -1
  var subSysNr: Int = -1
  var dcMoq: Float = 1f
  var dcOrdFactor: JBoolean = false
  var distTid = -1l
  var storeGroupID = ""
  var artDesc = ""
  var uniqueErrorDesc = ""
  var isSplitAllowed = false
  var cutOffTime: Int = 1
  var merchGrp: String = ""
  var qtyDeficit: Float = 0f
  var qtyRounded = ordQty
  var ordPrice = 0f
  var processType = 0 // 0 -> distribution type, 1 -> Stock type,2->OMSD for current,3->OMSD for future,4 -> BBXD-RUSH,5 -> DSD

  val liDateChange: ListBuffer[String] = ListBuffer()
  var ProposedDate: Date = null
  var osCalDate = new Date
  var osChkVal: Int = 0
  var dcCalDate = new Date
  var isOSDeldateChange = false
  var notChangedDeldate: Date = delDay
  var dcHolidayDate: Date = null

  def isSTAS: Boolean = (processType == 0 && assortType == RootAppConstants.STAS) || (processType == 6 && assortType == RootAppConstants.STAS)
  def isBBXDAuto: Boolean = (processType == 0 && assortType == RootAppConstants.BBXDAUTO) || (processType == 6 && assortType == RootAppConstants.BBXDAUTO)
  def isBBXD: Boolean = (processType == 0 && (assortType == RootAppConstants.BBXD || assortType == RootAppConstants.BBXDDSD || assortType == RootAppConstants.DSD)) || (processType == 6 && (assortType == RootAppConstants.BBXD || assortType == RootAppConstants.BBXDDSD || assortType == RootAppConstants.DSD))
  def isOrdDist: Boolean = ((isSTAS || isBBXDAuto) && processType == 0) || ((isSTAS || isBBXDAuto) && processType == 6)
  def isOMStockDistFuture: Boolean = (processType == 3)
  def isOMStockDistCurrent: Boolean = (processType == 2)
  def isOMStockDist: Boolean = (processType == 2 || processType == 3)
  def isOMBBXDRushDist: Boolean = (processType == 4)
  def isDsd: Boolean = (processType == 5)
  def isSollmengeDist: Boolean = (processType == 6)
  def isPriceUpload: Boolean = (processType == 90)
  def isStockOrderCorr: Boolean = (processType == 70)
  def isSupplierMoq: Boolean = (processType == 71)
  def isFamilyUpload: Boolean = (processType == 77)
  val errorDescMap = HashMap[String, String]()
  def isDistType: Boolean = ((isSTAS || isBBXDAuto || isBBXD) && (processType == 0 || processType == 6))
  var isStockType = false
  var isStockTypewithRemarks = false
  var suppMoq: Float = 1f
  var suppOrdFactor: JBoolean = false
}


case class ExportedProjEntity(var projID: Long, var orderDay: Date, var deliveryDay: Date, dcNr: Int, cutOfftime:Int)
