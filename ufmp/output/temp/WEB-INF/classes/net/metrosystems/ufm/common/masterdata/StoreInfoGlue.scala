package net.metrosystems.ufm.common.masterdata

import java.sql.ResultSet
import java.util.Date
import scala.annotation.serializable
import scala.collection.immutable.HashMap
import net.metrosystems.base.persistence.{DBGlue, Persistable}
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.util.DateUtil
import scala.concurrent._
import ExecutionContext.Implicits.global
import scala.util.Success
import scala.util.Failure
object StoreInfoGlue {
  
  val storeWhereClause = """
      WHERE TRUNC( ? ) BETWEEN rt2.GUELTIG_AB AND rt2.GUELTIG_BIS 
       AND rt2.KZ_WWS != 899
       AND rt2.BKZ != c02k01.C02P02_GET_PAR_N('ZB', 'SIEBEL_STORE',555 )
       AND NVL(rt2.kz_schliessung,0) = 0
       AND NVL(rt2.kz_bkz_art,0) = 0
       AND rt2.vl = rv.vl
       AND rv.hier_lfd = zv.hier_lfd
       AND zv.kz_aktiv = 1
       AND TRUNC( ? ) BETWEEN rv.GUELTIG_AB AND rv.GUELTIG_BIS
   """    
  
}


@serializable
class StoreInfoGlue extends DBGlue[StoreInfoEntity] {
  def defaultMapping = (rs: ResultSet) => new StoreInfoEntity(
    rs.getInt("hier_lfd"),
    rs.getInt("st_nr"),
    rs.getString("st_name"),
    rs.getInt("st_vl"),
    rs.getDate("valid_from"),
    rs.getDate("valid_to")
    )
  //All UFM articles and IWO status is articles which are in work
  //--> 899 closed Interfaces    default
  //--> 555 Siebel Store -> special Distribution  default

   
  val StoreInfoQry = """ 
      SELECT rt2.hier_lfd, bkz st_nr, bname st_name, rt2.vl st_vl, rt2.GUELTIG_AB valid_from, rt2.GUELTIG_BIS valid_to
      FROM zb_rt_bkz2_view rt2, zb_vl zv, rt_vl2 rv """ + StoreInfoGlue.storeWhereClause
     
  val AllStoresInfoQuery = """ 
    SELECT rt2.hier_lfd, bkz st_nr, bname st_name, rt2.vl st_vl, rt2.GUELTIG_AB valid_from, rt2.GUELTIG_BIS valid_to
      FROM rt_bkz2 rt2, zb_vl zv, rt_vl2 rv
      WHERE TRUNC( ? ) BETWEEN rt2.GUELTIG_AB AND rt2.GUELTIG_BIS 
       AND rt2.BKZ != c02k01.C02P02_GET_PAR_N('ZB', 'SIEBEL_STORE',555 )
       AND rt2.KZ_WWS != 899
       AND NVL(rt2.kz_bkz_art,0) = 0
       AND rt2.vl = rv.vl
       AND rv.hier_lfd = zv.hier_lfd
       AND zv.kz_aktiv = 1
       AND TRUNC( ? ) BETWEEN rv.GUELTIG_AB AND rv.GUELTIG_BIS 
       """
      
  val StoreInfoByHierLfd= """ 
      SELECT rt2.hier_lfd, bkz st_nr, bname st_name, rt2.vl st_vl, rt2.GUELTIG_AB valid_from, rt2.GUELTIG_BIS valid_to
      FROM rt_bkz2 rt2  
      WHERE TRUNC( ? ) BETWEEN rt2.GUELTIG_AB AND rt2.GUELTIG_BIS 
       AND hier_lfd = ? 
   """    
     
  val SingleStoreInfoQry = StoreInfoQry + " AND hier_lfd = ? "

  def load(stNr: Int) = _load(SingleStoreInfoQry, List(stNr)).head

  def loadAll() = _load(StoreInfoQry, Nil)

  def save() = {}
  def save(entitiy: StoreInfoEntity) = {}
  def update(entity: StoreInfoEntity) = {}

  
  private var storeInfoCurrentDay: HashMap[Int, StoreInfoEntity] = new HashMap()
  doReload()
/*
 * public method to get store information.
 */
  def getStoreInfoMap(validityDate: Date = new Date(), hierLfd: Int = 0): HashMap[Int, StoreInfoEntity] = {
     checkRefreshStoreInfo(validityDate, hierLfd)
  }
  
/*
   * get store info map without close stores limitation
   */
  def getAllStoresInfoMap(validityDate: Date = new Date()): HashMap[Int, StoreInfoEntity] = {
    var hmStInfo = new HashMap[Int, StoreInfoEntity]()
    var paramList = List[Any](validityDate, validityDate)
    val storeInfoEntityList = _load(AllStoresInfoQuery, paramList)
    storeInfoEntityList.foreach(a => hmStInfo += a.stHierLfd -> a)
    return hmStInfo
  }
  
  /*
   * get specific store by hier lfd
   */
   def getStoreInfoByHierLfd(validityDate: Date = new Date(), hierLfd: Int = 0): StoreInfoEntity = {
     var paramList = List[Any](validityDate, hierLfd)
     val storeInfoEntityList = _load(StoreInfoByHierLfd, paramList)
    return storeInfoEntityList.head
  }
/*
 * This method is used to get the store information based on the given date and store id 
 * and the refresh flag. The default value for refresh flag is false. 
 * First it checks whether data is available in memory for the given date or not and if 
 * store id is given then if further finds whether the given store id is  present or not
 * If not found in memory then the memory is refreshed and call the same method recursively 
 * with refresh flag true.
 */
  private def checkRefreshStoreInfo(validDate: Date, hierLfd: Int = 0, isRefresh: Boolean = false): HashMap[Int, StoreInfoEntity] = {
    var isRefreshDone = isRefresh
	/*20130930:Narendra:IM20833893: comparison to be done without time stamp*/
    val validityDate = DateUtil.getShiftedDay(validDate,0 )
    var hmStInfo = storeInfoCurrentDay.filter(st=>(validityDate.compareTo(st._2.fromDate)>=0) && (validityDate.compareTo(st._2.toDate)<=0))
    if(hierLfd != 0) hmStInfo = hmStInfo.filter(_._1==hierLfd)
    hmStInfo.size match{
      case 0 if(!isRefreshDone) => checkRefreshStoreInfo(validityDate, hierLfd, true)
      case 0 => loadStoreInfoSync(validityDate, hierLfd)
      case i: Int =>hmStInfo
    }
  }  

  private def loadStoreInfo(validityDate: Date = new Date(), hierLfd: Int = 0) = future {
    loadStoreInfoSync(validityDate, hierLfd)
  }

  private def loadStoreInfoSync(validityDate: Date = new Date(), hierLfd: Int = 0): HashMap[Int, StoreInfoEntity] = {
    var qryToExecute = StoreInfoQry
    var hmStInfo = new HashMap[Int, StoreInfoEntity]()
    var paramList = List[Any](validityDate, validityDate)
    if (hierLfd != 0) {
      paramList = paramList ++ List(hierLfd)
      qryToExecute = SingleStoreInfoQry
    }
    val storeInfoEntityList = _load(qryToExecute, paramList)
    storeInfoEntityList.foreach(a => hmStInfo += a.stHierLfd -> a)
    log.debug("@@@@In-memory Store master data loaded")
    return hmStInfo
  }
  
  /*
   * This method is used to refresh the in memory data
   */
  def doReload() {
    loadStoreInfo().onComplete {
      case Success(temp) => {storeInfoCurrentDay = temp; log.debug("storeInfo reloaded")}
      case Failure(list) => log.error("!!! could not load StoreInfo - Call for Support")
    }
  }  
  
}

@serializable
case class StoreInfoEntity(
  var stHierLfd: Int,
  var stNr: Int,
  var stName: String,
  var stVL: Int,
  var fromDate: Date,
  var toDate: Date) extends Persistable[ArticleInfoEntity] {
  val tablename = "zb_rt_bkz2_view"
}


