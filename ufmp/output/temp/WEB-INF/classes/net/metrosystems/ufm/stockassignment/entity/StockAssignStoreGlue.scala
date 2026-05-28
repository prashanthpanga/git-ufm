package net.metrosystems.ufm.stockassignment.entity

import java.sql.ResultSet
import java.util.Date
import java.sql.Connection
import net.metrosystems.base.persistence.DBGlue
import net.metrosystems.base.persistence.Persistable
import net.metrosystems.base.persistence.RawORM
import net.metrosystems.base.util.StateChangeType
import java.sql.SQLException
import java.sql.Types
import scala.collection.mutable.ListBuffer
import net.metrosystems.base.web.RootApp
import java.sql.PreparedStatement
import net.metrosystems.base.util.DateUtil._
import net.metrosystems.ufm.common.calc.ArtVarGeb
//import net.metrosystems.base.util.UFMLogger._
import net.metrosystems.base.util.UFMLogger
import StockAssignStoreGlue.log 

object StockAssignStoreGlue {
	val log = UFMLogger.namedLog(classOf[StockAssignStoreGlue].getCanonicalName())	
}

@serializable
class StockAssignStoreGlue extends DBGlue[StockAssignStoreEntity] {
	def defaultMapping = (rs: ResultSet) => new StockAssignStoreEntity((Option(rs.getInt("DC_No")).getOrElse(0)),
																	(Option(rs.getInt("SID")).getOrElse(0)),
    false,
    (Option(rs.getString("NAME")).getOrElse("")), 0f, 0f, 0f, 0f, 0f, 0f, 0f, 0f, 0f, -1, -1, -1, -1, 0f)

  def loadAll() = _load("", Nil)
  def load(id: Int) = _load("", List(id)).head

	def save() = {}
	def save(entitiy: StockAssignStoreEntity) = {}
	def update(entity: StockAssignStoreEntity) = {}

  /**
   * To update the DCs (store entities related to the respective dcs) from zb_bkz_verteilung table for a given Article entity
   * @return true - if operation is success, false otherwise.
   */
  def updateStore(pstmt: PreparedStatement, spEnty: SplitEntity, stEnty: StockAssignStoreEntity,
    artEnty: StockAssignArticleEntity, canExecute: Boolean, logInUser: String, isSelected: Boolean, pstmtStoreWish: PreparedStatement = null): Boolean = {
    var result = false
    try {
			/* To know which record is updated */
      log.debug("Is ArtExchange[" + artEnty.isArtExchange + "]   Query To Update Store:" + updateStoreQuery +
					       "[params: for sid, hier IDs(" + spEnty.dist1 + ", " + spEnty.dist2 + ", "  + spEnty.dist3 + "," +  spEnty.dist4 + ", "
        + stEnty.fixed + ", " + artEnty.artNo + ", " + artEnty.varNo + "," + artEnty.bundleNo + ", "
        + spEnty.tid + "," + spEnty.tid_lief + ", "
        + " store wish:" + stEnty.wishQty1 + "/" + stEnty.wishQty2 + "/" + stEnty.wishQty3 + "/" + stEnty.wishQty4 + "]")

      /* set the parameters to pstmt and then execute to update each child */
			pstmt.setFloat(1, spEnty.dist1)
			pstmt.setFloat(2, spEnty.dist2)
			pstmt.setFloat(3, spEnty.dist3)
      pstmt.setFloat(4, spEnty.dist4)
      pstmt.setInt(5, if (stEnty.fixed) 1 else 0)
      pstmt.setInt(6, if (isSelected) 1 else 0)
			pstmt.setString(7, logInUser)
			pstmt.setTimestamp(8, utilDateToSqlTimestamp(new Date()))
			pstmt.setInt(9, artEnty.artNo)
			pstmt.setInt(10, artEnty.varNo)
      pstmt.setInt(11, artEnty.bundleNo)
			pstmt.setInt(12, spEnty.tid)
      pstmt.setInt(13, spEnty.tid_lief)

			pstmt.addBatch() //pstmt.executeUpdate() 
      if (canExecute) pstmt.executeBatch()

			//Exchange Article:1EGT97604:20121128:BSR
      if (pstmtStoreWish != null && artEnty.isArtExchange) {
				pstmtStoreWish.setFloat(1, stEnty.wishQty1)
				pstmtStoreWish.setFloat(2, stEnty.wishQty2)
				pstmtStoreWish.setFloat(3, stEnty.wishQty3)
        pstmtStoreWish.setFloat(4, stEnty.wishQty4)
				pstmtStoreWish.setLong(5, stEnty.storeOrdNum)
				pstmtStoreWish.setString(6, "ART_EXCHANGE")
        pstmtStoreWish.setTimestamp(7, utilDateToSqlTimestamp(new Date()))

				pstmtStoreWish.setInt(8, artEnty.artNo)
				pstmtStoreWish.setInt(9, artEnty.varNo)
        pstmtStoreWish.setInt(10, artEnty.bundleNo)
				pstmtStoreWish.setInt(11, spEnty.tid)
        pstmtStoreWish.executeUpdate()

			}

			result = true
		} catch {
      case sqlE: SQLException => {
        log.error("Update Store is failed:" ,sqlE)
				throw sqlE
			}
      case e: Exception => {
        log.error("Update Store is failed:" ,e)
				throw e
      }
		} finally {
			log.debug("Update Store for an article[" + artEnty.avg + ", and Split:" +  spEnty  + "] status:" + result)
    } //end of try

		result
  } //end of updateCutOffTimes

  def updateOnlyStoreWish(spEnty: SplitEntity, stEnty: StockAssignStoreEntity,
    artEnty: StockAssignArticleEntity, logInUser: String, pstmtStoreWish: PreparedStatement = null): Boolean = {
    var result = false
    try {
			/* To know which record is updated */
      log.debug("Is ArtExchange[" + artEnty.isArtExchange + "]   Query To Update Store:" + updateStoreQuery +
					       "[params: for sid, hier IDs(" + spEnty.dist1 + ", " + spEnty.dist2 + ", "  + spEnty.dist3 + "," +  spEnty.dist4 + ", "
        + stEnty.fixed + ", " + artEnty.artNo + ", " + artEnty.varNo + "," + artEnty.bundleNo + ", "
        + spEnty.tid + "," + spEnty.tid_lief + ", "
        + " store wish:" + stEnty.wishQty1 + "/" + stEnty.wishQty2 + "/" + stEnty.wishQty3 + "/" + stEnty.wishQty4 + "]")

      /* set the parameters to pstmt and then execute to update each child */
      if (pstmtStoreWish != null && artEnty.isArtExchange) {
				pstmtStoreWish.setFloat(1, stEnty.wishQty1)
				pstmtStoreWish.setFloat(2, stEnty.wishQty2)
				pstmtStoreWish.setFloat(3, stEnty.wishQty3)
        pstmtStoreWish.setFloat(4, stEnty.wishQty4)
				pstmtStoreWish.setLong(5, stEnty.storeOrdNum)
				pstmtStoreWish.setString(6, "ART_EXCHANGE")
        pstmtStoreWish.setTimestamp(7, utilDateToSqlTimestamp(new Date()))

				pstmtStoreWish.setInt(8, artEnty.artNo)
				pstmtStoreWish.setInt(9, artEnty.varNo)
        pstmtStoreWish.setInt(10, artEnty.bundleNo)
				pstmtStoreWish.setInt(11, spEnty.tid)
        pstmtStoreWish.executeUpdate()
			}
			result = true
		} catch {
      case sqlE: SQLException => {
        log.error(" updateOnlyStoreWish()  Update Store is failed:" ,sqlE)
				throw sqlE
			}
      case e: Exception => {
        log.error(" updateOnlyStoreWish() Update Store is failed:" ,e)
				throw e
      }
		} finally {
			log.debug("Update Store for an article[" + artEnty.avg + ", and Split:" +  spEnty  + "] status:" + result)
    } //end of try

		result
  } //end of updateOnlyStoreWish  

  /**
   * To delete the DCs (store entities related to the respective dcs) from zb_bkz_verteilung table for a given Article entity
   * @return true - if operation is success, false otherwise.
   */
  def deleteStore(pstmt: PreparedStatement, spEnty: SplitEntity, stEnty: StockAssignStoreEntity,
  		                artEnty: StockAssignArticleEntity, canExecute: Boolean, logInUser: String): Boolean = {
    var result = false
    try {
			/* To know which record is updated */
      log.debug("Query To delete Store:" + deleteStoreQuery +
        "[params: for sid, hier IDs(" + artEnty.artNo + ", " + artEnty.varNo + "," + artEnty.bundleNo + ", "
        + spEnty.tid + "," + spEnty.tid_lief + "]")

      pstmt.setString(1, logInUser)
      pstmt.setTimestamp(2, utilDateToSqlTimestamp(new Date()))
			pstmt.setInt(3, artEnty.artNo)
			pstmt.setInt(4, artEnty.varNo)
      pstmt.setInt(5, artEnty.bundleNo)
			pstmt.setInt(6, spEnty.tid)
      pstmt.setInt(7, spEnty.tid_lief)

			pstmt.addBatch() //pstmt.execute()				
      if (canExecute) pstmt.executeBatch()

			result = true
		} catch {
      case sqlE: SQLException => {
        log.error("Delete Store is failed:" ,sqlE)
				throw sqlE
			}
      case e: Exception => {
        log.error("Delete Store is failed:" ,e)
				throw e
      }
		} finally {
			log.debug("Delete Store for an article[" + artEnty.avg + ", and Split:" +  spEnty  + "] status:" + result)
    } //end of try

		result
  } //end of updateCutOffTimes

  /**
   * To get the store details (Currently only comment is fetching) of a given Store entity
   */
  def getStoreDetails(stEnty: StockAssignStoreEntity, orderDate: Date, hier_lfd: Int, projArtId: Int): ListBuffer[StockAssignStoreDetailsEntity] = {
		var storeDetials: ListBuffer[StockAssignStoreDetailsEntity] = new ListBuffer
    val con = RootApp.datasource.getConnection()
		try {

			/* To fetch the store details */
			val storeDetialsFetchQuery = """
					select KOMMENTAR from zb_t_markt_best_temp_xd zmbt, zb_t_markt_best_temp_art_xd zmbat
					where zmbt.markt_best_temp_xd_id = zmbat.markt_best_temp_xd_id
					and zmbt.status='FIN'
					and zmbt.bestell_dat=trunc( ? )
					and zmbt.hier_lfd = ?
					and zmbat.projektartikel_xd_id = ?
					"""

			val pstmt = con.prepareStatement(storeDetialsFetchQuery)

      pstmt.setDate(1, toSqlDate(orderDate))
			pstmt.setInt(2, hier_lfd)
			pstmt.setInt(3, projArtId)

      val rs = pstmt.executeQuery()
			while (rs.next()) {
        var stComment = rs.getString("KOMMENTAR")
        if (stComment == null) stComment = "<< No Comment >>"
        storeDetials += (StockAssignStoreDetailsEntity(stComment))
      } //end of while

      if (rs != null) rs.close()
		} catch {
      case sqlE: SQLException => {
        log.error("Get StoreDetails failed for the parms[ TID:" + stEnty.tid + ", HierLfd:" + stEnty.hier_lfd + "]" ,sqlE)
				throw sqlE
			}
			case e: Throwable => {
        log.error("Get StoreDetails failed for the parms[ TID:" + stEnty.tid + ", HierLfd:" + stEnty.hier_lfd + "]" ,e)
				throw e
			}
    } finally {
			if (con != null) con.close()
    } //end of try		

		return storeDetials
  } //end of getStoreDetails

  /**
   * To insert a new record of into ZB_BKZ_VERTEILUNG
   */
  def insertLegacyArtDistRecord(con: Connection, pstmt: PreparedStatement, stkOrderEnty: Option[StockOrderEntity], spEnty: SplitEntity,
    stEnty: StockAssignStoreEntity, dcEnty: StockAssignDCEntity, artEnty: StockAssignArticleEntity,
  		                filter: StockAssignSelectedEntity, changeType: String, canExecute: Boolean): Boolean = {
    var result = false

    try {
      /* Remove this alter */
			log.debug(artEnty.avg + "tid:" + stEnty.tid + " tid_lief:" + stEnty.tid_lief + " stOrdArtId:" + stEnty.stOrdArtId + " ordArtId:" + stkOrderEnty.get.ordArtId)

			/* Set the distributed qty to the store */
			pstmt.setFloat(1, spEnty.dist1)
			pstmt.setFloat(2, spEnty.dist2)
			pstmt.setFloat(3, spEnty.dist3)
			pstmt.setFloat(4, spEnty.dist4)

			pstmt.setInt(5, stEnty.stOrdArtId)
			pstmt.setInt(6, stkOrderEnty.get.ordArtId) //MARKT_BESTELL_POS_1			

			pstmt.setString(7, filter.loggedInUserID)
			pstmt.setTimestamp(8, utilDateToSqlTimestamp())
			pstmt.setString(9, filter.loggedInUserID)
      pstmt.setTimestamp(10, utilDateToSqlTimestamp())

      pstmt.setInt(11, if (stkOrderEnty.get.isSelected) 1 else 0) //BESTELLUNG_ZUGEORDNET 

			/* To execute the query to insert a record*/
			pstmt.addBatch() //pstmt.execute()								
      if (canExecute) pstmt.executeBatch()

			result = true
		} catch {
      case sqlE: SQLException => {
        log.error("insertLegacyArtDistRecord is failed for" + artEnty.avg + "tid:" + stEnty.tid + " tid_lief:" + stEnty.tid_lief + " stOrdArtId:" + stEnty.stOrdArtId + " ordArtId:" + stkOrderEnty.get.ordArtId ,sqlE)
				throw sqlE
			}
			case e: Throwable => {
        log.error("insertLegacyArtDistRecord is failed for:" + artEnty.avg + "tid:" + stEnty.tid + " tid_lief:" + stEnty.tid_lief + " stOrdArtId:" + stEnty.stOrdArtId + " ordArtId:" + stkOrderEnty.get.ordArtId ,e)
				throw e
      }
		} finally {
      log.debug("insertLegacyArtDistRecord for" + stEnty.tid + " and Article:" + artEnty.avg + " status:" + result)
    } //end of try

    result
  } //end of insertLegacyArtDistRecord 

		

  /*To get the exported status for that order date and delivery date and project 
  	 * Based on the status, export button is either enabled or disabled.
  	 */
  def isUpdRecExists(avg: ArtVarGeb, tid: Int, tid_lief: Int, pstmt: PreparedStatement, con: Connection): Boolean = {
    var isExists = false
    try {
      pstmt.setInt(1, avg.artNo)
      pstmt.setInt(2, avg.varNo)
      pstmt.setInt(3, avg.gebNo)
      pstmt.setInt(4, tid)
      pstmt.setInt(5, tid_lief)

      /* Execute the Query */
      val rs = pstmt.executeQuery()

      while (rs.next()) {
        val cnt = rs.getInt("cnt")
        if (cnt > 0) isExists = true
      } //end of while
    } catch {
      case e: Exception =>
        log.error("Error occured during export status check: " ,e)
    } finally {
      //if (pstmt != null) pstmt.close()
    }

    isExists
  } // end of chkExpStatus

  /* Query to update the article store info of a particular order, 
   * To update one distribution record */
  var updateStoreQuery = """ 
update zb_bkz_verteilung set akt_menge_1 = ? , akt_menge_2 = ? , akt_menge_3 = ? , akt_menge_4 = ? , verteil_kz = ?, BESTELLUNG_ZUGEORDNET = ?
    , AEND_PERS_NR = ?, letz_aend_dat = ?
    where art_nr = ? and var = ? and gebi_nr = ? and tid = ? and tid_lief = ?
"""

  /* 1EGT97604- Implementation of an article exchange functionality
   * Query to update the article store wish  for exchange article functionality 
   * To update one distribution record */
  var updateStoreWishQuery = """ 
update zb_bkz_verteilung set soll_menge_1 =? , soll_menge_2 = ? , soll_menge_3 = ?, soll_menge_4 = ? , markt_bestell_nr_1 =? 
     , AEND_PERS_NR = ?, letz_aend_dat = ? 
    where art_nr = ? and var = ? and gebi_nr = ? and tid = ? 
"""

  /* Query to update the article store info of a particular order, 
   * To update one distribution record */
  var deleteStoreQueryOld = """ delete from zb_bkz_verteilung where art_nr = ? and var = ? and gebi_nr = ? and tid = ? and tid_lief = ? """

  var deleteStoreQuery = 	"""
update zb_bkz_verteilung set akt_menge_1 = 0 , akt_menge_2 = 0 , akt_menge_3 = 0 , akt_menge_4 = 0,  BESTELLUNG_ZUGEORDNET = 0
    , AEND_PERS_NR = ?, letz_aend_dat = ?
    where art_nr = ? and var = ? and gebi_nr = ? and tid = ? and tid_lief = ?	
"""

  var isUpdRecExistsQuery = 	""" 
    select 1 as cnt from dual where exists (
      select null from  zb_bkz_verteilung
	  where art_nr = ? and var = ? and gebi_nr = ? and tid = ? and tid_lief = ? )
"""


}//end of class