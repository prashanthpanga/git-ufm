package net.metrosystems.base.web.welcome.entity

import java.sql.ResultSet
import java.sql.SQLException
import scala.collection.mutable.ListBuffer
import net.metrosystems.base.persistence.DBGlue
import net.metrosystems.base.web.RootApp
import java.util.Date
import net.metrosystems.base.util.DateUtil
import net.metrosystems.base.util.UFMLogger.log

@serializable
class NightRunDataGlue() extends DBGlue [NightRunDataEntity] {
  def load(id: Int) = _load("", List(id)).head
  def save(entitiy: NightRunDataEntity) = {}
  def update(entity: NightRunDataEntity) = {}
  def loadAll = _load("", Nil)
  def defaultMapping = (rs: ResultSet) => null

  def getOrdersList(id: Int,str:String): ListBuffer[NightRunDataEntity] = {

    var result = ListBuffer[NightRunDataEntity]()
    val con = RootApp.datasource.getConnection()
    try {
    
      val pstmt = con.prepareStatement(QueryforNrInfo(str))

      /*pstmt.setDate(1, DateUtil.toSqlDate(new Date(System.currentTimeMillis())))*/
      pstmt.setInt(1, id)
      //pstmt.setInt(2, bkz)

      val rs: ResultSet = pstmt.executeQuery()
      while (rs.next()) {
        result.append(new NightRunDataEntity(rs.getString("notitype"),
          rs.getString("wish_date"),
          rs.getString("order_date"),
          rs.getString("PUAR"),
          rs.getString("store"),
          rs.getString("art_bez"),
          rs.getString("art_nr"),
          rs.getString("var"),
          rs.getString("gebi_nr"),
          rs.getString("wish_qty"),
          rs.getString("remarks")))
      } // end of while loop
      if (rs != null) {
        rs.close()
      }
    } catch {
      case sqlE: SQLException => {
        log.error("insertHeaderTabRecord()Insert operation is failed: for article: Query:"  ,sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("insertHeaderTabRecord()Insert operation is failed: for article: Query:"  ,e)
        throw e
      }
    } finally {
      /* do finally operations */
      if (con != null) con.close()
    } //end of try
    result
  }
  
  def getCount(id: Int,bkz:String): (Int, Int) = {

    val con = RootApp.datasource.getConnection()
    var infoCount= 0
    var artCount = 0
    
    try {
      
      var strg=getArtRowCount(bkz)
      //println(strg)
      val pstmt = con.prepareStatement(strg)

      pstmt.setInt(1,id)

      val rs: ResultSet = pstmt.executeQuery()
      if (rs.next()) {
        infoCount = rs.getInt("info_count")
        artCount = rs.getInt("art_count")
      } 
      if (rs != null) {
        rs.close()
      }
    } catch {
      case sqlE: SQLException => {
        log.error("insertHeaderTabRecord()Insert operation is failed: for article: Query:"  ,sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("insertHeaderTabRecord()Insert operation is failed: for article: Query:"  ,e)
        throw e
      }
    } finally {
      /* do finally operations */
      if (con != null) con.close()
    } //end of try
    (infoCount, artCount)
  }

def getArtRowCount( str:String):String ="""select count(art_nr) info_count,count(distinct art_nr||var||gebi_nr) art_count from zb_nr_info where notif_id = ? and bkz in ("""+str+""")"""  
  
def QueryforNrInfo(str:String):String = """select i.notif_type notitype, TO_CHAR (i.capture_dat,'DD.MM.YYYY') wish_date, TO_CHAR(i.bestell_dat,'DD.MM.YYYY') order_date, i.eksg PUAR, i.bkz store,replace(i.art_bez,',','.') art_bez,i.art_nr, i.var, i.gebi_nr,i.soll_menge wish_qty, i.info remarks 
from zb_nr_info i
where 1 = 1 
-- and trunc(i.erst_dat) = trunc(?)
and i.notif_id = (?)
and i.bkz in ("""+str+""")""" 
}