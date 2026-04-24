package net.metrosystems.ufm.common.util.storeadlinfo.entity

import net.metrosystems.base.persistence.DBGlue
import java.sql.{ Connection, ResultSet, PreparedStatement, SQLException }
import net.metrosystems.base.web.RootApp
import scala.collection.mutable.ListBuffer
import net.metrosystems.ufm.common.calc.ArtVarGeb
import net.metrosystems.base.util.UFMLogger.log
import scala.collection.mutable.HashMap
import net.metrosystems.ufm.storequantities.entity.SQOpenOrderArticleEntity
import scala.concurrent._
import ExecutionContext.Implicits.global
import java.util.Date

class StoreUFOGlue extends DBGlue[StoreUFOInfoEntity] {

  def defaultMapping = (rs: ResultSet) => StoreUFOInfoEntity(rs.getInt("artnr"), rs.getInt("var"), rs.getInt("gebinr"), 0, 0f, 0f)

  def loadAll() = _load("", Nil)

  def load(art_nr: Int) = _load("", List(art_nr)).head

  def save() = {}
  def save(entitiy: StoreUFOInfoEntity) = {}

  /**To get the sales info and open orders information*/
  def getSalesOpenStockInfo(artList: Set[ArtVarGeb], puar: Int) = future {
    var salesInfoMap = Map[ArtVarGeb, Map[Int, StoreUFOInfoEntity]]()
    var salesInfoList = ListBuffer[StoreUFOInfoEntity]()
    var openOrdList = ListBuffer[SQOpenOrderArticleEntity]()
    var con: Connection = null
    var prstIns: PreparedStatement = null
    try {
      con = RootApp.datasource.getConnection()
      con.setAutoCommit(false)
      val eksgId = getEksgId(puar, con)
      prstIns = con.prepareStatement("insert into ZB_TEMP_ARTVARGEBI (art_nr,var ,gebi_nr ) values( ?,?,? )")
      artList.foreach(ele => {
        prstIns.setInt(1, ele.artNo)
        prstIns.setInt(2, ele.varNo)
        prstIns.setInt(3, ele.gebNo)
        prstIns.addBatch()
      }) // end of foreach loop
      prstIns.executeBatch()

      // get Articles sales info
      salesInfoList = getSalesInfoEntities(eksgId, con)
      //getting the open orders info
      openOrdList = getOpenOrdersList(eksgId, puar, con)

      if (con != null) con.commit
    } catch {
      case e: Exception => log.error("getSalesOpenStockInfo failed", e)
    } finally {
      if (con != null) con.close
      if (prstIns != null) prstIns.close
    }
    (salesInfoList, openOrdList)
  }

  /** Get all open order for all stores*/
  def getOpenOrdersList(puarId: Int, puar: Int, con: Connection) = {
    var pStmt: PreparedStatement = null
    var allOpenOrdList = ListBuffer[SQOpenOrderArticleEntity]()
    var openOrderlist = ListBuffer[SQOpenOrderArticleEntity]()
    try {
      log.debug(" getOpenOrdersQry" + getOpenOrdersQry)
      pStmt = con.prepareStatement(getOpenOrdersQry)
      pStmt.setInt(1, puarId)
      pStmt.setInt(2, puarId)
      //pStmt.setInt(3, puarId)
      pStmt.setInt(3, puar)
      val rs = pStmt.executeQuery()
      while (rs.next()) {
        val ordType = rs.getString("ordtype")
        val ordStatus = rs.getString("status")
        val wishQty = rs.getFloat("wish")
        var ordQty = rs.getFloat("ordqty")
        var colorCode = ""
        if ((ordType == "BBST" || ordType == "STAS") && wishQty > 0 && ordStatus != "EXP" && ordStatus != "EPR") { ordQty = wishQty; colorCode = "R" }
        else if (ordType == "IMP") { colorCode = "R" } //The COT TIME 2 orders which are not yet processed by IMP process
        else if ((ordType == "DSD" || ordType == "SSSO") || (wishQty > 0 && ordQty > 0)) colorCode = "G"
        else if (wishQty <= 0 && ordQty > 0) colorCode = "P"
        else colorCode = "B"

        allOpenOrdList.+=(SQOpenOrderArticleEntity(rs.getInt("sgNr"), rs.getInt("artNr"), rs.getInt("varNr"), rs.getInt("gebiNr"), rs.getString("ordtype"), 0, new Date(), rs.getDate("delDay"), rs.getFloat("wish"), ordQty, 0L, rs.getLong("ordNr"), rs.getString("status"), colorCode, rs.getInt("sthierlfd")))
      }
      
      allOpenOrdList.groupBy(ele => (ele.orderNr, ele.artNr, ele.varNr, ele.gebiNr, ele.wishQty, ele.deliveryDate, ele.ordType,ele.storeHierLfd)).foreach(ele =>
        if (ele._2.size > 1 && (ele._1._7 == "BBST" || ele._1._7 == "STAS")) {
          val newStatusList = ele._2.filterNot(ele => ele.status == "EPR" || ele.status == "EXP")
          val expStatusList = ele._2.filter(ele => ele.status == "EPR" || ele.status == "EXP")
          if (!newStatusList.isEmpty && !expStatusList.isEmpty) openOrderlist.++=(expStatusList)
          else if (newStatusList.isEmpty && !expStatusList.isEmpty) openOrderlist.++=(expStatusList)
          else if (!newStatusList.isEmpty && expStatusList.isEmpty) openOrderlist.++=(newStatusList)
        } else openOrderlist.++=(ele._2))
      
      if (rs != null) rs.close
    } catch {
      case sqlEx: SQLException => log.error("getOpenOrdersList failed", sqlEx)
      case ex: Exception       => log.error("getOpenOrdersList failed", ex)
    } finally {
      if (pStmt != null) pStmt.close
    }
    openOrderlist
  }

  /**To get The sales information of the articles.*/
  def getSalesInfoEntities(puarId: Int, con: Connection): ListBuffer[StoreUFOInfoEntity] = {
    var lb = ListBuffer[StoreUFOInfoEntity]()
    var prst: PreparedStatement = null
    var rs: ResultSet = null
    try {
      prst = con.prepareStatement(salesOrderQuery)
      prst.setInt(1, puarId)
      rs = prst.executeQuery()
      while (rs.next) {
        val artNr = rs.getInt("artnr")
        val varNr = rs.getInt("var")
        val gebiNr = rs.getInt("gebinr")
        val stdId = rs.getInt("stid")
        val pSales = rs.getFloat("psales")
        val stSales = rs.getFloat("stsales")
        val storeStock = rs.getFloat("storestock")
        lb += StoreUFOInfoEntity(rs.getInt("artnr"), rs.getInt("var"), rs.getInt("gebinr"), rs.getInt("stid"),
          rs.getFloat("stsales"), rs.getFloat("psales"), storeStock = storeStock)
      }

    } // end of try block
    catch {
      case sqlE: SQLException => {
        log.error("getStoreArtEntities () falied :", sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("getStoreArtEntities() failed:", e)
        throw e
      }
    } finally {
      if (rs != null) rs.close()
      if (prst != null) prst.close()
    }

    lb //return of the method
  }

  /**Get EksgId by using puar */
  def getEksgId(puar: Int, con: Connection): Int = {
    val pStmt = con.prepareStatement("select eksg_xd_id from zb_eksg_xd where eksg = ?")
    var rs: ResultSet = null
    var eksgId = 0
    try {
      log.debug("getEksgId() : select eksg_xd_id from zb_eksg_xd where eksg =?")

      pStmt.setInt(1, puar)
      rs = pStmt.executeQuery()
      while (rs.next()) {
        eksgId = rs.getInt("eksg_xd_id")
      } //end of while	
    } catch {
      case sqlE: SQLException => {
        log.error("getEksgId() operation is  failed:", sqlE)
        log.error(sqlE.getMessage(), sqlE)
      }
      case e: Exception => {
        log.error("getEksgId() operation is failed:", e)
        log.error(e.getMessage(), e)
      }
    } finally {
      if (pStmt != null) pStmt.close()
      if (rs != null) rs.close()
    } //end of finally
    eksgId
  } //end of getEksgId

  /* Query For SalesOrder    */
  val salesOrderQuery = """
  select artnr,var,gebinr,stid,psales,stsales,storestock from ( 
 select distinct sales.art_nr as artnr, sales.var as var , sales.gebi_nr as gebinr
     ,sales.hier_lfd as stid
     ,SUM(promo_sales) OVER (PARTITION BY sales.art_nr , sales.var , sales.gebi_nr ,sales.hier_lfd  ) 
     AS psales
     , SUM(std_sales) OVER (PARTITION BY sales.art_nr , sales.var , sales.gebi_nr ,sales.hier_lfd  )
      as stsales
      ,RANK() OVER(ORDER BY trans_dat  DESC)  trans_date_rn                       
   , sales.menge_stk as storestock
              from zb_t_markt_sales sales,zb_temp_artvargebi temp
                where 1=1
                and sales.art_nr = temp.art_nr
                and sales.var = temp.var
                and sales.gebi_nr = temp.gebi_nr          
                and sales.eksg_xd_id = ?        
                and sales.trans_dat between trunc(sysdate-15) and trunc(sysdate-1)
                           ) 
              where 1=1
               and trans_date_rn =1
 """


  val getOpenOrdersQry = """
    select  distinct  a.hier_lfd sthierlfd, a.liefer_dat delDay, b.markt_bestell_nr_1 ordNr ,b.art_nr artNr,b.var varNr,b.gebi_nr gebiNr,0 sgNr,a.bestell_typ ordtype, b.STATUS_EXPORT_STORE status, b.soll_menge_1 wish,sum(b.akt_menge_1) ordqty
          from zb_bestellung a, zb_bkz_verteilung b,zb_temp_artvargebi temp -- ,zb_t_temp_markt_sg_info c
          where 1 = 1
          and a.tid=b.tid
          and b.art_nr = temp.art_nr
          and b.var = temp.var
          and b.gebi_nr = temp.gebi_nr
          and a.bestell_typ in ('STAS','PRED','BBST','RUST','SSSO') 
          and a.liefer_dat>=trunc(sysdate)
          and ((nvl(b.soll_menge_1,0)>0 and a.bestell_dat=trunc(sysdate)) or (nvl(b.akt_menge_1,0)>0 and b.STATUS_EXPORT_STORE in( 'EXP', 'EPR')))
          and b.markt_bestell_nr_1>0        
          and a.eksg_xd_id = ?
          group by a.hier_lfd,a.liefer_dat, b.markt_bestell_nr_1,b.art_nr,b.var,b.gebi_nr,a.bestell_typ,b.STATUS_EXPORT_STORE,b.soll_menge_1
           union all
    SELECT  o.hier_lfd sthierlfd, o.liefer_dat delDay, o.bestell_nr  ordNr, oa.art_nr artNr, oa.var  varNr,oa.gebi_nr gebiNr,0 sgNr,o.bestell_typ ordType,null status,0 wish ,oa.soll_menge ordqty
      FROM zb_bestellung o, zb_lief_bestellung oa ,zb_temp_artvargebi temp --,zb_t_temp_markt_sg_info c
       WHERE o.tid = oa.tid 
         AND o.bestell_typ = 'DSD'
          and oa.art_nr = temp.art_nr
          and oa.var = temp.var
          and oa.gebi_nr = temp.gebi_nr
          and o.bestell_status = 'EXP'
          and nvl(oa.soll_menge,0)>0   
          AND o.liefer_dat >= TRUNC(sysdate)         
          and o.eksg_xd_id = ?
          union all
          SELECT  a.hier_lfd sthierlfd,b.liefer_dat delDay, 0  ordNr, zpa.art_nr artNr, zpa.var  varNr,zpa.gebi_nr gebiNr,0 sgNr
          ,'IMP' ordType,'WAIT' status,0 wish ,b.soll_menge ordqty
                  FROM
                    zb_t_markt_best_temp_xd a ,zb_t_markt_best_temp_art_xd b ,zb_projektartikel_xd zpa ,zb_temp_artvargebi temp  --,zb_t_temp_markt_sg_info sg                               
                  where
                    a.markt_best_temp_xd_id    = b.markt_best_temp_xd_id
                    and b.projektartikel_xd_id = zpa.projektartikel_xd_id
                    and a.bestell_dat = trunc(sysdate)
                    and a.status  = 'WAIT'
                    and zpa.art_nr = temp.art_nr
                    and zpa.var = temp.var
                    and zpa.gebi_nr = temp.gebi_nr             
                    and a.best_ende_zeit = 2                  
                    and a.eksg = ?
  
   """
}
