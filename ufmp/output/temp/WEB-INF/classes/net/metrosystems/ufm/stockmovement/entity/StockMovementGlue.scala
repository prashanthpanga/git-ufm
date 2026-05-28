package net.metrosystems.ufm.stockmovement.entity

import java.sql.Connection
import java.sql.PreparedStatement
import java.sql.ResultSet
import java.sql.SQLException
import java.util.Date
import scala.collection.mutable.ListBuffer
import net.metrosystems.base.persistence.DBGlue
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.RootApp
import net.metrosystems.base.web.RootAppConstants._
import net.metrosystems.ufm.common.masterdata.ArticleInfoEntity
import net.metrosystems.ufm.common.calc.ArtVarGeb
import scala.collection.mutable.HashMap
import net.metrosystems.base.web.RootAppConstants
import net.metrosystems.base.util.DateUtil

@serializable
class StockMovementGlue(filterEnty: StockMovementFilterEntity) extends DBGlue[StockMovementArticleEntity] {

  def defaultMapping = (rs: ResultSet) => {
    val entity = StockMovementArticleEntity(0, rs.getInt("art_nr"), rs.getInt("var"), rs.getInt("gebi_nr"), rs.getInt("subsys_art_nr"), rs.getInt("projektartikel_xd_id"), rs.getString("bestell_typ"), rs.getInt("bestell_nr"),
      rs.getDate("bestell_dat"), rs.getDate("liefer_dat"), (if (rs.getString("liefer_menge") != null) Option(rs.getFloat("liefer_menge")) else None), rs.getFloat("bestell_menge"), rs.getFloat("verteilte_menge"), rs.getFloat("ek_preis_eur"), rs.getInt("lief_nr"), rs.getInt("lager_lief_nr"), rs.getInt("dist_tid"), rs.getInt("order_tid"), rs.getFloat("soll_menge_1"), rs.getFloat("akt_menge_1"))
    entity.articleStatus_=(rs.getString("artikel_status"))
    entity.hier_lfd_=(rs.getInt("hier_lfd")); entity.distUpdStatus_=(rs.getString("status"))
    entity.stOrdNr_=(rs.getLong("markt_bestell_nr_1")); entity.mdlsExpStatus_=(rs.getString("status_export_mdls")); entity.storeExpStatus_=(rs.getString("status_export_store"));
    entity.wa_menge_=(rs.getString("wa_menge")); entity.wa_box_=(rs.getString("wa_box")); entity.id_=(rs.getLong("id"))
    entity.we_menge_=(rs.getString("we_menge")); entity.we_box_=(rs.getString("we_box"))
    entity.transQty_=(if (rs.getString("mdls_qty") != null) Option(rs.getFloat("mdls_qty")) else None);entity.transBox_=(if (rs.getString("mdls_box_qty") != null) Option(rs.getFloat("mdls_box_qty")) else None)
    entity.transTime_=((rs.getTimestamp("zasm_datetime") != null) match { case true => DateUtil.dateTimewithSecsFormat.format(rs.getTimestamp("zasm_datetime")); case _ => "" })
    entity

  } 

  def loadAll() = _load("", Nil)
  def load(id: Int) = _load("", List(id)).head

  def save() = {}
  def save(entitiy: StockMovementArticleEntity) = {}
  def update(entity: StockMovementArticleEntity) = {}

  lazy val puarId = getEksgId(filterEnty.puar)

  def getArticleStockInfo(): ListBuffer[StockMovementArticleEntity] = {
    var con: Connection = null
    var artStockList = ListBuffer[StockMovementArticleEntity]()
    try {
      con = RootApp.datasource.getConnection()
      artStockList = getStockMovementArtList()
      con.setAutoCommit(false)
 
      if (artStockList.size > 0) setArticleInfo(artStockList, con)
      if (artStockList.size > 0) setStoreNr(artStockList)
      if (artStockList.size > 0) setAvailQty(artStockList, con)
      if (artStockList.size > 0) artStockList = setStockDistData(artStockList)
      /* setting the BUBP price for the order entity  */
      log.debug("Start setBUBP ...Call=>")
      if (artStockList.size > 0) setBUBP(artStockList, con)
      log.debug("End setBUBP ...  Call=>")
      if (artStockList.size > 0) artStockList = setGIHeadInfo(artStockList) 
      //if (filterEnty.onlyRecentUpdates && artStockList.size > 0) artStockList = applyRecentDataFilter(artStockList)

      if(con != null && !con.getAutoCommit()) con.commit()
      
    } catch {
      case e: Exception => {
        log.debug("Getting of article stock movement failed :" , e)
        throw e
      }
    } finally {
      if (con != null) con.close
    }
    artStockList
  }

  private def getStockMovementArtList(): ListBuffer[StockMovementArticleEntity] = {
    val artStockList = ListBuffer[StockMovementArticleEntity]()
    val params = ListBuffer[Any]()
    val stockInfoQry4Art = stockInfoQry(params)
    log.debug("Executing query for getting Article Stock Movement records" + stockInfoQry4Art)
    val flatLb = _load(stockInfoQry4Art, params.toList)
    artStockList.++=(flatLb)
    artStockList
  }
  
   /**Set GI records into mail ArtStock List to show in the main screen.*/
  def setGIHeadInfo(artStockList: ListBuffer[StockMovementArticleEntity]) = {

    var giStockFilterList = ListBuffer[StockMovementArticleEntity]()
    artStockList.groupBy(ele => (ele.artNr, ele.varNr, ele.gebiNr, ele.ordNo)).foreach(ordEle => {
      ordEle._2.sortBy(_.id).reverse.head.storeEntityList.filter(_.orderType == RootAppConstants.MDLS_WA_TYP).groupBy(_.transTime).foreach(stEle => {
        val giRecord = stEle._2.sortBy(_.id).reverse.head; giRecord.storeEntityList.++=(stEle._2)
        giStockFilterList.+=(giRecord)
      })
    })
    
    artStockList.++=(giStockFilterList)
  }

  
   /**Apply Filter to Show only Latest Transaction records*/
  def applyRecentDataFilter(artStockList: ListBuffer[StockMovementArticleEntity]) = {

    var artStockFilterList = ListBuffer[StockMovementArticleEntity]()
    artStockList.groupBy(ele => (ele.artNr, ele.varNr, ele.gebiNr, ele.ordNo)).foreach(ordEle => {
      artStockFilterList.+=(ordEle._2.sortBy(_.id).reverse.head)
    })
    artStockFilterList.foreach(artEle => {
      var storeStockFilterList = ListBuffer[StockMovementArticleEntity]()
      artEle.storeEntityList.groupBy(ele => (ele.artNr, ele.varNr, ele.gebiNr, ele.ordNo, ele.sid)).foreach(stEle => {
        storeStockFilterList.+=(stEle._2.sortBy(_.id).reverse.head)
      })
      artEle.storeEntityList.clear();artEle.storeEntityList.++=(storeStockFilterList)
    })
    artStockFilterList
  }

  /**To set all Distributation records in the store list*/
  def setStockDistData(artStockList: ListBuffer[StockMovementArticleEntity]) = {
    val stockDistList = artStockList.filter(ele => ele.sid != 0).groupBy(ele => TempEntity(ele.artNr, ele.varNr, ele.gebiNr, ele.dcNo, ele.ordNo))
    val StockEntites = artStockList.filter(ele => ele.orderType == RootAppConstants.STOC_TYP || ele.orderType == RootAppConstants.MDLS_PHY_TYP
      || ele.orderType == RootAppConstants.MDLS_WE_TYP || ele.orderType == RootAppConstants.MDLS_BV_TYP || ele.orderType == "UI_BV" )
    StockEntites.foreach(ele => {
      val tempEntity = TempEntity(ele.artNr, ele.varNr, ele.gebiNr, ele.dcNo, ele.ordNo)
      stockDistList.contains(tempEntity) match {
        case true  => ele.storeEntityList.++=(stockDistList.getOrElse(tempEntity, ListBuffer[StockMovementArticleEntity]()))
        case false => // nothing to do

      }

    })
    StockEntites
  }
  /**To set STORE number based on the hier lfd of the store*/
  def setStoreNr(artStockList: ListBuffer[StockMovementArticleEntity]): Unit = {
    try {
      val storeMD = RootApp.proxyMD.getStoreInfoMap()

      artStockList.filter(_.hier_lfd != 0).foreach(ele => {
        val sidOption = storeMD.get(ele.hier_lfd)
        sidOption.isDefined match {
          case true =>
            ele.sid_=(sidOption.get.stNr); ele.storeName_=(sidOption.get.stName)
          case _ => /*Nothing to do*/
        }
      })
    } catch {
      case e: Exception => log.error("Store info not loaded")
    }
  }

  /*
    * set the available qty  at article and DC level 
    */
  def setAvailQty(artLi: ListBuffer[StockMovementArticleEntity], con: Connection): Unit = {
    var prst: PreparedStatement = null
    try {
      val availQtyMap = HashMap[String, Float]()
      log.debug("available qty query: " + availQtyQry)

      artLi.filter(ele => ele.orderType == STOC_TYP || ele.orderType == RootAppConstants.MDLS_PHY_TYP
        || ele.orderType == RootAppConstants.MDLS_WE_TYP || ele.orderType == RootAppConstants.MDLS_BV_TYP || ele.orderType == "UI_BV").foreach(artEle => {
        val avgDcString = artEle.artNr + "|" + artEle.varNr + "|" + artEle.gebiNr + "|" + artEle.dcNo
        availQtyMap.contains(avgDcString) match {
          case true => artEle.availQty_=(availQtyMap(avgDcString))
          case false => {
            var availQty = 0f
            prst = con.prepareStatement(availQtyQry)
            prst.setInt(1, artEle.artNr)
            prst.setInt(2, artEle.varNr)
            prst.setInt(3, artEle.gebiNr)
            val rs = prst.executeQuery()
            while (rs.next()) {
              val dc = rs.getInt("dcNr")
              availQty = (rs.getFloat("availQty"))
              if (artEle.dcNo == dc) artEle.availQty_=(availQty)
              availQtyMap.+=(artEle.artNr + "|" + artEle.varNr + "|" + artEle.gebiNr + "|" + dc -> availQty)
            }
            if (rs != null) rs.close()
          }
        }
      })

    } catch {
      case sqlE: SQLException => {
        log.error("setAvailQty()  failed:" ,sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("setAvailQty()  failed:" ,e)
        throw e
      }
    } finally {
      if (prst != null) prst.close()
    } //end of try

  } // end of   setAvailQty  

  /**
   * set the article information like article desc , sg nr, cbbnr etc..from "In Memory Data"
   */
  def setArticleInfo(artLi: ListBuffer[StockMovementArticleEntity], con: Connection): Unit = {
    var prst: PreparedStatement = null
    var artMD = ListBuffer[ArticleInfoEntity]()
    /* Get the In Memory Article Information */
    try {
      artMD = ListBuffer().++=(RootApp.proxyMD.getArticleInfoMap().values.toList).filter(_.eksg == filterEnty.puar)
      artLi.foreach(artEle => {
        val ele = artMD.filter(_.avg == artEle.avg)
        if (!ele.isEmpty) {
          artEle.sgNr_=(ele.head.sgNr)
          artEle.cbb_=(ele.head.cntBundle)
          artEle.artDesc_=(ele.head.articleDescription)
          artEle.sortText_=(ele.head.sortText)
          artEle.sizeText_=(ele.head.sizeText)
        } else {
          prst = con.prepareStatement(artInfoQry.toString())
          prst.setInt(1, artEle.artNr)
          prst.setInt(2, artEle.varNr)
          prst.setInt(3, artEle.gebiNr)
          val rs = prst.executeQuery()
          while (rs.next()) {
            val sgNr = rs.getInt("sgNr")
            artEle.sgNr_=(sgNr)
            artEle.cbb_=(rs.getInt("content_bundle"))
            artEle.artDesc_=(rs.getString("artDesc"))
            artEle.sortText_=(rs.getString("sorttext"))
            artEle.sizeText_=(rs.getString("sizetext"))
          } // end of while loop
          if (rs != null) rs.close()
        }
      })
    } catch {
      case sqlE: SQLException => {
        log.error("setArticleInfo  failed:" ,sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("setArticleInfo  failed:" ,e)
        throw e
      }
    } finally {
      if (prst != null) prst.close()
    } //end of try

  } // end  setArticleInfo

  /* To set MMS BUBP price  */
  def setBUBP(lbStockArticles: ListBuffer[StockMovementArticleEntity], con: Connection): Unit = {

    var defBUBPParamStmt: PreparedStatement = null;
    var prstBUBPIns: PreparedStatement = null;
    var prstZTAIns: PreparedStatement = null;
    var defRs: java.sql.ResultSet = null

    try {

      defBUBPParamStmt = con.prepareStatement(defBUBPParamQuery.toString())
      prstBUBPIns = con.prepareStatement(tempCalcBUBPQuery.toString())
      prstZTAIns = con.prepareStatement("insert into ZB_TEMP_ARTVARGEBI (art_nr,var ,gebi_nr ) values( ?,?,? )")

      lbStockArticles.map(_.avg).distinct.foreach(avg => {
        prstZTAIns.setInt(1, avg.artNo)
        prstZTAIns.setInt(2, avg.varNo)
        prstZTAIns.setInt(3, avg.gebNo)
        prstZTAIns.addBatch()
      }) // end of article loop

      log.debug("Start  executeBatch for ZB_TEMP_ARTVARGEBI...Call=>" + System.currentTimeMillis())
      prstZTAIns.executeBatch() // insert  art var gebi into  temp table ZB_TEMP_ARTVARGEBI
      log.debug("End  executeBatch for  ZB_TEMP_ARTVARGEBI ...Call=>" + System.currentTimeMillis())

      log.debug(" prstBUBPIns:" + tempCalcBUBPQuery.toString())
      /* inserting  data from ma_var_lief_dat to GTT table  "zb_temp_calc_bubp" */
      prstBUBPIns.execute()

      log.debug(" defBUBPParamStmt:" + defBUBPParamQuery.toString())

      /* Getting the default BUBP parameter */
      defRs = defBUBPParamStmt.executeQuery()
      var defBUBParam: Int = 0
      while (defRs.next()) {
        defBUBParam = defRs.getInt("bubpDefParam")
      } //end of while
            
      log.debug("defBUBParam:" + defBUBParam)

      lbStockArticles.groupBy(ele => (ele.avg, ele.ordNo)).foreach(artMap => {
        val defBUBPDate = if (defBUBParam == 1) artMap._2.head.delDay else artMap._2.head.ordDay
        /*Get the bubp price for the given article ,var,suppNr and date */
        val bewBubpPrice = getBUBPPrice(artMap._2.head.avg, artMap._2.head.suppNo, artMap._2.head.ordDay, artMap._2.head.delDay, defBUBPDate, con)
        artMap._2.foreach(eleArt => eleArt.mmsBubp_=(bewBubpPrice))
      })
    } catch {
      case sqlE: SQLException => {
        log.error("setBUBP failed:" ,sqlE)
        throw sqlE
      }
      case e: Exception => {
        log.error("setBUBP  failed:" ,e)
        throw e
      }
    } finally {
      if (defRs != null) defRs.close()
      if (defBUBPParamStmt != null) defBUBPParamStmt.close()
      if (prstBUBPIns != null) prstBUBPIns.close()
      if (prstZTAIns != null) prstZTAIns.close()

    } //end of try

  } //end of setBUBP 

  /* To get the bubp price value  */
  def getBUBPPrice(avg: ArtVarGeb, suppNr: Int, ordDay: Date, delDay: Date, defBUBPDate: Date, con: Connection): Float = {
    var bubp: Float = 0f
    var rs: java.sql.ResultSet = null
    var pBUBPPriStmt: PreparedStatement = null
    try {
      pBUBPPriStmt = con.prepareStatement(bubpPriceQuery())
      pBUBPPriStmt.setInt(1, avg.artNo)
      pBUBPPriStmt.setInt(2, avg.varNo)
      pBUBPPriStmt.setInt(3, suppNr)
      pBUBPPriStmt.setDate(4, DateUtil.toSqlDate(delDay))
      pBUBPPriStmt.setDate(5, DateUtil.toSqlDate(delDay)) // if bubp param is 1 then consider delivery  date 
      pBUBPPriStmt.setDate(6, DateUtil.toSqlDate(ordDay)) // if bubp param is 2 then consider order  date
      pBUBPPriStmt.setDate(7, DateUtil.toSqlDate(defBUBPDate)) // if bubp param is null then select default BUBP param then decide ordDay OR DelDay   
      rs = pBUBPPriStmt.executeQuery()
      while (rs.next()) {
        bubp = rs.getFloat("bubpPrice")
      } //end of while
    } catch {
      case e: Exception => log.error(" getBUBPPrice()  failed:  " ,e)
    } finally {
      if (rs != null) rs.close()
      if(pBUBPPriStmt != null) pBUBPPriStmt.close
    }
    bubp
  } //end of getBUBPPrice  

  /**Get EksgId by using puar */
  def getEksgId(puar: Int): Int = {
    val con = RootApp.datasource.getConnection()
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
        log.error("getEksgId() operation is  failed:" ,sqlE)
        log.error(sqlE.getMessage(), sqlE)
      }
      case e: Exception => {
        log.error("getEksgId() operation is failed:" ,e)
        log.error(e.getMessage(), e)
      }
    } finally {
      if (pStmt != null) pStmt.close()
      if (rs != null) rs.close()
      if (con != null) con.close
    } //end of finally
    eksgId
  } //end of getEksgId

  def getFilterQuery(params: ListBuffer[Any]) = {
    var queryString = new StringBuffer()
    if (filterEnty.puar != 0) { queryString.append(" and  (eksg_xd_id= ? or eksg_xd_id is null) "); params.+=(puarId) }
    if (filterEnty.ordType != null && !filterEnty.ordType.isEmpty()) { queryString.append(" and bestell_typ = ? "); params.+=(filterEnty.ordType) }
    if (filterEnty.artNr != null && !filterEnty.artNr.trim.isEmpty()) { queryString.append(" and art_nr = ? "); params.+=(filterEnty.artNr) }
    if (filterEnty.subSysNr != null && !filterEnty.subSysNr.trim.isEmpty()) { queryString.append(" and subsys_art_nr = ? "); params.+=(filterEnty.subSysNr) }
    if (filterEnty.fromDay != null && filterEnty.untilDay != null) { queryString.append("and trunc(zasm_datetime) between trunc(?) and trunc(?) "); params.+=(filterEnty.fromDay); params.+=(filterEnty.untilDay) }
    if (filterEnty.dcList.size > 0) { queryString.append(" and lager_lief_nr in (" + filterEnty.dcList.mkString(",") + ")") }
    queryString.append(" order by id")
  }

  /*
  * TO get Stock movement transactions of an article 
  */
  def stockInfoQry(params: ListBuffer[Any]) = {

    """select     id
                            ,art_nr 
                            ,var
                            ,gebi_nr
                            ,projektartikel_xd_id
                            ,subsys_art_nr
                            ,order_tid
                            ,bestell_nr
                            ,bestell_typ
                            ,bestell_dat
                            ,liefer_dat
                            ,lief_nr
                            ,lager_lief_nr
                            ,ek_preis_eur
                            ,bestell_menge                            
                            ,liefer_menge
                            ,verteilte_menge
                            ,artikel_status
                            ,hier_lfd
                            ,dist_tid
                            ,soll_menge_1
                            ,akt_menge_1
                            ,markt_bestell_nr_1
                            ,status
                            ,status_export_store
                            ,status_export_mdls
                            ,wa_menge
                            ,wa_box
                            ,we_menge
                            ,we_box
                            ,zasm_datetime
                            ,mdls_qty
                            ,mdls_box_qty
                            
                          from zb_art_stock_movement where  1=1 and (akt_menge_1 is null or akt_menge_1 >0) """ + getFilterQuery(params)
  }

  /**
   * Missing article info from zb_artikel_view table
   */
  val artInfoQry = """
  SELECT distinct
              art.art_bez as artDesc 
             ,art.gebi content_bundle 
             ,art.sg_nummer  sgNr
               ,art.sorten_text || art.groessen_text as varDesc
            ,art.sorten_text sorttext
                  ,art.groessen_text sizetext
       
           FROM zb_artikel_view art, zb_projektartikel_xd pa
            WHERE     1 = 1
            and art.art_nr  = ?
            and art.var     = ?
            and art.gebi_nr = ?
              AND pa.art_nr = art.art_nr
              AND pa.var = art.var
              AND pa.gebi_nr = art.gebi_nr
              and trunc(sysdate) BETWEEN art.maj_gueltig_ab AND art.maj_gueltig_bis
                  and trunc(sysdate) BETWEEN art.mam_gueltig_ab AND art.mam_gueltig_bis
                  and trunc(sysdate) BETWEEN art.max_gueltig_ab AND art.max_gueltig_bis
            """
  /*
  * TO get available Qty of an article 
  */
  val availQtyQry = """
             SELECT
                zlb.art_nr        as artNr
               ,zlb.var           as varNr
               ,zlb.gebi_nr       as gebiNr
               ,zb.lager_lief_nr  as dcNr
            ,   nvl(sum ( decode(zlb.LIEFER_MENGE, NULL, (nvl(zlb.BESTELL_MENGE, 0) - nvl(zlb.VERTEILTE_MENGE, 0)), (nvl(zlb.LIEFER_MENGE, 0) - nvl(zlb.VERTEILTE_MENGE, 0))) ),0)
                        as   availQty
             FROM 
                   zb_bestellung zb
                   ,zb_lief_bestellung zlb
              WHERE 1                     = 1   
              AND   zb.tid                = zlb.tid
              AND   UPPER(zb.BESTELL_TYP)     = '""" + STOC_TYP + """'
              AND   UPPER(zb.BESTELL_STATUS)  = '""" + STATUS_EXP + """' 
                """ + ( if(RootApp.considerOnlyGRE(filterEnty.puar)) """ AND (UPPER(zlb.artikel_status) in ( '""" + STATUS_GRE + """')) """ 
                else """AND (UPPER(zlb.artikel_status) in ( '""" + STATUS_GRE + """','""" + STATUS_EXP + """') 
                  OR  zlb.artikel_status is null
                )""" ) +
             """
              AND zlb.art_nr = ?
              AND zlb.var = ?
              AND zlb.gebi_nr = ?
             group by  zlb.art_nr, zlb.var, zlb.gebi_nr, zb.lager_lief_nr

          """
  /*
  * TO get bubp param
  */
  val defBUBPParamQuery = """
              SELECT to_number( text )  as bubpDefParam
                FROM li_text
               WHERE module  = 'LM501F11'
                 AND arg1    = 'DEFAULT_BUBP'
                 AND lang_id = 'GER'
                 AND ROWNUM  = 1
              """

  /*
  * TO get bubp price
  */
  val tempCalcBUBPQuery = """
        insert all into  zb_temp_calc_bubp 
      select ma.art_nr
            ,ma.var 
            ,ma.lief_nr
            ,ma.stgrp_eur   
            ,ma.gueltig_ab
            ,ma.gueltig_bis
      from  ma_var_lief_dat ma ,zb_temp_artvargebi tmp
      where 1               = 1   
        and ma.art_nr       = tmp.art_nr
      and ma.var          = tmp.var 
              """

  /* TO get bubp price */
  def bubpPriceQuery(): String = {
    val bubpQry = """
          select   mvld.stgrp_eur  as bubpPrice   
          from  li_lts_bewertung_ek_preis ll                                            
                 ,  zb_temp_calc_bubp  mvld  ---ma_var_lief_dat mvld
          where 1              = 1  
            and    ll.lief_nr = mvld.lief_nr
            and    mvld.art_nr  = ?
            and    mvld.var     = ? 
            and    mvld.lief_nr = ?
          and    trunc( ? ) between trunc(ll.gueltig_ab) and trunc(ll.gueltig_bis)
            and    trunc (  decode (ll.bew_bubp, 1, ?
                                               , 2, ?
                                                  ,?
                                  )      
                        ) 
                between trunc(mvld.gueltig_ab) and trunc(mvld.gueltig_bis)
  
    """
    bubpQry
  }

  case class TempEntity(artNr: Int, varNr: Int, gebiNr: Int, dc: Int, stOrdNr: Long) {}

}