package net.metrosystems.ufm.common.webservice.bbd

import java.util.Date
import java.math.BigDecimal
import scala.collection.mutable.HashMap
import scala.collection.mutable.ListBuffer
import net.metrosystems.base.util.DateUtil
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.RootApp
import net.metrosystems.base.web.RootAppConstants
import net.metrosystems.ufm.suppliercommunication.entity.OrderEntity
import scala.collection.JavaConversions.asJavaList
import java.sql.{ Connection, PreparedStatement, CallableStatement, ResultSet, SQLException }
import java.math.BigInteger
import java.text.SimpleDateFormat
import java.sql.Statement
import net.metrosystems.ufm.common.webservice.vto.CheckValidDate
import net.metrosystems.base.util.DateUtil

class BBDOrdersGlue {
  
   val WS_USER:String="BBD_WS_USER"
   
  def getOrderInfoDetails(orders: List[BBDOrderInfoJson]): BBDResponseAllEnty = {
    log.info("BBD Service triggered")
    var con: Connection = null
   
   
    val bbdResponseAllEnty = new BBDResponseAllEnty()
    val responseList = ListBuffer[BBDResponseEntity]()
    try {
      con = RootApp.datasource.getConnection
      con.setAutoCommit(false)
      val bbdLi=getBBDData(con)
      orders.foreach { orderEntity =>
        val bbdResponseEnty = new BBDResponseEntity()
        try {
           var result= -1
           val resultDateOption = strToDate(orderEntity.getExpiration)   
           if (resultDateOption.isDefined) {
               if(orderEntity.getArtNumber.toString.toCharArray.size==13){                
                  val bbdOrderArtEntity = BBDOrderArtEntity(orderEntity.getArtNumber.toString(), orderEntity.getPackageType,
                  orderEntity.getSourceWarehouse.toString(), resultDateOption.get, orderEntity.getQuantity)
                  val compareBbdOrderString=orderEntity.getArtNumber.toString() + orderEntity.getSourceWarehouse.toString() + DateUtil.toSqlDate(resultDateOption.get).toString()
                             if(bbdLi.contains(compareBbdOrderString)){
                               result = updateDB(bbdOrderArtEntity, con)
                             }
                             else{
                               result = insertIntoDB(bbdOrderArtEntity, con)
                             }
                if (result != -1) {
                  bbdResponseEnty.setStatus("OK")
                  bbdResponseEnty.setReason("")
                  bbdResponseEnty.setJsonOrder(orderEntity)
                  con.commit()
                } else {
                  bbdResponseEnty.setStatus("NOK")
                  bbdResponseEnty.setReason("Transaction Failed")
                  bbdResponseEnty.setJsonOrder(orderEntity)
                  responseList.+=(bbdResponseEnty)
                  con.rollback()
                }
               }
           
               else{
                  bbdResponseEnty.setStatus("NOK")
                  bbdResponseEnty.setReason("Given Article Number must contain 13 Digits")
                  bbdResponseEnty.setJsonOrder(orderEntity)
                  responseList.+=(bbdResponseEnty)
              }
              }else{
              bbdResponseEnty.setStatus("NOK")
              bbdResponseEnty.setReason("Given expiration format is wrong.Expecting format is YYYYMMDD")
              bbdResponseEnty.setJsonOrder(orderEntity)
              responseList.+=(bbdResponseEnty)
              
          }
        } catch {
          case e: Exception => {
            bbdResponseEnty.setStatus("NOK")
            bbdResponseEnty.setReason("Given expiration format is wrong.Expecting format is YYYYMMDD")
            bbdResponseEnty.setJsonOrder(orderEntity)
            responseList.+=(bbdResponseEnty)
           log.error("Error in getOrderInfoDetails "+e)

          }
        }
      }// end of Order Loop
      
      fillFinalBBDData(con)
      con.commit()
         
    } catch {
      case sqlE: SQLException =>
        log.error("  failed:", sqlE);
      case e: Exception => log.error("  failed:", e);
    } finally {
      if (con != null) con.close()
    }
    responseList.foreach {ele=> log.info("responce listttttt"+ele.getJsonOrder.getArtNumber) }
   
    bbdResponseAllEnty.setItems(asJavaList(responseList))
    bbdResponseAllEnty
  }
   val simpleDateFormat = new SimpleDateFormat("yyyyMMdd")
   simpleDateFormat.setLenient(false)
  def strToDate(str: String): Option[Date] = {
    try {
      Some(simpleDateFormat.parse(str))
    } catch {
      case e: Exception => None
    }
  }
  def fillFinalBBDData(con: Connection)
  {
    var pStmt: PreparedStatement = null
    var result= -1 
    try {
      log.info("fillFinalBBDData method called");
      pStmt = con.prepareStatement(qryForBBDDelete)
      result = pStmt.executeUpdate()
      pStmt.clearParameters()
      pStmt = con.prepareStatement(qryForFinalBBDIns)
      result = pStmt.executeUpdate()
      
       } catch {
      case sqlE: SQLException =>{
        log.info(" SQL EXCEPTION IN fillFinalBBDData:", sqlE)
      }
      case e: Exception => {
              log.info("EXCEPTION IN fillFinalBBDData:", e)
             }
          } 
       finally {
          if (pStmt != null) pStmt.close()
       }
  }
  def getBBDData(con: Connection):ListBuffer[String]=
 {
    log.info("String valuess");
    var pStmt: PreparedStatement = null
    var rs: ResultSet = null
    var result = -1
    val bbdList = new ListBuffer[String]
    try {
      pStmt = con.prepareStatement(qryForGettingBBDOrders)
      log.info("qryForGettingBBDOrders :" + qryForInsertBBDOrders)
      rs = pStmt.executeQuery()
      while (rs.next()) {
              
                  bbdList+=rs.getString("artvg").toString() + rs.getString("dcnr").toString() + rs.getDate("bbd_date").toString()
   
             }
       } catch {
      case sqlE: SQLException =>{      
        log.info("  SQL EXCEPTION IN getBbdOrdersData:", sqlE)     
      }  
      case e: Exception => {
              log.info("EXCEPTION IN getBbdOrdersData:", e)
           }
          } finally {
      if (pStmt != null) pStmt.close()
      if (rs != null) rs.close()
    }
          
    bbdList
 }

  def insertIntoDB(enty: BBDOrderArtEntity, con: Connection): Int = {
    var pStmt: PreparedStatement = null
    var result = -1
    try {
      pStmt = con.prepareStatement(qryForInsertBBDOrders)
      log.info("qryForInsertBBDOrders :" + qryForInsertBBDOrders)
      pStmt.setString(1, enty.artNumber.toString())
      pStmt.setInt(2, enty.packageType)
      pStmt.setString(3, enty.sourceWarehouse.toString)
      pStmt.setDate(4, DateUtil.toSqlDate(enty.expiration))
      pStmt.setLong(5, enty.quantity)
      pStmt.setTimestamp(6, DateUtil.utilDateToSqlTimestamp(new Date()))
      pStmt.setString(7, WS_USER)
      pStmt.setTimestamp(8, DateUtil.utilDateToSqlTimestamp(new Date()))
      pStmt.setString(9, WS_USER)
      result = pStmt.executeUpdate()
       } catch {
      case sqlE: SQLException =>{   
        log.info("SQL EXCEPTION IN insertIntoDB:", sqlE)  
      }
      case e: Exception => {
              log.info("EXCEPTION IN insertIntoDB:", e)
          }
          } finally {
      if (pStmt != null) pStmt.close()
    }
    result
  }
  def updateDB(enty: BBDOrderArtEntity, con: Connection): Int = {
    var pStmt: PreparedStatement = null
    var result = -1
    try {
      pStmt = con.prepareStatement(qryForUpdateBBDOrders)
      log.info("qryForUpdateBBDOrders :" + qryForUpdateBBDOrders)
      pStmt.setLong(1, enty.quantity)
      pStmt.setTimestamp(2, DateUtil.utilDateToSqlTimestamp(new Date()))
      pStmt.setString(3,WS_USER)
      pStmt.setString(4, enty.artNumber.toString())
      pStmt.setString(5, enty.sourceWarehouse.toString())
      pStmt.setDate(6, DateUtil.toSqlDate(enty.expiration))
      result = pStmt.executeUpdate()
       } catch {
           case sqlE: SQLException =>{
           log.info("SQL EXCEPTION IN updateDB:", sqlE)
           }     
           case e: Exception => {        
           log.info("EXCEPTION IN updateDB:", e)
           }
          } finally {
               if (pStmt != null) pStmt.close()
            }
    result
  }

 val qryForInsertBBDOrders = """
   Insert into zb_temp_bbd_data 
  (
  artvg,                   
  pack_typ,                  
  dcnr  ,
  bbd_date ,
  bbd_qty ,
  erst_dat,             
  erst_pers_nr,
  letz_aend_dat,     
  aend_pers_nr
 
            
  ) values (?,?,?,?,?,?,?,?,?)

  """
  
  
  
 val qryForGettingBBDOrders = """
 select * from zb_temp_bbd_data 
  """
 
 
  val qryForUpdateBBDOrders = """
    update zb_temp_bbd_data set bbd_qty=?,letz_aend_dat=?,aend_pers_nr=?
                  where artvg = ? 
                  and dcnr = ?
                  and bbd_date =?
 """
    
  val qryForBBDDelete= """
 delete zb_bbd_autoavg_exchange where 1=1 and trunc(bestell_dat) =trunc(sysdate) and nvl(dist_qty_box,0)=0
  """
  
  val qryForFinalBBDIns = """

MERGE INTO zb_bbd_autoavg_exchange t
USING (select s.art_nr,s.var,s.gebi_nr,pack_typ,dcnr,bbd_date,bbd_qty,final_bbdqty,art.sg_nummer from (
    SELECT TO_NUMBER(SUBSTR(artvg, 0, 7)) art_nr,
           TO_NUMBER(SUBSTR(artvg, 8, 3)) var,
           TO_NUMBER(SUBSTR(artvg, 11, 3)) gebi_nr,
           pack_typ, dcnr, bbd_date,
           SUM(bbd_qty) bbd_qty,
           (SUM(bbd_qty) / pack_typ) final_bbdqty
    FROM zb_temp_bbd_data
    WHERE pack_typ != 0
    GROUP BY artvg, pack_typ, dcnr, bbd_date
) s
JOIN zb_artikel_view art
  ON s.art_nr = art.art_nr
  AND s.var = art.var
  AND s.gebi_nr = art.gebi_nr
  AND TRUNC(SYSDATE) BETWEEN art.maj_gueltig_ab AND art.maj_gueltig_bis
  AND TRUNC(SYSDATE) BETWEEN art.mam_gueltig_ab AND art.mam_gueltig_bis
  AND TRUNC(SYSDATE) BETWEEN art.max_gueltig_ab AND art.max_gueltig_bis ) ss
ON (t.art_nr = ss.art_nr
    AND t.var = ss.var
    AND t.gebi_nr = ss.gebi_nr
    AND t.dcnr = ss.dcnr
    AND t.bbd_date = ss.bbd_date)
WHEN MATCHED THEN
  UPDATE SET 
    t.bbd_qty = ss.bbd_qty,
    t.bbd_qty_box = ss.final_bbdqty,
    t.letz_aend_dat = SYSDATE, 
    t.aend_pers_nr = '""" + WS_USER + """'
WHEN NOT MATCHED THEN
  INSERT (bestell_dat,art_nr, var, gebi_nr, sgnr, dcnr, bbd_date, pack_typ, bbd_qty, bbd_qty_box, dist_qty_box, erst_dat, letz_aend_dat, erst_pers_nr, aend_pers_nr)
  VALUES (trunc(sysdate),ss.art_nr, ss.var, ss.gebi_nr, ss.sg_nummer, ss.dcnr, ss.bbd_date, ss.pack_typ, ss.bbd_qty, ss.final_bbdqty, 0, SYSDATE, SYSDATE, '""" + WS_USER + """', '""" + WS_USER + """')
 
  """
  
  
  
  
  
  
}