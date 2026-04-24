package net.metrosystems.ufm.ordermaintenance.stocord.entity

import java.sql.ResultSet
import java.util.Date
import scala.annotation.implicitNotFound
import scala.annotation.serializable
import net.metrosystems.base.persistence.DBGlue
import scala.collection.mutable.ListBuffer
import net.metrosystems.ufm.common.calc.ArtVarGeb
import java.sql.Connection
import java.sql.SQLException
import net.metrosystems.base.util.UFMLogger.log
import java.sql.PreparedStatement
import net.metrosystems.base.util.DateUtil
import net.metrosystems.base.util.StateChangeType
import net.metrosystems.base.web.RootApp
import net.metrosystems.base.web.RootAppConstants
import net.metrosystems.ufm.ordermaintenance.entity.OMFilterEntity
import net.metrosystems.base.web.RootAppConstants.STATUS_DEL
import net.metrosystems.base.web.RootAppConstants.STATUS_PRE_DEL
import net.metrosystems.ufm.ordermaintenance.stocdist.entity.OMSDFlatEntity
import scala.collection.mutable.HashMap
import java.sql.CallableStatement
import net.metrosystems.base.web.RootAppConstants._
/**
 * Glue class, for OrderManintenance CUD operations.
 */
@serializable
class OMSOCUDGlue extends DBGlue[OMSOOrderEntity] {
  def defaultMapping = (rs: ResultSet) => {
    OMSOOrderEntity(rs.getInt("ordNo"),
      rs.getString("ordType"),
      rs.getDate("ordDay"),
      rs.getDate("delDay"),
      rs.getInt("suppNo"),
      rs.getString("suppName"),
      rs.getInt("dcNo"),
      rs.getInt("ord_tid"),
      rs.getLong("projId"),
      rs.getString("ordStatus"))
  } // end of  defaultMapping()

  def loadAll() = _load("", Nil)
  def load(id: Int) = _load("", List(id)).head

  def save() = {}
  def save(entitiy: OMSOOrderEntity) = {}
  def update(entity: OMSOOrderEntity) = {}

  /**
   * This method will  update the order and  under laying articles(s)
   * add the article(s) to the order
   * delete the article(s) from the order i.e  SET artikel_status  column in zb_lief_bestellung to 'PRE_DEL'
   * close the article(s) from the order i.e  SET artikel_status  column in zb_lief_bestellung to 'CLO'
   */
  def doUpdOrds(ordEnt: OMSOOrderEntity, filter: Option[OMFilterEntity], con: Connection): Int = {
    var result = 0
  var result1=0
  var result2=0
  var msg=new ListBuffer[String]()
  var messages = (result, ListBuffer[String]())
    var pstmt: PreparedStatement = null
    try {

      result = doSave(ordEnt, filter, con)
      result = doPriceUpd(ordEnt, filter, con)
      result = doQtyUpd(ordEnt, filter, con)
      result = doPriceQtyUpd(ordEnt, filter, con)
      result = doArtUpd(ordEnt, filter, con)
      result = doClose(ordEnt, filter, con)
      result = doDelete(ordEnt, filter, con)
      
     // synchronized{
   //   result= inserttheDistributedRecords(ordEnt, filter, con)
    //  doIns2Steuerung(ordEnt.dcNo,ordEnt.delDay,filter,con)
     //    
    //  result= doupdateNewStocOrder(ordEnt, filter, con)
      //}
      if(ordEnt.isDelDateUpdated) result = doOrdDelDayUpd(ordEnt, filter, con)

      /**
       * only when  all the articles are deleted from the order then
       * update the bestell_status column in  zb_bestellung to 'PRE_DEL'
       */

      if (canOrdDel(ordEnt.tid, con)) {
        pstmt = con.prepareStatement(delOrdAtOrdQuery) // update zb_bestellung
        log.debug(" delOrdAtOrdQuery=>" + delOrdAtOrdQuery)
        /* To set the auditing fields */
        pstmt.setString(1, filter.get.loggedInUserID)
        pstmt.setTimestamp(2, DateUtil.utilDateToSqlTimestamp(new Date()))
        /* where Clause  */
        pstmt.setLong(3, ordEnt.ordNo)
        pstmt.execute()
        log.debug(" order  successfully deleted .. for ordNr[ " + ordEnt.ordNo + "]")
      } // end of if 

              
      log.debug(" order  operation successfully done .. for ordNr[ " + ordEnt.ordNo + "]")

    } catch {
      case sqlE: SQLException => {
        log.error("doUpdOrds() SQL operation is failed:" ,sqlE)
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("doUpdOrds() operation is failed:" ,e)
        result = -1
        throw e
      }
    } finally {
      /* do finally operations */
      if (pstmt != null) pstmt.close()

    } //end of try
    result
  } // end of  doUpdOrds	
  
  /* UFM-789 Updating Modified Notified  orders  */
  def doNotifiedUpdOrds(ordEnt: OMSOOrderEntity, filter: Option[OMFilterEntity], con: Connection): Int = {
    var result = 0
  var result1=0
  var result2=0
  var msg=new ListBuffer[String]()
  var messages = (result, ListBuffer[String]())
    var pstmt: PreparedStatement = null
    try {

      result = doSaveForNotifiedOrd(ordEnt, filter, con)
      result = doPriceUpdforNotifiedOrd(ordEnt, filter, con)
      result = doQtyUpdForNotifiedOrd(ordEnt, filter, con)
      result = doPriceQtyUpdForNotifiedOrd(ordEnt, filter, con)
      result = doArtUpd(ordEnt, filter, con)
      result = doCloseForNotififedOrds(ordEnt, filter, con)
      result = doDeleteNotifiedOrd(ordEnt, filter, con)
      
      if(ordEnt.isDelDateUpdated) result = doOrdDelDayUpdForNotifiedOrds(ordEnt, filter, con)
            
      log.debug(" order  operation successfully done .. for ordNr[ " + ordEnt.ordNo + "]")

    } catch {
      case sqlE: SQLException => {
        log.error("doUpdOrds() SQL operation is failed:" ,sqlE)
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("doUpdOrds() operation is failed:" ,e)
        result = -1
        throw e
      }
    } finally {
      /* do finally operations */
      if (pstmt != null) pstmt.close()

    } //end of try
    result
  } // end of  doUpdOrds	

  def canOrdDel(tid: Long, con: Connection): Boolean = {
    var result = false
    var pstmt: PreparedStatement = null
    try {
      log.debug(" OMSOCUDGlue()=> qry4CheckOrdDel :=> " + qry4CheckOrdDel)
      pstmt = con.prepareStatement(qry4CheckOrdDel)
      pstmt.setLong(1, tid)
      var rs = pstmt.executeQuery()
      while (rs.next()) {
        result = if (rs.getInt("cnt") == 0) true else false
      }
      if (rs != null) rs.close()
    } catch {
      case sqlE: SQLException => {
        log.error(" OMSOCUDGlue() => canOrdDel ()  Getting  tid  failed  :" ,sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("OMSOCUDGlue() =>  canOrdDel ()  Getting  tid failed :" ,e)
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close()
    }
    result
  } // end of canOrdDel 

  /**
   * This method will the update the order qty/ new price / old price for an article(s)
   * Update article is nothing but setting the
   * ek_preis_eur   column in zb_lief_bestellung for new price update
   * ek_preis_eur_letzt   column in zb_lief_bestellung for old price update
   * price update of and  article setting the column  artikel_status  in zb_lief_bestellung to 'PR_UPD'
   */
  def doPriceUpd(ordEnt: OMSOOrderEntity, filter: Option[OMFilterEntity], con: Connection): Int = {
    var result = 0
    var pstmt: PreparedStatement = null
    try {

      pstmt = con.prepareStatement(priceUpdQuery)

      val priceUpdArtList = ordEnt.articles.filter(ele => ele.getChangeType == StateChangeType.UPDATE && ele.isOnlyPriceUpdated)
      priceUpdArtList.isEmpty match {
        case true => log.debug("")
        case false => {
          log.debug(" priceUpdQuery=> " + priceUpdQuery)
          priceUpdArtList.foreach(artEle => {
            /* updating price in zb_lief_bestellung */
            if (artEle.price == 0f) pstmt.setObject(1, null)
            else pstmt.setFloat(1, artEle.price) // new price update           

            pstmt.setFloat(2, artEle.orgPrice) // old price update

            /* To set the auditing fields */
            pstmt.setString(3, filter.get.loggedInUserID)
            pstmt.setTimestamp(4, DateUtil.utilDateToSqlTimestamp(new Date()))

            /* where Clause  */
            pstmt.setLong(5, ordEnt.ordNo)
            pstmt.setInt(6, artEle.projArtId)
            pstmt.addBatch()
          }) // end of article loop
          pstmt.executeBatch()
          log.debug(" article Price Upd successfully done .. for ordNr[ " + ordEnt.ordNo + "]")
        } // end of case false
      } // end of match

    } catch {
      case sqlE: SQLException => {
        log.error("doPriceUpd() SQL operation is failed:" ,sqlE)
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("doPriceUpd() operation is failed:" ,e)
        result = -1
        throw e
      }
    } finally {
      /* do finally operations */
      if (pstmt != null) pstmt.close()

    } //end of try
    result
  } // end of  doPriceUpd
  
  
   /**
   * This method will the update the order qty/ new price / old price for an order
   * Update article is nothing but setting the
   * ek_preis_eur   column in zb_lief_bestellung for new price update
   * ek_preis_eur_letzt   column in zb_lief_bestellung for old price update
   */
  def doPriceUpdforNotifiedOrd(ordEnt: OMSOOrderEntity, filter: Option[OMFilterEntity], con: Connection): Int = {
    var result = 0
    var pstmt: PreparedStatement = null
    try {

      pstmt = con.prepareStatement(priceUpdQuery4NotifiedOrds)

      val priceUpdArtList = ordEnt.articles.filter(ele => ele.getChangeType == StateChangeType.UPDATE && ele.isOnlyPriceUpdated)
      priceUpdArtList.isEmpty match {
        case true => log.debug("")
        case false => {
          log.debug(" priceUpdQuery=> " + priceUpdQuery4NotifiedOrds)
          priceUpdArtList.foreach(artEle => {
            /* updating price in zb_lief_bestellung */
            if (artEle.price == 0f) pstmt.setObject(1, null)
            else pstmt.setFloat(1, artEle.price) // new price update           

            pstmt.setFloat(2, artEle.orgPrice) // old price update

            /* To set the auditing fields */
            pstmt.setString(3, filter.get.loggedInUserID)
            pstmt.setTimestamp(4, DateUtil.utilDateToSqlTimestamp(new Date()))

            /* where Clause  */
            pstmt.setLong(5, ordEnt.ordNo)
            pstmt.setInt(6, artEle.projArtId)
            pstmt.addBatch()
          }) // end of article loop
          pstmt.executeBatch()
          log.debug(" article Price Upd successfully done .. for ordNr[ " + ordEnt.ordNo + "]")
        } // end of case false
      } // end of match

    } catch {
      case sqlE: SQLException => {
        log.error("priceUpdQuery4NotifiedOrds() SQL operation is failed:" ,sqlE)
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("priceUpdQuery4NotifiedOrds() operation is failed:" ,e)
        result = -1
        throw e
      }
    } finally {
      /* do finally operations */
      if (pstmt != null) pstmt.close()

    } //end of try
    result
  } // end of  doPriceUpdforNotifiedOrd

  /**
   * This method will the update the order qty/ new price / old price for an article(s)
   * Update article is nothing but setting the
   * bestell_menge  column in zb_lief_bestellung for order qty update
   * Quantity update of an  article setting the column  artikel_status  in zb_lief_bestellung to 'QU_UPD'
   */
  def doQtyUpd(ordEnt: OMSOOrderEntity, filter: Option[OMFilterEntity], con: Connection): Int = {
    var result = 0
    var pstmt: PreparedStatement = null
    try {

      pstmt = con.prepareStatement(qtyUpdQuery)

      val qtyUpdArtList = ordEnt.articles.filter(ele => ele.getChangeType == StateChangeType.UPDATE && ele.isOnlyOrdQtyUpdated)
      qtyUpdArtList.isEmpty match {
        case true => log.debug("")
        case false => {
          log.debug(" qtyUpdQuery=> " + qtyUpdQuery)
          qtyUpdArtList.foreach(artEle => {
            pstmt.setDouble(1, artEle.ordQty) // qty
            pstmt.setDouble(2, artEle.orgOrdQty) // qty
            /* To set the auditing fields */
            pstmt.setString(3, filter.get.loggedInUserID)
            pstmt.setTimestamp(4, DateUtil.utilDateToSqlTimestamp(new Date()))

            /* where Clause  */
            pstmt.setLong(5, ordEnt.ordNo)
            pstmt.setInt(6, artEle.projArtId)
            pstmt.addBatch()
          }) // end of article loop

          pstmt.executeBatch()
          log.debug(" article Qty upd successfully done .. for ordNr[ " + ordEnt.ordNo + "]")
        } // end of case false
      } // end of match 
    } catch {
      case sqlE: SQLException => {
        log.error("doQtyUpd() SQL operation is failed:" ,sqlE)
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("doQtyUpd() operation is failed:" ,e)
        result = -1
        throw e
      }
    } finally {
      /* do finally operations */
      if (pstmt != null) pstmt.close()

    } //end of try
    result
  } // end of  doQtyUpd 
  
   /**
   * This method will the update the order qty/ new price / old price for Notified Orders
   * Update article is nothing but setting the
   * bestell_menge  column in zb_lief_bestellung for order qty update
   * Quantity update of an  article setting the column  artikel_status  in zb_lief_bestellung to 'QU_UPD'
   */
  def doQtyUpdForNotifiedOrd(ordEnt: OMSOOrderEntity, filter: Option[OMFilterEntity], con: Connection): Int = {
    var result = 0
    var pstmt: PreparedStatement = null
    try {

      pstmt = con.prepareStatement(qtyUpdQuery4NotifiedOrds)

      val qtyUpdArtList = ordEnt.articles.filter(ele => ele.getChangeType == StateChangeType.UPDATE && ele.isOnlyOrdQtyUpdated)
      qtyUpdArtList.isEmpty match {
        case true => log.debug("")
        case false => {
          log.debug(" qtyUpdQuery=> " + qtyUpdQuery4NotifiedOrds)
          qtyUpdArtList.foreach(artEle => {
            pstmt.setDouble(1, artEle.ordQty) // qty
            pstmt.setDouble(2, artEle.orgOrdQty) // qty
            /* To set the auditing fields */
            pstmt.setString(3, filter.get.loggedInUserID)
            pstmt.setTimestamp(4, DateUtil.utilDateToSqlTimestamp(new Date()))

            /* where Clause  */
            pstmt.setLong(5, ordEnt.ordNo)
            pstmt.setInt(6, artEle.projArtId)
            pstmt.addBatch()
          }) // end of article loop

          pstmt.executeBatch()
          log.debug(" article Qty upd successfully done .. for ordNr[ " + ordEnt.ordNo + "]")
        } // end of case false
      } // end of match 
    } catch {
      case sqlE: SQLException => {
        log.error("qtyUpdQuery4NotifiedOrds() SQL operation is failed:" ,sqlE)
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("qtyUpdQuery4NotifiedOrds() operation is failed:" ,e)
        result = -1
        throw e
      }
    } finally {
      /* do finally operations */
      if (pstmt != null) pstmt.close()

    } //end of try
    result
  } // end of  doQtyUpdForNotifiedOrd 

  /* update the delivery date for the order */
  def doOrdDelDayUpd(ordEnt: OMSOOrderEntity, filter: Option[OMFilterEntity], con: Connection): Int = {
    var result = 0
    var pstmt: PreparedStatement = null
    try {

      pstmt = con.prepareStatement(qtyOrdDelDayUpd)
      ordEnt.isDelDateUpdated match {
        case false => log.debug("")

        case true => {
          log.debug(" qtyOrdDelDayUpd=> " + qtyOrdDelDayUpd)

          pstmt.setDate(1, DateUtil.toSqlDate(ordEnt.delDay)) //liefer_dat
          pstmt.setDate(2, DateUtil.toSqlDate(ordEnt.oldDelDay)) //liefer_dat_letzt
          /* To set the auditing fields */
          pstmt.setString(3, filter.get.loggedInUserID)
          pstmt.setTimestamp(4, DateUtil.utilDateToSqlTimestamp(new Date())) //

          /* where Clause  */
          pstmt.setLong(5, ordEnt.ordNo)
          pstmt.executeUpdate()
          log.debug(" Order del day  upd successfully done .. for ordNr[ " + ordEnt.ordNo + "]")

          ordEnt.isDeleteDist match {
            /**Delete all the distributions for PL case*/
            case true => delDist4Ord(ordEnt, filter, con)
            /**Delete only new the distributions if delivery day change if distributions are not effected*/
            case false => delDist4Ord(ordEnt, filter, con, true)
          }

          /** 
           *  To do the Delivery date update for Linked orders in back end
           *  */
          ordEnt.linkedOrds.filter(!_.isOrdExistInList).foreach(ordEntity => {
            pstmt.setDate(1, DateUtil.toSqlDate(ordEnt.delDay)) //liefer_dat
            pstmt.setDate(2, DateUtil.toSqlDate(ordEnt.oldDelDay)) //liefer_dat_letzt
            /* To set the auditing fields */
            pstmt.setString(3, filter.get.loggedInUserID)
            pstmt.setTimestamp(4, DateUtil.utilDateToSqlTimestamp(new Date())) //

            /* where Clause  */
            pstmt.setLong(5, ordEntity.ordNo)
            pstmt.executeUpdate()
            log.debug(" Order del day  upd successfully done .. for ordNr[ " + ordEntity.ordNo + "]")

            ordEnt.isDeleteDist match {
              /**Delete all the distributions for PL case*/
              case true  => delDist4Ord(ordEntity, filter, con)
              /**Delete only new the distributions if delivery day change if distributions are not effected*/
              case false => delDist4Ord(ordEntity, filter, con, true)
            }

          })

        } // end of case false
      } // end of match 
    } catch {
      case sqlE: SQLException => {
        log.error("doOrdDelDayUpd() SQL operation is failed:" ,sqlE)
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("doOrdDelDayUpd() operation is failed:" ,e)
        result = -1
        throw e
      }
    } finally {
      /* do finally operations */
      if (pstmt != null) pstmt.close()

    } //end of try
    result
  } // end of  doOrdDelDayUpd

  def delDist4Ord(ordEnt: OMSOOrderEntity, filter: Option[OMFilterEntity], con: Connection, onlyNewDist: Boolean = false) {

    var pstmt: PreparedStatement = null
    try {
      /**
       *  get the distributions for the order
       *  parameter tid, con
       *  return: listbuffer of tupple of (sum of the dist and projArtId )
       *
       */
      val liDist2Ord = getDist2Ord(ordEnt.tid, con, onlyNewDist)
      liDist2Ord.size > 0 match {
        /*update the distribution to zero for the order in case distributions exists */
        case true => {
          pstmt = con.prepareStatement(updDist2ZeroQuery)
          log.debug(" updDist2ZeroQuery=>" + updDist2ZeroQuery)

          liDist2Ord.foreach(ele => {
            /* To set the auditing fields */
            pstmt.setString(1, filter.get.loggedInUserID)
            pstmt.setTimestamp(2, DateUtil.utilDateToSqlTimestamp(new Date()))
            /* where Clause  */
            pstmt.setLong(3, ordEnt.tid)
            pstmt.setLong(4, ele._2)
            pstmt.addBatch()
          })
          pstmt.executeBatch()

          /* set back the distribution zb_lief_bestellung */
          liDist2Ord.foreach(ele => {
            setBackStock(ele._1, ordEnt.tid, ele._2, filter, con)
          })
          log.debug(" disrtibution update to zero   successfully  .. for ordNr[ " + ordEnt.ordNo + "]")

        }
        case _ => /*nothing to do */
      } // end of match 
    } catch {
      case sqlE: SQLException => {
        log.error("delDist4Ord() SQL operation is failed:" ,sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("delDist4Ord() operation is failed:" ,e)
        throw e
      }
    } finally {
      /* do finally operations */
      if (pstmt != null) pstmt.close()

    } //end of try
  } // end of delDist4Ord
  
  /* update the delivery date for the order */
  def doOrdDelDayUpdForNotifiedOrds(ordEnt: OMSOOrderEntity, filter: Option[OMFilterEntity], con: Connection): Int = {
    var result = 0
    var flag = false 
    var pstmt: PreparedStatement = null
    try {

      pstmt = con.prepareStatement(qtyOrdDelDayUpd4NotifiedOrds)
      ordEnt.isDelDateUpdated match {
        case false => log.debug("")

        case true => {
          log.debug(" qtyOrdDelDayUpd=> " + qtyOrdDelDayUpd4NotifiedOrds)

          pstmt.setDate(1, DateUtil.toSqlDate(ordEnt.delDay)) //liefer_dat
          pstmt.setDate(2, DateUtil.toSqlDate(ordEnt.oldDelDay)) //liefer_dat_letzt
          /* To set the auditing fields */
          pstmt.setString(3, filter.get.loggedInUserID)
          pstmt.setTimestamp(4, DateUtil.utilDateToSqlTimestamp(new Date())) //

          /* where Clause  */
          pstmt.setLong(5, ordEnt.ordNo)
          pstmt.executeUpdate()
          flag =true
          log.debug(" Order del day  upd successfully done .. for ordNr[ " + ordEnt.ordNo + "]")        
       
        } // end of case false
        if(flag) updateArtStatusForDelDayUpd(ordEnt,filter, con)
      } // end of match 
    } catch {
      case sqlE: SQLException => {
        log.error("doOrdDelDayUpdForNotifiedOrds() SQL operation is failed:" ,sqlE)
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("doOrdDelDayUpdForNotifiedOrds() operation is failed:" ,e)
        result = -1
        throw e
      }
    } finally {
      /* do finally operations */
      if (pstmt != null) pstmt.close()

    } //end of try
    result
  } // end of  doOrdDelDayUpd
  
  
  /*get all the distribution are made for the order which are in status 'NEW'*/
  def updateArtStatusForDelDayUpd(ordEnt: OMSOOrderEntity,filter: Option[OMFilterEntity], con: Connection): Int = {
    var result = 0
    var pstmt: PreparedStatement = null
    try {
       pstmt = con.prepareStatement(artStatusUpd4DelDayUpd)
      ordEnt.isDelDateUpdated match {
        case false => log.debug("")

        case true => {
          log.debug(" artStatusOrdDelDayUpd=> " + artStatusUpd4DelDayUpd)

          /* To set the auditing fields */
          pstmt.setString(1, filter.get.loggedInUserID)
          pstmt.setTimestamp(2, DateUtil.utilDateToSqlTimestamp(new Date())) //

          /* where Clause  */
          pstmt.setLong(3, ordEnt.ordNo)
          pstmt.executeUpdate()
          log.debug(" article update for Order del day  upd successfully done .. for ordNr[ " + ordEnt.ordNo + "]")        
       
        } // end of case false
      } // end of match 
    } catch {
      case sqlE: SQLException => {
        log.error(" updateArtStatusForDelDayUpd()  Getting  tid  failed  :" ,sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("updateArtStatusForDelDayUpd ()  Getting  tid failed :" ,e)
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close()
    }
   result
  } // end of canDistUpd2Zero   


  def setBackStock(stockDiff: Float, tid: Long, projArtId: Int, filter: Option[OMFilterEntity], con: Connection): Unit = {
    var pstmt: PreparedStatement = null
    try {
      /*set back the deleted qty in zb_lief_bestellung.verteilte_menge column*/
      log.debug(" OMSDCUDGlue() => doDelete()  updQry4SetBackStoc: " + updQry4SetBackStoc)

      log.debug(" setBackStock() => stockDiff: " + stockDiff)
      log.debug(" setBackStock() => tid: " + tid)
      log.debug(" setBackStock() => projArtId: " + projArtId)

      pstmt = con.prepareStatement(updQry4SetBackStoc)
      /* Updating the deleted stoc in  zb_lief_bestellung.verteilte_menge column  */
      pstmt.setFloat(1, stockDiff) // akt_menge_1
      /* To set the auditing fields */
      pstmt.setString(2, filter.get.loggedInUserID)
      pstmt.setTimestamp(3, DateUtil.utilDateToSqlTimestamp(new Date()))
      /*where clauss*/
      pstmt.setLong(4, tid) // tid_lief
      pstmt.setInt(5, projArtId) // projektartikel_xd_id
      pstmt.execute()
      log.debug(" OMSOCUDGlue() => setBackStock()   successfully done .. for tid[ " + tid + "]")
    } catch {
      case sqlE: SQLException => {
        log.error("OMSOCUDGlue() =>  setBackStock() SQL operation is failed:" ,sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("OMSOCUDGlue() =>  setBackStock() operation is failed:" ,e)
        throw e
      }
    } finally {
      /* do finally operations */
      if (pstmt != null) pstmt.close()
    } //end of try
  } // end of setBackStock

  /*get all the distribution are made for the order which are in status 'NEW'*/
  def getDist2Ord(tid: Long, con: Connection, onlyNewDist: Boolean = false): ListBuffer[(Int, Int)] = {
    var liDistProjArtId = new ListBuffer[(Int, Int)]
    var pstmt: PreparedStatement = null
    try {
      log.debug(" OMSOCUDGlue()=> qry2GetDist :=> " + qry2GetDist(onlyNewDist))
      pstmt = con.prepareStatement(qry2GetDist(onlyNewDist))
      pstmt.setLong(1, tid)
      var rs = pstmt.executeQuery()
      while (rs.next()) {
        liDistProjArtId.append((rs.getInt("dist"), rs.getInt("projArtId")))
      }
      if (rs != null) rs.close()
    } catch {
      case sqlE: SQLException => {
        log.error(" OMSOCUDGlue() => canDistUpd2Zero ()  Getting  tid  failed  :" ,sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("OMSOCUDGlue() =>  canDistUpd2Zero ()  Getting  tid failed :" ,e)
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close()
    }
    liDistProjArtId
  } // end of canDistUpd2Zero   

  /**
   *   when price and qty's are updated at a time then   Update the qty and price in zb_lief_bestellung table along with the status "PR_QU_UPD"
   */
  def doPriceQtyUpd(ordEnt: OMSOOrderEntity, filter: Option[OMFilterEntity], con: Connection): Int = {
    var result = 0
    var pstmt: PreparedStatement = null
    try {

      pstmt = con.prepareStatement(priceQtyUpdQuery)

      val priceQtyUpdArtList = ordEnt.articles.filter(ele => ele.getChangeType == StateChangeType.UPDATE && ele.isPrQtyUpdated)
      priceQtyUpdArtList.isEmpty match {
        case true => log.debug("")
        case false => {
          log.debug(" priceQtyUpdQuery=> " + priceQtyUpdQuery)
          priceQtyUpdArtList.foreach(artEle => {

            /* updating price in zb_lief_bestellung */
            if (artEle.price == 0f) pstmt.setObject(1, null)
            else pstmt.setFloat(1, artEle.price) // new price update           

            pstmt.setFloat(2, artEle.orgPrice) // old price update

            pstmt.setDouble(3, artEle.ordQty) // qty
            pstmt.setDouble(4, artEle.orgOrdQty) // qty
            /* To set the auditing fields */
            pstmt.setString(5, filter.get.loggedInUserID)
            pstmt.setTimestamp(6, DateUtil.utilDateToSqlTimestamp(new Date()))

            /* where Clause  */
            pstmt.setLong(7, ordEnt.ordNo)
            pstmt.setInt(8, artEle.projArtId)
            pstmt.addBatch()
          }) // end of article loop

          pstmt.executeBatch()
          log.debug(" article Qty upd successfully done .. for ordNr[ " + ordEnt.ordNo + "]")
        } // end of case false
      } // end of match 
    } catch {
      case sqlE: SQLException => {
        log.error("doPriceQtyUpd() SQL operation is failed:" ,sqlE)
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("doPriceQtyUpd() operation is failed:" ,e)
        result = -1
        throw e
      }
    } finally {
      /* do finally operations */
      if (pstmt != null) pstmt.close()

    } //end of try
    result
  } // end of  doQtyUpd 
  
   /**
   *   when price and qty's are updated at a time then   Update the qty and price in zb_lief_bestellung table along with the status "PR_QU_UPD"
   */
  def doPriceQtyUpdForNotifiedOrd(ordEnt: OMSOOrderEntity, filter: Option[OMFilterEntity], con: Connection): Int = {
    var result = 0
    var pstmt: PreparedStatement = null
    try {

      pstmt = con.prepareStatement(priceQtyUpdQuery4NotifiedOrds)

      val priceQtyUpdArtList = ordEnt.articles.filter(ele => ele.getChangeType == StateChangeType.UPDATE && ele.isPrQtyUpdated)
      priceQtyUpdArtList.isEmpty match {
        case true => log.debug("")
        case false => {
          log.debug(" priceQtyUpdQuery=> " + priceQtyUpdQuery4NotifiedOrds)
          priceQtyUpdArtList.foreach(artEle => {

            /* updating price in zb_lief_bestellung */
            if (artEle.price == 0f) pstmt.setObject(1, null)
            else pstmt.setFloat(1, artEle.price) // new price update           

            pstmt.setFloat(2, artEle.orgPrice) // old price update

            pstmt.setDouble(3, artEle.ordQty) // qty
            pstmt.setDouble(4, artEle.orgOrdQty) // qty
            /* To set the auditing fields */
            pstmt.setString(5, filter.get.loggedInUserID)
            pstmt.setTimestamp(6, DateUtil.utilDateToSqlTimestamp(new Date()))

            /* where Clause  */
            pstmt.setLong(7, ordEnt.ordNo)
            pstmt.setInt(8, artEle.projArtId)
            pstmt.addBatch()
          }) // end of article loop

          pstmt.executeBatch()
          log.debug(" article Qty upd successfully done .. for ordNr[ " + ordEnt.ordNo + "]")
        } // end of case false
      } // end of match 
    } catch {
      case sqlE: SQLException => {
        log.error("doPriceQtyUpdForNotifiedOrd SQL operation is failed:" ,sqlE)
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("doPriceQtyUpdForNotifiedOrd operation is failed:" ,e)
        result = -1
        throw e
      }
    } finally {
      /* do finally operations */
      if (pstmt != null) pstmt.close()

    } //end of try
    result
  } // end of  doPriceQtyUpdForNotifiedOrd

  /**
   * This method will the insert and articles for an order .
   * record will be inserted into  zb_lief_bestellung table
   */
  def doSave(ordEnt: OMSOOrderEntity, filter: Option[OMFilterEntity], con: Connection): Int = {
    var result = 0
    var pstmt: PreparedStatement = null
    try {
      pstmt = con.prepareStatement(insertPredQuery)
      var isBatchExists = false
      val addArtList = ordEnt.articles.filter(ele => (ele.getChangeType == StateChangeType.ADD && ele.ordQty > 0))
      addArtList.isEmpty match {
        case true => log.debug("")
        case false => {

          log.debug(" getInsertArtForOrd=> " + insertPredQuery)
          addArtList.foreach(artEle => {
            /*check if the added article already exists in the DB if article  exist then update the article from DEL to ADD state also update the qty and price */
            val isExist = RootApp.glue.executeQuery(checkRecExists, List(ordEnt.ordNo, artEle.projArtId)) != None //isRecExist(ordEnt.ordNo, artEle.projArtId, con)
            isExist match {
              case true => doUpdExistRec(ordEnt.ordNo, artEle, filter, con)
              case _ => {
                pstmt.setLong(1, ordEnt.tid)
                pstmt.setLong(2, ordEnt.ordNo) // parent id 
                pstmt.setLong(3, artEle.art) //art
                pstmt.setInt(4, artEle.variant) //var
                pstmt.setInt(5, artEle.gebi) //gebi
                /* Updating the order qty and price */
                pstmt.setFloat(6, artEle.ordQty) // quantity update 
                if (artEle.price == 0f) pstmt.setObject(7, null)
                else pstmt.setFloat(7, artEle.price) // price update
                /* To set the auditing fields */
                pstmt.setString(8, filter.get.loggedInUserID)
                pstmt.setTimestamp(9, DateUtil.utilDateToSqlTimestamp(new Date()))
                pstmt.setString(10, filter.get.loggedInUserID)
                pstmt.setTimestamp(11, DateUtil.utilDateToSqlTimestamp(new Date()))
                pstmt.setString(12, RootAppConstants.STATUS_ADD)
                pstmt.setInt(13, artEle.projArtId) // project article id
                pstmt.setInt(14, artEle.subSys)
                pstmt.addBatch()
                isBatchExists = true
              }
            }
          }) // end of article loop

          if (isBatchExists) pstmt.executeBatch()
          log.debug(" article Add  successfully done .. for ordNr[ " + ordEnt.ordNo + "]")
        } // end of case false
      } // end of match      

    } catch {
      case sqlE: SQLException => {
        log.error("doSave() SQL operation is failed: pstmt=> " + pstmt)
        log.error("doSave() SQL operation is failed:" ,sqlE)
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("doSave() operation is failed:" ,e)
        result = -1
        throw e
      }
    } finally {
      /* do finally operations */
      if (pstmt != null) pstmt.close()

    } //end of try
    result
  } // end of  doSave
  
  
   /**
   * This method will the insert and articles for  Notified orders .
   * record will be inserted into  zb_lief_bestellung table
   */
  def doSaveForNotifiedOrd(ordEnt: OMSOOrderEntity, filter: Option[OMFilterEntity], con: Connection): Int = {
    var result = 0
    var pstmt: PreparedStatement = null
    try {
      pstmt = con.prepareStatement(insertPredQueryForNotifiedOrds)
      var isBatchExists = false
      val addArtList = ordEnt.articles.filter(ele => (ele.getChangeType == StateChangeType.ADD && ele.ordQty > 0))
      addArtList.isEmpty match {
        case true => log.debug("")
        case false => {

          log.debug(" getInsertArtForOrd=> " + insertPredQueryForNotifiedOrds)
          addArtList.foreach(artEle => {
            /*check if the added article already exists in the DB if article  exist then update the article from DEL to ADD state also update the qty and price */
            val isExist = RootApp.glue.executeQuery(checkRecExists, List(ordEnt.ordNo, artEle.projArtId)) != None //isRecExist(ordEnt.ordNo, artEle.projArtId, con)
            isExist match {
              case true => doUpdExistRec(ordEnt.ordNo, artEle, filter, con)
              case _ => {
                pstmt.setLong(1, ordEnt.tid)
                pstmt.setLong(2, ordEnt.ordNo) // parent id 
                pstmt.setLong(3, artEle.art) //art
                pstmt.setInt(4, artEle.variant) //var
                pstmt.setInt(5, artEle.gebi) //gebi
                /* Updating the order qty and price */
                pstmt.setFloat(6, artEle.ordQty) // quantity update 
                if (artEle.price == 0f) pstmt.setObject(7, null)
                else pstmt.setFloat(7, artEle.price) // price update
                /* To set the auditing fields */
                pstmt.setString(8, filter.get.loggedInUserID)
                pstmt.setTimestamp(9, DateUtil.utilDateToSqlTimestamp(new Date()))
                pstmt.setString(10, filter.get.loggedInUserID)
                pstmt.setTimestamp(11, DateUtil.utilDateToSqlTimestamp(new Date()))
                pstmt.setString(12, STATUS_NOTIFY_ADD)
                pstmt.setInt(13, artEle.projArtId) // project article id
                pstmt.setInt(14, artEle.subSys)
                pstmt.addBatch()
                isBatchExists = true
              }
            }
          }) // end of article loop

          if (isBatchExists) pstmt.executeBatch()
          log.debug(" article Add  successfully done .. for ordNr[ " + ordEnt.ordNo + "]")
        } // end of case false
      } // end of match      

    } catch {
      case sqlE: SQLException => {
        log.error("doSaveForNotifiedOrd() SQL operation is failed: pstmt=> " + pstmt)
        log.error("doSaveForNotifiedOrd() SQL operation is failed:" ,sqlE)
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("doSaveForNotifiedOrd() operation is failed:" ,e)
        result = -1
        throw e
      }
    } finally {
      /* do finally operations */
      if (pstmt != null) pstmt.close()

    } //end of try
    result
  } // end of  doSaveForNotifiedOrd

  /*  if added article is already exists with article status "DEL" ,then update the recored from DEL state to ADD state and also update the qty and price */
  def doUpdExistRec(ordNo: Long, soArtEnty: OMSOArticleEntity, filter: Option[OMFilterEntity], con: Connection): Int = {
    var result = 0
    var pstmt: PreparedStatement = null
    try {
      pstmt = con.prepareStatement(artUpdQuery)

      log.debug(" doUpdExistRec()= > artUpdQuery:: " + artUpdQuery)
      /* Updating the order qty and price */
      pstmt.setFloat(1, soArtEnty.ordQty) // quantity update
      if (soArtEnty.price == 0)  pstmt.setObject(2, null)
      else pstmt.setFloat(2, soArtEnty.price) // price update
      /* To set the auditing fields */
      pstmt.setString(3, filter.get.loggedInUserID)
      pstmt.setTimestamp(4, DateUtil.utilDateToSqlTimestamp(new Date()))
      /*where clauss*/
      pstmt.setLong(5, ordNo) // order number
      pstmt.setInt(6, soArtEnty.projArtId) // project article id
      pstmt.execute()
      log.debug(" doUpdExistRec() =>  article update  successfully done .. for ordNr[ " + ordNo + "]")

    } catch {
      case sqlE: SQLException => {
        log.error("doUpdExistRec() SQL operation is failed:" ,sqlE)
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("doUpdExistRec() operation is failed:" ,e)
        result = -1
        throw e
      }
    } finally {
      /* do finally operations */
      if (pstmt != null) pstmt.close()

    } //end of try
    result
  } // end of doUpdExistRec
  
  
 


  /**
   * This method will  update ordQty/price  for an article .
   * record will be update in  zb_lief_bestellung table
   */
  def doArtUpd(ordEnt: OMSOOrderEntity, filter: Option[OMFilterEntity], con: Connection): Int = {
    var result = 0
    var pstmt: PreparedStatement = null
    try {
      pstmt = con.prepareStatement(artUpdQuery)

      val addArtList = ordEnt.articles.filter(ele => ele.getChangeType == StateChangeType.UPDATE && ele.artStatus.equalsIgnoreCase(RootAppConstants.STATUS_ADD))
      addArtList.isEmpty match {
        case true => log.debug("")
        case false => {
          log.debug(" artUpdQuery=> " + artUpdQuery)
          addArtList.foreach(artEle => {
            /* Updating the order qty and price */
            pstmt.setFloat(1, artEle.ordQty) // quantity update 
             if (artEle.price == 0)  pstmt.setObject(2, null)
           else pstmt.setFloat(2, artEle.price)
           // pstmt.setFloat(2, artEle.price) // price update
            /* To set the auditing fields */
            pstmt.setString(3, filter.get.loggedInUserID)
            pstmt.setTimestamp(4, DateUtil.utilDateToSqlTimestamp(new Date()))
            /*where clauss*/
            pstmt.setLong(5, ordEnt.ordNo) // order number
            pstmt.setInt(6, artEle.projArtId) // project article id

            pstmt.addBatch()
          }) // end of article loop
          pstmt.executeBatch()
          log.debug(" article update  successfully done .. for ordNr[ " + ordEnt.ordNo + "]")
        } // end of case false
      } // end of match      

    } catch {
      case sqlE: SQLException => {
        log.error("doArtUpd() SQL operation is failed:" ,sqlE)
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("doArtUpd() operation is failed:" ,e)
        result = -1
        throw e
      }
    } finally {
      /* do finally operations */
      if (pstmt != null) pstmt.close()

    } //end of try
    result
  } // end of  doArtUpd

  /**
   * This method will the close the articles for an order(s)
   * Closing article is nothing but setting the artikel_status column in zb_lief_bestellung to 'CLO'
   */
  def doClose(ordEnt: OMSOOrderEntity, filter: Option[OMFilterEntity], con: Connection): Int = {
    var result = 0
    var pstmt: PreparedStatement = null
    try {
      pstmt = con.prepareStatement(cloArtQuery)

      val closeArtList = ordEnt.articles.filter(ele => ele.getChangeType == StateChangeType.CLOSE)
      closeArtList.isEmpty match {
        case true => log.debug("")
        case false => {
          log.debug(" cloArtQuery=> " + cloArtQuery)
          closeArtList.foreach(artEle => {
            /* To set the auditing fields */
            pstmt.setString(1, filter.get.loggedInUserID)
            pstmt.setTimestamp(2, DateUtil.utilDateToSqlTimestamp(new Date()))

            /* where Clause  */
            pstmt.setLong(3, ordEnt.ordNo)
            pstmt.setInt(4, artEle.projArtId)

            pstmt.addBatch()
          }) // end of article loop
          pstmt.executeBatch()
          log.debug(" article Close  successfully done .. for ordNr[ " + ordEnt.ordNo + "]")
        } // end of case false
      } // end of match            

    } catch {
      case sqlE: SQLException => {
        log.error("doClose() SQL operation is failed:" ,sqlE)
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("doClose() operation is failed:" ,e)
        result = -1
        throw e
      }
    } finally {
      /* do finally operations */
      if (pstmt != null) pstmt.close()

    } //end of try
    result
  } // end of  doClose	 
  
  
  /**
   * This method will the close the articles for an order(s)
   * Closing article is nothing but setting the artikel_status column in zb_lief_bestellung to 'CLO'
   */
  def doCloseForNotififedOrds(ordEnt: OMSOOrderEntity, filter: Option[OMFilterEntity], con: Connection): Int = {
    var result = 0
    var pstmt: PreparedStatement = null
    try {
      pstmt = con.prepareStatement(cloArtQuery4NotififedOrds)

      val closeArtList = ordEnt.articles.filter(ele => ele.getChangeType == StateChangeType.CLOSE)
      closeArtList.isEmpty match {
        case true => log.debug("")
        case false => {
          log.debug(" cloArtQuery=> " + cloArtQuery4NotififedOrds)
          closeArtList.foreach(artEle => {
           
            /* To set the auditing fields */            
            pstmt.setString(1, filter.get.loggedInUserID)
            pstmt.setTimestamp(2, DateUtil.utilDateToSqlTimestamp(new Date()))

            /* where Clause  */
            pstmt.setLong(3, ordEnt.ordNo)
            pstmt.setInt(4, artEle.projArtId)

            pstmt.addBatch()
          }) // end of article loop
          pstmt.executeBatch()
          log.debug(" article Close  successfully done .. for ordNr[ " + ordEnt.ordNo + "]")
        } // end of case false
      } // end of match            

    } catch {
      case sqlE: SQLException => {
        log.error("doCloseForNotififedOrds() SQL operation is failed:" ,sqlE)
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("doCloseForNotififedOrds() operation is failed:" ,e)
        result = -1
        throw e
      }
    } finally {
      /* do finally operations */
      if (pstmt != null) pstmt.close()

    } //end of try
    result
  } // end of  doCloseForNotififedOrds	
  
  
   /**
   * This method will  delete the articles for an order(s).ie only soft delete
   * deleting article(s) is nothing but setting the artikel_status column in zb_lief_bestellung to 'PRE_DEL'
   * if distribution exists , status,status_export_store and status_export_mdls columns  in zb_bkz_verteilung setting to 'PRE_DEL'
   */
  def doDelete(ordEnt: OMSOOrderEntity, filter: Option[OMFilterEntity], con: Connection): Int = {
    var result = 0
    var pstmtOrdChild: PreparedStatement = null
    var pstmtAddDel: PreparedStatement = null
    var pstmtDist: PreparedStatement = null
    try {
      pstmtOrdChild = con.prepareStatement(delArtAtOrdQuery) //zb_lief_bestellung
      pstmtAddDel = con.prepareStatement(delAddedArtOrdQuery) //zb_lief_bestellung
      pstmtDist = con.prepareStatement(delArtAtDistQuery) //zb_bkz_verteilung
      val deleteArtList = ordEnt.articles.filter(ele => ele.getChangeType == StateChangeType.DELETE).filter(ele=>ele.newOrdNr==0&&ele.suppNo==0)
      log.info(" the deleted article list"+deleteArtList)
      var isExcuteDist = false
      var isAddArtExists = false
      var isDelArtExists = false
      deleteArtList.isEmpty match {
        case true => log.debug("")
        case false => {
          log.debug(" delArtAtOrdQuery=> " + delArtAtOrdQuery)

          deleteArtList.foreach(artEle => {
            artEle.artStatus match {
              case RootAppConstants.STATUS_ADD => {
               /**QC31580*/
               /* where Clause  */
                pstmtAddDel.setLong(1, ordEnt.ordNo)
                pstmtAddDel.setInt(2, artEle.projArtId)
                pstmtAddDel.addBatch()
                isAddArtExists = true

              }
              case _ => {
            /*QC19033*/
            pstmtOrdChild.setFloat(1, artEle.orgOrdQty)
            /* To set the auditing fields */
            pstmtOrdChild.setString(2, filter.get.loggedInUserID)
            pstmtOrdChild.setTimestamp(3, DateUtil.utilDateToSqlTimestamp(new Date()))

            /* where Clause  */
            pstmtOrdChild.setLong(4, ordEnt.ordNo)
            pstmtOrdChild.setInt(5, artEle.projArtId)
            pstmtOrdChild.addBatch()
            isDelArtExists = true

            /* if at least one distribution exists then update in zb_bkz_verteilung table */
            artEle.distQty > 0 match {
              case false => log.debug("")
              case true => {
                isExcuteDist = true
                log.debug(" delArtAtDistQuery=> " + delArtAtDistQuery)
                /* To set the auditing fields */
                pstmtDist.setString(1, filter.get.loggedInUserID)
                pstmtDist.setTimestamp(2, DateUtil.utilDateToSqlTimestamp(new Date()))

                /* where Clause  */
                pstmtDist.setLong(3, ordEnt.tid)
                pstmtDist.setInt(4, artEle.projArtId)
                pstmtDist.addBatch()
              } // end of inner case 

                }
              }

            } // end of inner match             
          }) // end of article loop

          /* To capture the deleted orders, which will be used in STAS msg while saving*/
          captureDeletedOrders(ordEnt, deleteArtList)

          if(isDelArtExists) pstmtOrdChild.executeBatch()
          if (isExcuteDist) pstmtDist.executeBatch()
          if(isAddArtExists) pstmtAddDel.executeBatch()
          log.debug(" article Delete  successfully done .. for ordNr[ " + ordEnt.ordNo + "]")
        } // end of outer case false
      } // end of outer match            

    } catch {
      case sqlE: SQLException => {
        log.error("doDelete() SQL operation is failed: " ,sqlE)
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("doDelete() operation is failed: " ,e)
        result = -1
        throw e
      }
    } finally {
      /* do finally operations */
      if (pstmtOrdChild != null) pstmtOrdChild.close()
      if (pstmtDist != null) pstmtDist.close()

    } //end of try
    result
  } // end of  doDelete		
  
     /**
   * This method will  delete the articles for an order(s).ie only soft delete
   * deleting article(s) is nothing but setting the artikel_status column in zb_lief_bestellung to 'PRE_DEL'
   * if distribution exists , status,status_export_store and status_export_mdls columns  in zb_bkz_verteilung setting to 'PRE_DEL'
   */
  def doDeleteNotifiedOrd(ordEnt: OMSOOrderEntity, filter: Option[OMFilterEntity], con: Connection): Int = {
    var result = 0
    var pstmtOrdChild: PreparedStatement = null
    var pstmtAddDel: PreparedStatement = null
    var pstmtDist: PreparedStatement = null
    try {
      pstmtOrdChild = con.prepareStatement(delArtAtOrdQuery4NotifiedOrds) //zb_lief_bestellung
      val deleteArtList = ordEnt.articles.filter(ele => ele.getChangeType == StateChangeType.DELETE).filter(ele=>ele.newOrdNr==0&&ele.suppNo==0)
      log.info(" the deleted article list"+deleteArtList)
      var isExcuteDist = false
      var isAddArtExists = false
      var isDelArtExists = false
      deleteArtList.isEmpty match {
        case true => log.debug("")
        case false => {
          log.debug(" delArtAtOrdQuery=> " + delArtAtOrdQuery4NotifiedOrds)

          deleteArtList.foreach(artEle => {
            
            artEle.artStatus match {
              case RootAppConstants.STATUS_ADD => {
               /**QC31580*/
               /* where Clause  */
                pstmtAddDel.setLong(1, ordEnt.ordNo)
                pstmtAddDel.setInt(2, artEle.projArtId)
                pstmtAddDel.addBatch()
                isAddArtExists = true

              }
              case _ => {
            /*QC19033*/
            pstmtOrdChild.setFloat(1, artEle.orgOrdQty)
            /* To set the auditing fields */
            pstmtOrdChild.setString(2, filter.get.loggedInUserID)
            pstmtOrdChild.setTimestamp(3, DateUtil.utilDateToSqlTimestamp(new Date()))

            /* where Clause  */
            pstmtOrdChild.setLong(4, ordEnt.ordNo)
            pstmtOrdChild.setInt(5, artEle.projArtId)
            pstmtOrdChild.addBatch()
            isDelArtExists = true

            /* if at least one distribution exists then update in zb_bkz_verteilung table */
            artEle.distQty > 0 match {
              case false => log.debug("")
              case true => {
                isExcuteDist = true
                log.debug(" delArtAtDistQuery=> " + delArtAtDistQuery)
                /* To set the auditing fields */
                pstmtDist.setString(1, filter.get.loggedInUserID)
                pstmtDist.setTimestamp(2, DateUtil.utilDateToSqlTimestamp(new Date()))

                /* where Clause  */
                pstmtDist.setLong(3, ordEnt.tid)
                pstmtDist.setInt(4, artEle.projArtId)
                pstmtDist.addBatch()
              } // end of inner case 

                }
              }

            } // end of inner match             
          } ) // end of article loop

          /* To capture the deleted orders, which will be used in STAS msg while saving*/
          captureDeletedOrders(ordEnt, deleteArtList)

          if(isDelArtExists) pstmtOrdChild.executeBatch()
          if (isExcuteDist) pstmtDist.executeBatch()
          if(isAddArtExists) pstmtAddDel.executeBatch()
          log.debug(" article Delete  successfully done .. for ordNr[ " + ordEnt.ordNo + "]")
        } // end of outer case false
      } // end of outer match            

    } catch {
      case sqlE: SQLException => {
        log.error("doDeleteNotifiedOrd() SQL operation is failed: " ,sqlE)
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("doDeleteNotifiedOrd() operation is failed: " ,e)
        result = -1
        throw e
      }
    } finally {
      /* do finally operations */
      if (pstmtOrdChild != null) pstmtOrdChild.close()
      if (pstmtDist != null) pstmtDist.close()

    } //end of try
    result
  } // end of  doDeleteNotifiedOrd

  // maintains all the deleted orders to avoid discrepencies in STAS distribution
  def captureDeletedOrders(ordEnt: OMSOOrderEntity, deleteArtList: ListBuffer[OMSOArticleEntity]): Unit = {
    deleteArtList.foreach(artEle => {
      RootApp.fillDeleteOrdList(new OMSOFlatEntity(
        ordEnt.ordNo,
        ordEnt.ordType,
        ordEnt.ordDay,
        ordEnt.delDay,
        ordEnt.suppNo,
        ordEnt.suppName,
        ordEnt.dcNo,
        ordEnt.projectId,
        ordEnt.tid,
        artEle.art,
        artEle.variant,
        artEle.gebi,
        artEle.subSys,
        0,
        0,
        0,
        0,
        artEle.projArtId,
        artEle.artStatus,
        ordEnt.ordStatus,
        0,
        0))
    })

    RootApp.getDeleteOrdList.foreach(Ele => log.debug("deleted article ........" + Ele.art.toString + " " + Ele.ordNo + " " + Ele.ord_tid))
  } //end of captureDeletedOrders

  def getArticles(ordTid: Int) = {
    new ListBuffer[OMSOArticleEntity]
  }

  def getStores(avg: ArtVarGeb) = {
    new ListBuffer[OMSOStoreEntity]
  }

  /**
   * Based on the query:
   *
   * Query 1: checkCloseQuery:- To check whether the given articles can be closed or not.
   *          If the order is distributed and export is not yet done, that article cann't be closed.
   *
   * Query 2: checkDelPrQtyUpdQuery:- If a GI exists for the article, then no Del/Pr_upd/Qu_upd allowed
   */
  def canDoOperationsOnArticles(distOrds: (ListBuffer[Int], ListBuffer[Int]), query: String): ListBuffer[BkzArticle] = {
    val con = RootApp.datasource.getConnection()
    var lbBkzArt = ListBuffer[BkzArticle]()
    var pstmtDist: PreparedStatement = null
    try {
      val whereClause = " and tid_lief in ( " + distOrds._1.mkString(",") + " ) and projektartikel_xd_id in ( " + distOrds._2.mkString(",") + ") "

      pstmtDist = con.prepareStatement(query + whereClause)
      val rs = pstmtDist.executeQuery()

      while (rs.next()) {
        lbBkzArt.append(BkzArticle(rs.getInt("TID_LIEF"), rs.getInt("ART_NR"), rs.getInt("VAR"), rs.getInt("GEBI_NR"), rs.getInt("projektartikel_xd_id")))
      }
    } catch {
      case sqlE: SQLException => {
        log.error("canDoOperationsOnArticles() SQL operation is failed: " ,sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("canDoOperationsOnArticles() operation is failed: " ,e)
        throw e
      }
    } finally {
      /* do finally operations */
      if (pstmtDist != null) pstmtDist.close()
      if (con != null) con.close()
    } //end of try
    lbBkzArt
  } // end of  doDelete	
  
   
 def inserttheDistributedRecords(ordEnty:OMSOOrderEntity,filter: Option[OMFilterEntity], con: Connection):Int={
   
    var result=0
     try{
     val articles=ordEnty._articles.filter { supEle => supEle.suppNo!=0  && !supEle.artStatus.equals(STATUS_PRE_DEL) && supEle.distQty>0 }
     
     
      log.info(" the articles for the distibution are"+articles)
     articles.foreach{art=>
     val list= getidMap(con,art,ordEnty)  
     
      log.info(" the articles for the distibution are"+list)
     
     result=insertStockDistRecords(list,filter,art.newTid, con)
     
     log.info(" insertion for stockDistribution completed"+list)
     }
     
     }catch {
      case sqlE: SQLException => {
        log.error("getDateMap() SQL operation is failed ")
        throw sqlE
      }
      case e: Throwable => {
        log.error("getDateMap() operation is failed ")
        throw e
      }

    } finally {
      
    }
    
   result
 }
 
 
 def getidMap(con:Connection,artEnty:OMSOArticleEntity,ord:OMSOOrderEntity): HashMap[(Int,Int),(Int,Int,Int,Int,Int,Int,Int,Long,Long)] = {
    var pstmt: PreparedStatement = null
    var rs: ResultSet = null
    var dateTuple = new HashMap[(Int,Int),(Int,Int,Int,Int,Int,Int,Int,Long,Long)]()  
    try {         
      pstmt = con.prepareStatement(getTidsToDeleteDistribution)   
      pstmt.setInt(1, ord.tid)
       pstmt.setInt(2, artEnty.projArtId)
       rs = pstmt.executeQuery()
      while (rs.next()) {     
        var tid=rs.getInt("tid")
        var tid_lief=rs.getInt("tid_lief")
        var artNr = rs.getInt("ART_NR")
        var varNr = rs.getInt("VAR")
        var gebi_nr =rs.getInt("gebi_nr")
        var subsys_art_nr =rs.getInt("subsys_art_nr")
        var soll_menge_1 =rs.getInt("soll_menge_1")
        var akt_menge_1 =rs.getInt("akt_menge_1")
        
        var markt_bestell_pos_1=rs.getLong("markt_bestell_pos_1")
        var markt_bestell_nr_1=rs.getLong("markt_bestell_nr_1")
        var projektartikel_xd_id=rs.getInt("projektartikel_xd_id")
        
         
        dateTuple += ( (tid,projektartikel_xd_id)->( tid_lief,artNr,varNr,gebi_nr,subsys_art_nr,soll_menge_1,akt_menge_1,markt_bestell_pos_1,markt_bestell_nr_1))
      }
    } catch {
      case sqlE: SQLException => {
        log.error("getDateMap() SQL operation is failed ")
        throw sqlE
      }
      case e: Throwable => {
        log.error("getDateMap() operation is failed ")
        throw e
      }

    } finally {
      if (rs != null) rs.close()
      if (pstmt != null) pstmt.close()
    }
     log.info(" getTidMap completed"+dateTuple)
    dateTuple
  }// getMOQPercentage


  
 
 
   /**To add stock order, insert new records in zb_bkz_verteilung with combination of store tid  and stock order tid_lief values*/
  def insertStockDistRecords( list: HashMap[(Int, Int), (Int, Int, Int, Int, Int, Int, Int, Long, Long)],filter: Option[OMFilterEntity], tid_lief:Long, con: Connection): Int = {
    var result = 0
    val pstmtChild: PreparedStatement = con.prepareStatement(query4DistChildTab)
    try {
      list.foreach { ele =>
        log.debug("insertStockDistRecords" + query4DistChildTab)
        pstmtChild.setLong(1, ele._1._1)
        pstmtChild.setLong(2, tid_lief)
        pstmtChild.setInt(3, ele._2._2)
        pstmtChild.setInt(4, ele._2._3)
        pstmtChild.setInt(5, ele._2._4)
        pstmtChild.setInt(6, ele._2._5)
        log.info(ele._2._6 + "------------------------------------soll_menge----------------------------")
        pstmtChild.setInt(7, ele._2._6)
        log.info(ele._2._7 + "---------------------------ake_menge-------------------------------------")
        pstmtChild.setInt(8, ele._2._7)
        pstmtChild.setLong(9, ele._2._8)
        pstmtChild.setLong(10, ele._2._9)
        /* To set the maintenance fields */
        pstmtChild.setString(11, filter.get.loggedInUserID) //ERST_PERS_NR
        pstmtChild.setTimestamp(12, DateUtil.utilDateToSqlTimestamp(new Date())) //ERST_DAT
        pstmtChild.setString(13, filter.get.loggedInUserID) //AEND_PERS_NR
        pstmtChild.setTimestamp(14, DateUtil.utilDateToSqlTimestamp(new Date())) //LETZ_AEND_DAT

        pstmtChild.setInt(15, ele._1._2) // PROJEKTARTIKEL_XD_ID

        pstmtChild.addBatch()
      }
      var lrt = pstmtChild.executeBatch()

      /*set back the difference  qty in zb_lief_bestellung.verteilte_menge column*/
      var updQty = 0f

      /*get the  updated new qty  */
      list.foreach(stEle => {
        updQty += (stEle._2._7)
      }) // end of stEle loop          

      /*find the distribution fro the stores and update in stock table */
      val stockDiff = updQty

      /* set back the distribution zb_lief_bestellung */

      setBackStock(stockDiff, tid_lief, list.head._1._2, filter, con)

    } catch {
      case sqlE: SQLException => {
        log.error("insertStockDistRecords operation is failed for SA")
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("insertStockDistRecords operation is failed for SA")
        result = -1
        throw e
      }
    } finally {
      if (pstmtChild != null) pstmtChild.close()
    } //end of finally
    result
  }

  
  
  /**
   * This method will insert  record into zb_t_export_steuerung_xd table with exp_type values 10 and 11
   */
  def doIns2Steuerung(dcNo:Int,delday:Date,filter: Option[OMFilterEntity],con:Connection): Int = {
    var result = 0
    var pstmt: PreparedStatement = null
    val expTypeMDLS = 10
    val expTypeStore = 11
 
    try {    
      pstmt = con.prepareStatement(qry2In2Steuerung)
      log.debug(" doIns2Steuerung()=> qry2In2Steuerung : " + qry2In2Steuerung)    
      val result = doExport(con)
      if (result == null) {
        log.debug(" OIFileUploadExportHandler() => PRED Orders Exported successfully ")
      }
      if (!isRecExistInSteuerung(dcNo,delday, expTypeStore, con,filter)) {
        pstmt.setInt(1, expTypeStore) //EXP_TYP 11 for STORE
        pstmt.setDate(2, DateUtil.getCurrentDate()) //BESTELL_DAT
        pstmt.setDate(3, DateUtil.toSqlDate(delday)) // LIEFER_DAT
        pstmt.setInt(4, RootApp.vl_HierLfd) //VL_HIER_LFD
        /* To set the maintenance fields */
        pstmt.setString(5, filter.get.loggedInUserID) //ERST_PERS_NR
        pstmt.setTimestamp(6, DateUtil.utilDateToSqlTimestamp(new Date())) //ERST_DAT
        pstmt.setString(7, filter.get.loggedInUserID) //AEND_PERS_NR
        pstmt.setTimestamp(8, DateUtil.utilDateToSqlTimestamp(new Date())) //LETZ_AEND_DAT        
        pstmt.setInt(9, filter.get.puar) // EKSG
        pstmt.setInt(10, dcNo) // LAGER_LIEF_NR
        pstmt.execute()
      }
      log.debug(" OIFileUploadExportHandler() => record added into zb_t_export_steuerung_xd   successfully done ")

    } catch {
      case sqlE: SQLException => {
        log.error("OIFileUploadExportHandler() => doIns2Steuerung() SQL operation is failed:" ,sqlE)
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("OIFileUploadExportHandler() =>  doIns2Steuerung() operation is failed:" ,e)
        result = -1
        throw e
      }
    } finally {
      /* do finally operations */
      if (pstmt != null) pstmt.close()
    } //end of try
    result
  } // end of  doIns2Steuerung  

  
   /* check MDLS/STORE record existence in  zb_t_export_steuerung_xd table for the export triggering */
  def isRecExistInSteuerung(dcNo:Int,delday:Date,expType: Int, con: Connection,filter: Option[OMFilterEntity]): Boolean = {
    var blnExists = false
    var pstmt: PreparedStatement = null
    try {
      log.debug(" qry2CheckRecInSteuerung=> " + qry2CheckRecInSteuerung)
      pstmt = con.prepareStatement(qry2CheckRecInSteuerung)
      pstmt.setInt(1, expType)
      pstmt.setInt(2, RootApp.vl_HierLfd)
      pstmt.setInt(3,filter.get.puar)
      pstmt.setInt(4, dcNo)
      
      pstmt.setDate(5, DateUtil.getCurrentDate())
      pstmt.setDate(6, DateUtil.toSqlDate(delday))
      val rs = pstmt.executeQuery()
      while (rs.next()) {
        val cnt = rs.getLong("cnt")
        blnExists = if (cnt == 0) false else true

      } //end of while      
      if (rs != null) rs.close()
    } catch {
      case sqlE: SQLException => {
        log.error(" OIFileUploadExportHandler() => isMDLSRecExistInSteuerung ()      failed  :" ,sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("OIFileUploadExportHandler() =>  isMDLSRecExistInSteuerung ()     failed :" ,e)
        throw e
      }
    } finally {

      if (pstmt != null) pstmt.close()
    } //end of try
    blnExists
  } //end of isMDLSRecExistInSteuerung  

    def doExport(con: Connection): String = {
    log.info("Start: PRED Order Export clicked");
    try {
      val result = exportPredOrders(con)
      log.debug("PRED Order doExport() result:" + result)
      result
    } catch {
      case e: Exception => {
        log.debug("  OIFileUploadExportHandler() => doExport() for PRED Orders export failed " ,e)
        throw e
      }
    }
  } //end of doExport
  /**
   * Performs export functionality
   */
  def exportPredOrders(con: Connection): String = {
    var stmt: CallableStatement = null

    /** Get the In Memory Article Information */
    try {
      log.debug("Start exportPredOrders ...")

      stmt = con.prepareCall("{? = call ZB150K01.export_105_rush_pred(?,trunc(?))}")
      log.debug(" exportPredOrders: procedure  { ? = call ZB150K01.export_105_rush_pred(?,?)} ")
      log.debug("Export a PRED order with Order day : " + DateUtil.toSqlDate())
      //set out parameters
      stmt.registerOutParameter(1, java.sql.Types.VARCHAR)
      //set Input parameters
      stmt.setString(2, PRED_TYP)
      stmt.setDate(3, DateUtil.toSqlDate())
      // Execute the procedure call 
      stmt.execute();

      val msg = stmt.getString(1)
      msg
    } catch {
      case sqlE: SQLException => {
        throw sqlE
      }
      case e: Exception => {
        throw e
      }
    } finally {
      if (stmt != null) stmt.close()
    } //end of finally
  } //end of exportPredOrders
 
  

  //============================== slq queries ============================================ 

  val insertPredQuery = """
				insert into zb_lief_bestellung                                  
				(   TID                            ,                                
					BESTELL_NR                     ,
					BESTELL_TYP                    ,
					ART_NR            			   ,
					VAR              			   , 
					GEBI_NR              		   ,
					BESTELL_MENGE        		   ,
                    VERTEILTE_MENGE                ,
					EK_PREIS_EUR                   ,
					ERST_PERS_NR                   ,
					ERST_DAT                       ,
					AEND_PERS_NR                   ,
					LETZ_AEND_DAT                  ,
					ARTIKEL_STATUS                 ,
					PROJEKTARTIKEL_XD_ID           ,
    				SUBSYS_ART_NR	,
    				bestellung_xd_id
    			)                                                               
			values                                                          
				(                                                               
			 		 ?				 					---tid           1                         
					,?									---BESTELL_NR   2			                            
					,'STOC'	  					        ---BESTELL_TYP                     
					,?									---ART_NR          3                              
					,?								    ---VAR             4                        
					,?   								---GEBI_NR         5                               
					,?			  				        ---BESTELL_MENGE    6  
                    ,0                                  --- VERTEILTE_MENGE
				    ,?								    ---EK_PREIS_EUR     7                     
    				,?									---ERST_PERS_NR    8                
					,?									---ERST_DAT        9               
					,?									---AEND_PERS_NR    10                
					,?									---LETZ_AEND_DAT   11            
    				,?									---ARTIKEL_STATUS  12               
					,?                                  ---PROJEKTARTIKEL_XD_ID  13   
    				,?									----SUBSYS_ART_NR 14	
                    ,0                    ----bestellung_xd_id
				)                                                               
    	"""
  
  
  val insertPredQueryForNotifiedOrds = """
				insert into zb_lief_bestellung                                  
				(   TID                            ,                                
					BESTELL_NR                     ,
					BESTELL_TYP                    ,
					ART_NR            			   ,
					VAR              			   , 
					GEBI_NR              		   ,
					BESTELL_MENGE        		   ,
                    VERTEILTE_MENGE                ,
					EK_PREIS_EUR                   ,
					ERST_PERS_NR                   ,
					ERST_DAT                       ,
					AEND_PERS_NR                   ,
					LETZ_AEND_DAT                  ,
					ARTIKEL_STATUS                 ,
					PROJEKTARTIKEL_XD_ID           ,
    				SUBSYS_ART_NR	   				
    			)                                                               
			values                                                          
				(                                                               
			 		 ?				 					---tid           1                         
					,?									---BESTELL_NR   2			                            
					,'STOC'	  					        ---BESTELL_TYP                     
					,?									---ART_NR          3                              
					,?								    ---VAR             4                        
					,?   								---GEBI_NR         5                               
					,?			  				        ---BESTELL_MENGE    6  
                    ,0                                  --- VERTEILTE_MENGE
				    ,?								    ---EK_PREIS_EUR     7                     
    				,?									---ERST_PERS_NR    8                
					,?									---ERST_DAT        9               
					,?									---AEND_PERS_NR    10                
					,?									---LETZ_AEND_DAT   11            
    				,?									---ARTIKEL_STATUS  12               
					,?                                  ---PROJEKTARTIKEL_XD_ID  13   
    				,?									----SUBSYS_ART_NR 14	
				)                                                               
    	"""

/*
   * update query for the qty in  ZB_LIEF_BESTELLUNG table based on the given  project article id  and order Nr 
   */
  var qtyUpdQuery = """ 
	   				update zb_lief_bestellung set artikel_status = '""" + RootAppConstants.STATUS_QU_UPD + """'   
		   										, bestell_menge      = ? 
		   										, bestell_menge_letzt = (case when (artikel_status='EXP' or bestellung_xd_id=2)
                                                                        then ? else bestell_menge_letzt end)
	   											, aend_pers_nr       = ?
		   										, letz_aend_dat      = ?
		   										,bestellung_xd_id=0  
		   			where  1				  = 1 
		   			and  bestell_nr 		  = ? 
		   			and  projektartikel_xd_id = ?  
	   			"""

	/*
   * update query for the qty in  ZB_LIEF_BESTELLUNG table based on the given  project article id  and order Nr 
   */
  var qtyUpdQuery4NotifiedOrds = """ 
	   				update zb_lief_bestellung set artikel_status = '""" + RootAppConstants.STATUS_NOTIFY + """'
	   				              ,  bestell_menge      = ? 
		   										, bestell_menge_letzt = (case when ((artikel_status is NULL or artikel_status in ('NOTIFY')) or bestellung_xd_id=2)
                                                                        then ? else bestell_menge_letzt end)
	   											, aend_pers_nr       = ?
		   										, letz_aend_dat      = ?
		   			where  1				  = 1 
		   			and  bestell_nr 		  = ? 
		   			and  projektartikel_xd_id = ?  
	   			"""   				
	   				
	   				
  /**
   *        update the delivery day of the order
   */
  var qtyOrdDelDayUpd = """ 
	   				update zb_bestellung set bestell_status = '""" + RootAppConstants.STATUS_DAT_UPD + """'   
		   										, liefer_dat      = ? 
		   										, liefer_dat_letzt = ?
	   											, aend_pers_nr       = ?
		   										, letz_aend_dat      = ? 
												,bestellung_xd_id=0 
		   			where  1				  = 1 
		   			and  bestell_nr 		  = ? 
	   			"""
	   				
	    /**
   *        update the delivery day of the order
   */
  var qtyOrdDelDayUpd4NotifiedOrds = """ 
	   				update zb_bestellung set liefer_dat      = ? 
		   										, liefer_dat_letzt = ?
                            ,aend_pers_nr = ?
                            ,letz_aend_dat = ?
                    where      bestell_nr = ?
	   			"""
  
    /**
   *        update the delivery day of the order
   */
  var artStatusUpd4DelDayUpd = """ 
	   				update Zb_Lief_Bestellung  set artikel_status = '""" + RootAppConstants.STATUS_NOTIFY + """',
                              aend_pers_nr = ?,
                              letz_aend_dat = ?
                        where 
                         bestell_nr = ?
                         and nvl(artikel_status,'NEW') <> 'CLO'
                         and (nvl(bestell_menge,0) != 0 or nvl(ek_preis_eur,0) != 0)
	   			"""
	 

  /*
   * update query for the price in  ZB_LIEF_BESTELLUNG table based on the given  project article id  and order Nr 
   */
  var priceUpdQuery = """ 
	   				update zb_lief_bestellung set artikel_status = '""" + RootAppConstants.STATUS_PR_UPD + """' 
		   										, ek_preis_eur       = ? 
		   										, ek_preis_eur_letzt = (case when (artikel_status='EXP' or bestellung_xd_id=2)
                                                                        then ? else ek_preis_eur_letzt end) 
		   										, aend_pers_nr       = ?
		   										, letz_aend_dat      = ?  
		   										,bestellung_xd_id=0
		   			where  1				  = 1 
		   			and  bestell_nr 		  = ? 
		   			and  projektartikel_xd_id = ?  
	   			"""
	   				
	 
	 /*
   * update query for the price in  ZB_LIEF_BESTELLUNG table based on the given  project article id  and order Nr 
   */
  var priceUpdQuery4NotifiedOrds = """ 
	   				update zb_lief_bestellung set artikel_status = '""" + RootAppConstants.STATUS_NOTIFY + """'
	   				               ,ek_preis_eur       = ? 
		   										, ek_preis_eur_letzt = (case when ((artikel_status is NULL or artikel_status in ('NOTIFY')) or bestellung_xd_id=2)
                                                                        then ? else ek_preis_eur_letzt end) 
		   										, aend_pers_nr       = ?
		   										, letz_aend_dat      = ?  
		   			where  1				  = 1 
		   			and  bestell_nr 		  = ? 
		   			and  projektartikel_xd_id = ?  
	   			"""  				

	   				
  /*
   * update query for the qty in  ZB_LIEF_BESTELLUNG table based on the given  project article id  and order Nr 
   */
  var priceQtyUpdQuery = """ 
	   				update zb_lief_bestellung set artikel_status = '""" + RootAppConstants.STATUS_PR_QU_UPD + """'
		   										, ek_preis_eur       = ? 
		   										, ek_preis_eur_letzt = (case when (artikel_status='EXP' or bestellung_xd_id=2)
                                                                        then ? else ek_preis_eur_letzt end)  
		   										, bestell_menge      = ? 
		   										, bestell_menge_letzt = (case when (artikel_status='EXP' or bestellung_xd_id=2)
                                                                        then ? else bestell_menge_letzt end) 
	   											, aend_pers_nr       = ?
		   										, letz_aend_dat      = ?  
		   										,bestellung_xd_id=0
		   			where  1				  = 1 
		   			and  bestell_nr 		  = ? 
		   			and  projektartikel_xd_id = ?  
	   			"""
	   				
	   
	  /*
   * update query for the qty in  ZB_LIEF_BESTELLUNG table based on the given  project article id  and order Nr 
   */
  var priceQtyUpdQuery4NotifiedOrds = """ 
	   				update zb_lief_bestellung set artikel_status = '""" + RootAppConstants.STATUS_NOTIFY + """'
	   				              ,ek_preis_eur       = ? 
		   										, ek_preis_eur_letzt = (case when ((artikel_status is NULL or artikel_status in ('NOTIFY')) or bestellung_xd_id=2)
                                                                        then ? else ek_preis_eur_letzt end)  
		   										, bestell_menge      = ? 
		   										, bestell_menge_letzt = (case when ((artikel_status is NULL or artikel_status in ('NOTIFY')) or bestellung_xd_id=2)
                                                                        then ? else bestell_menge_letzt end) 
	   											, aend_pers_nr       = ?
		   										, letz_aend_dat      = ?  
		   			where  1				  = 1 
		   			and  bestell_nr 		  = ? 
		   			and  projektartikel_xd_id = ?  
	   			""" 				

  /*
   * update query for the qty/price in  ZB_LIEF_BESTELLUNG table based on the given  project article id  and order Nr 
   */
  var artUpdQuery = """ 
	   				update zb_lief_bestellung set artikel_status = decode(artikel_status, '""" + RootAppConstants.STATUS_DEL + """', '""" + RootAppConstants.STATUS_ADD + """' ,artikel_status  ) 
    											, bestell_menge       = ? 
                          ,liefer_menge=null
		   										, ek_preis_eur      = ? 
		   										, aend_pers_nr       = ?
		   										, letz_aend_dat      = ?  
		   										,bestellung_xd_id=0
		   			where  1				  = 1 
		   			and  bestell_nr 		  = ? 
		   			and  projektartikel_xd_id = ?  
	   			"""

  /*
   *  query for the status update for closed articles in  ZB_LIEF_BESTELLUNG table based on the given  project article id  and order Nr 
   */
  var cloArtQuery = """ 
	   				update zb_lief_bestellung set artikel_status = '""" + RootAppConstants.STATUS_CLO + """'
     											, aend_pers_nr   = ?
     											, letz_aend_dat  = ?  
     											,bestellung_xd_id=0
					where  1				  = 1 
					and bestell_nr 			  = ? 
					and  projektartikel_xd_id = ?  
	   			"""
	   				
	  
	   /*
   *  query for the status update for closed articles in  ZB_LIEF_BESTELLUNG table based on the given  project article id  and order Nr 
   */
  var cloArtQuery4NotififedOrds = """ 
	   				update zb_lief_bestellung set artikel_status = '""" + RootAppConstants.STATUS_CLO + """'
     											, aend_pers_nr   = ?
     											, letz_aend_dat  = ?  
					where  1				  = 1 
					and bestell_nr 			  = ? 
					and  projektartikel_xd_id = ?  
	   			"""
   				

  /*
   *  query for the status update for deleted order in  zb_bestellung table based on the given  order Nr 
   */
  var delOrdAtOrdQuery = """ 
	   				update zb_bestellung set bestell_status = '""" + RootAppConstants.STATUS_PRE_DEL + """'
     										, aend_pers_nr  = ?
     										, letz_aend_dat = ?  
     										,bestellung_xd_id=0
	     			where  1       = 1
	     			and bestell_nr = ?   
	   			"""

  /*
   *  query for the status update for deleted articles in  ZB_LIEF_BESTELLUNG table based on the given  project article id  and order Nr 
   */
  var delArtAtOrdQuery = """ 
	   				update zb_lief_bestellung set artikel_status   = '""" + RootAppConstants.STATUS_PRE_DEL + """'
     											, bestell_menge    = 0
       											, liefer_menge     = null
     											, verteilte_menge  = 0
	   											, we_menge         = 0
	   											, we_box           = 0
	   											, bestell_menge_letzt = ?	   				
     											, aend_pers_nr     = ?
     										    , letz_aend_dat    = ?  
     										    ,bestellung_xd_id=0
 					where  1                  = 1 
 					and  bestell_nr           = ? 
 					and  projektartikel_xd_id = ?  
	   			"""
	   				
	  /*
   *  query for the status update for deleted articles in  ZB_LIEF_BESTELLUNG table based on the given  project article id  and order Nr 
   */
  var delArtAtOrdQuery4NotifiedOrds = """ 
	   				update zb_lief_bestellung set artikel_status   = '""" + RootAppConstants.STATUS_NOTIFY_DEL + """'
     											, bestell_menge    = 0
     											,ek_preis_eur  = 0
       											, liefer_menge     = null
     											, verteilte_menge  = 0
	   											, we_menge         = 0
	   											, we_box           = 0
	   											, bestell_menge_letzt = ?	   				
     											, aend_pers_nr     = ?
     										    , letz_aend_dat    = ?  
 					where  1                  = 1 
 					and  bestell_nr           = ? 
 					and  projektartikel_xd_id = ?
 					and (bestell_menge != 0 or ek_preis_eur != 0)  
	   			"""

            
  /*
   *  query for the physical delete of the article which is just added and not yet exported. 
   */
  var delAddedArtOrdQuery = """ 
            delete zb_lief_bestellung  
          where  1                  = 1 
          and  bestell_nr           = ? 
          and  projektartikel_xd_id = ?
          and artikel_status   = '""" + RootAppConstants.STATUS_ADD + """'
	   			"""
          
  

  /*
   *  query for the status update for deleted articles in  zb_bkz_verteilung table based on the given  project article id   and order Nr 
   */
  var delArtAtDistQuery = """ 
						update  zb_bkz_verteilung zbv set zbv.status 			  = decode(zbv.status_export_mdls, '""" + RootAppConstants.STATUS_EXP + """', '""" + RootAppConstants.STATUS_QU_UPD + """' 
																												  ,zbv.status
																												)
     													 ,akt_menge_1             = 0
     													 ,akt_menge_2             = 0
     													 ,akt_menge_3             = 0
     													 ,akt_menge_4             = 0
     													 ,wa_menge                = null
     													 ,wa_box                  = null
     													 ,aend_pers_nr            = ?
     										    	 ,letz_aend_dat           = ?  
     										    	 ,bestellung_xd_id=0         										    		 
						where 1=1 
						and  ( akt_menge_1 +akt_menge_2 + akt_menge_3 +akt_menge_4) > 0
						and  zbv.tid_lief 				= ?
						and  zbv.projektartikel_xd_id   = ? 
	   			"""

  /*
	 * If order delivery day is modified then if the distribution is exists   then update  the distributions to 0                             
	 */
  var updDist2ZeroQuery = """ 
						update  zb_bkz_verteilung zbv  set
   															zbv.status 			  = decode(zbv.status_export_mdls,'""" + RootAppConstants.STATUS_EXP + """', '""" + RootAppConstants.STATUS_QU_UPD + """'
																												  ,zbv.status
																												)
														 ,akt_menge_1             = 0
     													 ,akt_menge_2             = 0
     													 ,akt_menge_3             = 0
     													 ,akt_menge_4             = 0
     													 ,aend_pers_nr            = ?
     										    		 ,letz_aend_dat           = ?  
     										    		 ,bestellung_xd_id=0     
						where 1=1 
						and  ( akt_menge_1 +akt_menge_2 + akt_menge_3 +akt_menge_4) > 0
						and   wa_menge is null 
						and  tid_lief 				= ?
					    and  zbv.projektartikel_xd_id   = ? 	
	   			"""

  /* removed check (and STATUS_EXPORT_MDLS <> 'EXP') as a part of QC_19032 */
  val checkCloseQueryHead = """
select distinct TID_LIEF, ART_NR, VAR, GEBI_NR, projektartikel_xd_id from zb_bkz_verteilung 
  where 1 = 1
    and (akt_menge_1 + akt_menge_2 + akt_menge_3 + akt_menge_4) > 0
   """

  /* removed check (and STATUS_EXPORT_MDLS <> 'EXP') as a part of QC_19032 */
  val checkDelPrQtyUpdQueryHead = """
select distinct TID_LIEF, ART_NR, VAR, GEBI_NR, projektartikel_xd_id from zb_bkz_verteilung 
  where 1 = 1
    and WA_MENGE > 0
   """

  val checkRecExists = """ select bestell_nr as VALUE
						from zb_lief_bestellung
						where 1=1 
						and bestell_nr 			 = ?
						and projektartikel_xd_id = ? 
					"""

  /* query for order if all the article under that order are  deleted. */
  val qry4CheckOrdDel = """
					select count(*)  as cnt
  					from zb_lief_bestellung 
					where 1=1 
					and ( artikel_status not in (   '""" + STATUS_PRE_DEL + """'   ,'""" + STATUS_DEL + """'  )    or  artikel_status  is   null ) 
					and tid = ?  
  """

  /* query to check whether distribution exists for the order */
  def qry2GetDist(onlyNewDist: Boolean = false) = {
    val expStatus = if (onlyNewDist) """ and status_export_mdls = 'NEW' """ else """"""
    """
					select sum( akt_menge_1 +akt_menge_2 + akt_menge_3 +akt_menge_4) dist
        					,projektartikel_xd_id projArtId
  					from zb_bkz_verteilung 
					where 1=1 
						and  ( akt_menge_1 +akt_menge_2 + akt_menge_3 +akt_menge_4) > 0
						and wa_menge is null					
						and  tid_lief 				= ?""" +expStatus +
						"""group by projektartikel_xd_id
	"""
  }

        
          
           /*Query to update  store assigned qty difference  in zb_lief_bestellung.verteilte_menge   */
  val updQry4SetBackStoc = """ 
						update zb_lief_bestellung zlb 
						       set zlb.verteilte_menge = greatest(nvl( verteilte_menge,0) + ( ? ) ,0) 
                                  ,zlb.aend_pers_nr  = ?
                                  ,zlb.letz_aend_dat = ?
  
						where 1                         = 1 
						and  zlb.tid                    = ?
						and  zlb.projektartikel_xd_id   = ?
  
"""
  
  

   
  /**
   * Query to insert a new PRED record into ZB_BKZ_VERTEILUNG.
   */
  val query4DistChildTab = """
			     
   			      insert into ZB_BKZ_VERTEILUNG 
												( 
												TID                            
												,TID_LIEF                       
												,ART_NR                         
												,VAR                            
												,GEBI_NR                        
												,SUBSYS_ART_NR                  
												,SOLL_MENGE_1                   
												,SOLL_MENGE_2                   
												,SOLL_MENGE_3                   
												,SOLL_MENGE_4                   
												,AKT_MENGE_1                    
												,AKT_MENGE_2                    
												,AKT_MENGE_3                    
												,AKT_MENGE_4                    
												,LETZTE_GES_MENGE               
												,MARKT_BESTELL_POS_1            
												,MARKT_BESTELL_POS_2            
												,MARKT_BESTELL_POS_3            
												,MARKT_BESTELL_POS_4            
												,MARKT_BESTELL_NR_1             
												,MARKT_BESTELL_NR_2             
												,MARKT_BESTELL_NR_3             
												,MARKT_BESTELL_NR_4             
												,MIAB_MENGE                     
												,VIELFACH_KZ                    
												,GESPERRT                       
												,VERTEIL_KZ                     
												,STATUS                         
												,EXPORT_NUMMER                  
												,STATUS_EXPORT_STORE            
												,STATUS_EXPORT_MDLS             
												,ERST_PERS_NR                   
												,ERST_DAT                       
												,AEND_PERS_NR                   
												,LETZ_AEND_DAT                  
												,PROJEKTARTIKEL_XD_ID           
												,BESTELLUNG_ZUGEORDNET          
												,WA_MENGE                       
												,WA_BOX                         
												) 
										values (
										        ?            ----TID                            
										       ,?             ----TID_LIEF                       
										       ,?             ----ART_NR                         
										       ,?             ----VAR                            
										       ,?             ----GEBI_NR                        
										       ,?             ----SUBSYS_ART_NR                  
										       ,?            ----SOLL_MENGE_1                   
										       ,0             ----SOLL_MENGE_2                   
										       ,0             ----SOLL_MENGE_3                   
										       ,0             ----SOLL_MENGE_4                   
										       ,?              ----AKT_MENGE_1                    
										       ,0             ----AKT_MENGE_2                    
										       ,0             ----AKT_MENGE_3                    
										       ,0             ----AKT_MENGE_4                    
										       ,null          ----LETZTE_GES_MENGE               
										       ,?             ----MARKT_BESTELL_POS_1            
										       ,0             ----MARKT_BESTELL_POS_2            
										       ,0             ----MARKT_BESTELL_POS_3            
										       ,0             ----MARKT_BESTELL_POS_4            
										       ,?             ----MARKT_BESTELL_NR_1             
										       ,0             ----MARKT_BESTELL_NR_2             
										       ,0             ----MARKT_BESTELL_NR_3             
										       ,0             ----MARKT_BESTELL_NR_4             
										       ,1             ----MIAB_MENGE                     
										       ,0             ----VIELFACH_KZ                    
										       ,0             ----GESPERRT                       
										       ,0             ----VERTEIL_KZ                     
										       ,2             ----EXPORT_NUMMER 
                           ,null          ----STATUS
										       ,'EPR'             ----STATUS_EXPORT_STORE            
										       ,'EXP'             ----STATUS_EXPORT_MDLS             
										       ,?             ----ERST_PERS_NR                   
										       ,?             ----ERST_DAT                       
										       ,?             ----AEND_PERS_NR                   
										       ,?             ----LETZ_AEND_DAT                  
										       ,?             ----PROJEKTARTIKEL_XD_ID  
										       ,0             ----BESTELLUNG_ZUGEORDNET         
										       ,null          ----WA_MENGE                       
										       ,null          ----WA_BOX                         
										    )
        """
 
  var getTidsToDeleteDistribution="""
    
     select tid,tid_lief,art_nr ,var ,gebi_nr ,subsys_art_nr,soll_menge_1,akt_menge_1,markt_bestell_pos_1,markt_bestell_nr_1 , projektartikel_xd_id  from zb_bkz_verteilung  where 
    tid_lief=? and projektartikel_xd_id=?  and akt_menge_1>0 and status_export_store='EPR' and status_export_mdls ='EXP'
    """
 
 
    var qry2CheckRecInSteuerung = """
                  select count(*)  as cnt 
              from zb_t_export_steuerung_xd
              where 1=1 
              and status             = 1            
              and exp_typ        = ?
                and vl_hier_lfd        = ?
                and eksg               = ?
                            and lager_lief_nr      = ?    
                and trunc(bestell_dat) = ?
              and trunc(liefer_dat)  = ?
    """
/*Insert query -- inserting stock distribution data into table 'ZB_T_EXPORT_STEUERUNG_XD'*/
  var qry2In2Steuerung = """
    insert into ZB_T_EXPORT_STEUERUNG_XD(
                T_EXPORT_STEUERUNG_XD_ID,   -- NUMBER(19,0) NOT NULL ENABLE,
                  EXP_TYP,                      -- NUMBER(2,0) NOT NULL ENABLE,
                  PROJECT_XD_ID,                -- NUMBER(19,0) NOT NULL ENABLE,
                  BESTELL_DAT,          -- DATE NOT NULL ENABLE,
                LIEFER_DAT,           -- DATE NOT NULL ENABLE,
                VL_HIER_LFD,                -- NUMBER(7,0) NOT NULL ENABLE,
                ERSTE_ZWEITE_LIEF_KZ,       -- NUMBER(1,0) NOT NULL ENABLE,
                MARKT_HIER_LFD,             -- NUMBER(7,0),
                STATUS,                     -- NUMBER(1,0) NOT NULL ENABLE,
                ERST_PERS_NR,               -- VARCHAR2(12 CHAR) NOT NULL ENABLE,
                ERST_DAT,           -- DATE NOT NULL ENABLE,
                AEND_PERS_NR,         -- VARCHAR2(12 CHAR) NOT NULL ENABLE,
                LETZ_AEND_DAT,          -- DATE NOT NULL ENABLE,
                EKSG,               -- NUMBER(3,0) DEFAULT 0 NOT NULL ENABLE,
                LIEF_NR,            -- NUMBER(5,0) DEFAULT 0 NOT NULL ENABLE,
                LAGER_LIEF_NR,          -- NUMBER(5,0) DEFAULT 0 NOT NULL ENABLE,
                EXP_NR                  -- NUMBER(10,0),                                                               
          ) values(
             HB6_SEQ01.nextval
              ,?            --10/11 MDLS/Store    1
              ,0            -- PROJECT_XD_ID    2
              ,trunc(?)            -- BESTELL_DAT      3
              ,?            -- LIEFER_DAT     4
              ,?            -- VL_HIER_LFD      5
              ,0            -- ERSTE_ZWEITE_LIEF_KZ 6
              ,null         -- MARKT_HIER_LFD   
              ,1            -- STATUS  (1)      7
              ,?            -- ERST_PERS_NR     8
              ,?            -- ERST_DAT       9
              ,?            -- AEND_PERS_NR     10
              ,?            -- LETZ_AEND_DAT    11
              ,?            -- EKSG         12
              ,0            -- LIEF_NR        13
              ,?            -- LAGER_LIEF_NR    14
              ,null         -- EXP_NR       
              )         
    """
 
 
 
  
  //-------------------- Define required classes if any. ---------------------------  
  @serializable
  case class BkzArticle(
    var tid_lief: Int,
    var artno: Int,
    var varno: Int,
    var gbno: Int,
    var projArtId: Int) {
    /* Prepare the avg object */
    def avg = new ArtVarGeb(artno, varno, gbno)
  }
}//end of class.