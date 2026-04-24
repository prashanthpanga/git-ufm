package net.metrosystems.ufm.ordermaintenance.stocdist.entity

import java.sql.Connection
import java.sql.PreparedStatement
import java.sql.ResultSet
import java.sql.SQLException
import java.util.Date
import scala.annotation.implicitNotFound
import scala.annotation.serializable
import net.metrosystems.base.persistence.DBGlue
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.util.DateUtil
import net.metrosystems.base.util.StateChangeType
import net.metrosystems.base.web.RootAppConstants._
import net.metrosystems.base.web.RootApp
import net.metrosystems.ufm.ordermaintenance.entity.OMFilterEntity
import java.sql.CallableStatement
import net.metrosystems.base.web.RootAppConstants

@serializable
class OMSDCUDGlue extends DBGlue[OMSDArticleEntity] {

  def defaultMapping = (rs: ResultSet) => {
    var phyQty = Option(rs.getFloat("phyQty"))
    if (rs.wasNull()) phyQty = None

    OMSDArticleEntity(
      rs.getInt("sgNo"), rs.getInt("artNo"), rs.getInt("varNo"), rs.getInt("gebiNo"),
      rs.getFloat("ufmPrice"), rs.getLong("ordNo"), rs.getFloat("moq"), rs.getBoolean("ordFactor"),
      rs.getString("distOrdStatus"), rs.getDate("stocOrdDay"), rs.getDate("stocDelDay"), rs.getDate("distDelDay"), rs.getDate("distOrdDay"), rs.getInt("suppNo"), rs.getString("suppName"), phyQty, rs.getFloat("ordQty"), rs.getFloat("distQty"), rs.getInt("projArtId"), rs.getLong("tid"), rs.getInt("expNr"))

  } // end of  defaultMapping()

  def loadAll() = _load("", Nil)
  def load(id: Int) = _load("", List(id)).head

  def save() = {}
  def save(entitiy: OMSDArticleEntity) = {}
  def update(entity: OMSDArticleEntity) = {}

  // /**
  //   * This method will  save/update the articles  and  under laying stores(s) 
  //   * add the record into zb_t_export_steuerung_xd table 
  //   */
  //  def doExp(artEnt: OMSDArticleEntity, filter: Option[OMFilterEntity], con: Connection): Int = {
  //    var result = 0
  //    try {
  //      
  //      result = doSaveFreshDist(artEnt, filter, con)
  //      result = doUpdFreshDist(artEnt, filter, con)
  //      result = doSetEPR4Export(artEnt, filter, con)
  //      result = doIns2Steuerung(filter, con)
  //      
  //      log.debug(" articles  operation successfully done .. for artNr[ " + artEnt.art + "]")
  //    } catch {
  //      case sqlE: SQLException => {
  //        log.error(" OMSDGlue() => doExp() SQL operation is failed:" ,sqlE)
  //        result = -1
  //        throw sqlE
  //      }
  //      case e: Throwable => {
  //        log.error("OMSDGlue() =>  doExp() operation is failed:" ,e)
  //        result = -1
  //        throw e
  //      }
  //    } finally {
  //      /* do finally operations */
  //    } //end of try
  //    result
  //  } // end of  doExp	  

  /**
   * This method will  update ordQty of an article for the store  .
   * record will be update in  zb_bkz_verteilung table
   */
  def doUpdFreshDist(artEnt: OMSDArticleEntity, filter: Option[OMFilterEntity], isExpReq: Boolean = false, con: Connection): Int = {
    var result = 0
    var pstmt: PreparedStatement = null
    try {

      pstmt = con.prepareStatement(updQry4Dist)
      val updList = artEnt.stores.filter(ele => ele.getChangeType == StateChangeType.UPDATE && ele.tid > 0l)
      updList.isEmpty match {
        case true => log.debug("")
        case false => {
          log.debug(" doUpdFreshDist()=>  updQry4Dist: " + updQry4Dist)
          updList.foreach(stEle => {
            /* Updating the order qty and price */
            pstmt.setFloat(1, stEle.distQty1) // akt_menge_1
            pstmt.setFloat(2, stEle.distQty2) // akt_menge_2
            pstmt.setFloat(3, stEle.distQty3) // akt_menge_3
            pstmt.setFloat(4, stEle.distQty4) // akt_menge_4

            isExpReq match {
              case true => {
                pstmt.setString(5, STATUS_EPR) // status_export_mdls
                pstmt.setString(6, STATUS_EPR) // status_export_store

              }
              case _ => { // default status are in "NEW"
                pstmt.setString(5, STATUS_NEW) // status_export_mdls
                pstmt.setString(6, STATUS_NEW) // status_export_store

              }
            }

            /* To set the auditing fields */
            pstmt.setString(7, filter.get.loggedInUserID)
            pstmt.setTimestamp(8, DateUtil.utilDateToSqlTimestamp(new Date()))

            /*where clause*/
            pstmt.setLong(9, stEle.tid) // tid
            pstmt.setLong(10, stEle.tid_lief) // tid_lief
            pstmt.setInt(11, artEnt.projArtId) // projektartikel_xd_id
            pstmt.setString(12, STATUS_NEW) // status_export_mdls
            pstmt.setString(13, STATUS_NEW) // status_export_store

            pstmt.addBatch()

          }) // end of article loop
          pstmt.executeBatch()
          log.debug(" OMSDCUDGlue() =>   doUpdFreshDist() article add/update  successfully done .. for artNr[ " + artEnt.art + "]")

          /*set back the difference  qty in zb_lief_bestellung.verteilte_menge column*/
          var updQty = 0f
          var totalOrgQty = 0f
          /*get the  updated new qty  */
          updList.foreach(stEle => {
            updQty += (stEle.distQty1 + stEle.distQty2 + stEle.distQty3 + stEle.distQty4)
            totalOrgQty += stEle.orgDistQty
          }) // end of stEle loop          

          /*find the difference stock  from original assigned qty and updated assigned qty*/
          val stockDiff = updQty - totalOrgQty
          /*set back the deleted qty in zb_lief_bestellung.verteilte_menge column*/
          setBackStock(stockDiff, artEnt.tid, artEnt.projArtId, filter, con)

        } // end of case false
      } // end of match      
      /*call save method to insert save request if any */
      doSaveFreshDist(artEnt, filter, isExpReq, true, false, con)
    } catch {
      case sqlE: SQLException => {
        log.error("OMSDCUDGlue() =>   doUpdFreshDist() SQL operation is failed:" ,sqlE)
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("OMSDCUDGlue() =>  doUpdFreshDist() operation is failed:" ,e)
        result = -1
        throw e
      }
    } finally {
      /* do finally operations */
      if (pstmt != null) pstmt.close()

    } //end of try
    result
  } // end of  doUpdFreshDist

  /**
   * This method will insert distirution record into zb_bestellung and zb_bkz_verteilung tables with status 'PRED'
   */
  def doSaveFreshDist(artEnt: OMSDArticleEntity, filter: Option[OMFilterEntity], isExpReq: Boolean = false, isFromUpd: Boolean = false, isFromExpQtyUpd: Boolean = false, con: Connection): Int = {
    var result = 0
    var pstmtHead: PreparedStatement = null
    var pstmtChild: PreparedStatement = null

    try {
      /*insert into header table zb_bestellung*/
      pstmtHead = con.prepareStatement(query4DistHeaderTab)

      /*insert into child  table zb_bkz_verteilung*/
      pstmtChild = con.prepareStatement(query4DistChildTab)

      val addList = {
        isFromUpd match {
          case true => artEnt.stores.filter(stEnty => (stEnty.distQty > 0 && stEnty.getChangeType == StateChangeType.ADD))
          case _ => artEnt.stores.filter(stEnty => (stEnty.distQty > 0 && stEnty.tid < 0))
        }
      }
      var isExcuteHeadIns = false
      addList.isEmpty match {
        case true => log.debug("")
        case false => {
          log.debug(" query4DistHeaderTab=> " + query4DistHeaderTab)
          log.debug(" ================================== ")
          log.debug(" query4DistChildTab=> " + query4DistChildTab)

          addList.foreach(stEle => {

            val projVLID = getProjectVlXdId(artEnt.projId, con)

            /*get the existing TID for the store and same distribution delivery day*/
            var tid = getExistingTID(stEle.hier_lfd, projVLID, filter.get.dcNo.toInt, DateUtil.toSqlDate(artEnt.distDelDay), DateUtil.toSqlDate(artEnt.distOrdDay), con)

            /*if record already exists in header table skip the insert in header table */
            if (tid == -1) {

              /* Get the TID from the sequence TID_SEQ  */
              tid = getTID(con)
              /*setting required parameter to header table zb_bestellung */
              pstmtHead.setLong(1, tid) //TID
              pstmtHead.setDate(2, DateUtil.toSqlDate(artEnt.distOrdDay)) // distribution Order Day
              pstmtHead.setDate(3, DateUtil.toSqlDate(artEnt.distDelDay)) // distribution delivery Day
              pstmtHead.setInt(4, filter.get.dcNo.toInt) //LAGER_LIEF_NR
              pstmtHead.setLong(5, artEnt.projId) //PROJEKT_XD_ID
              pstmtHead.setInt(6, projVLID) //projekt_vl_xd_id
              pstmtHead.setInt(7, stEle.hier_lfd) // HIER_LFD    (store id)  
              pstmtHead.setInt(8, RootApp.vl_HierLfd) // HIER_LFD   
              /* To set the maintenance fields */
              pstmtHead.setString(9, filter.get.loggedInUserID)
              pstmtHead.setTimestamp(10, DateUtil.utilDateToSqlTimestamp(new Date()))
              pstmtHead.setString(11, filter.get.loggedInUserID)
              pstmtHead.setTimestamp(12, DateUtil.utilDateToSqlTimestamp(new Date()))
              pstmtHead.setObject(13, null) // LIEFER_DAT_LETZT
              pstmtHead.setInt(14, filter.get.puarId) // Puar id

              pstmtHead.addBatch()
              isExcuteHeadIns = true
            }

            /*setting required parameter to child table zb_bkz_verteilung */
            pstmtChild.setLong(1, tid) // TID
            pstmtChild.setLong(2, artEnt.tid) // TID_LIEF
            pstmtChild.setInt(3, artEnt.art) // ART_NR
            pstmtChild.setInt(4, artEnt.variant) // VAR
            pstmtChild.setInt(5, artEnt.gebi) // GEBI_NR
            pstmtChild.setInt(6, artEnt.subSysNo) // SUBSYS_ART_NR

            pstmtChild.setFloat(7, stEle.distQty1) // AKT_MENGE_1
            pstmtChild.setFloat(8, stEle.distQty2) // AKT_MENGE_2
            pstmtChild.setFloat(9, stEle.distQty3) // AKT_MENGE_3
            pstmtChild.setFloat(10, stEle.distQty4) // AKT_MENGE_4

            /*
              As the export db package is generating the sales order number when Schedule job invoked.
            var soNr= 0l
            /*get the existing sales order number for the store (store hier_lfd ) and for the same delday*/
            soNr= getExistingSONr(stEle.hier_lfd,  DateUtil.toSqlDate(artEnt.distDelDay), con)
            /*if sales order number not existe for teh store and delivery day then generate new sales order number.*/
            if (soNr == 0l) {
              soNr= getSalesOrdNo(stEle.hier_lfd,filter,con)
            }
             */
            var soNr: Long = 0l
            filter.get.isNewDist match {
              /*get the existing sales order number for the store (store hier_lfd ) and for the same delday*/
              case false => soNr = getExistingSoNr(stEle.hier_lfd, projVLID, filter.get.dcNo.toInt, DateUtil.toSqlDate(artEnt.distDelDay), DateUtil.toSqlDate(artEnt.distOrdDay), con)
              case _ => /*nothing to dod */

            }
            pstmtChild.setLong(11, soNr) // MARKT_BESTELL_NR_1
            pstmtChild.setLong(12, 0) // MARKT_BESTELL_NR_2
            pstmtChild.setLong(13, 0) // MARKT_BESTELL_NR_3
            pstmtChild.setLong(14, 0) // MARKT_BESTELL_NR_4

            pstmtChild.setFloat(15, artEnt.moq) // MIAB_MENGE
            pstmtChild.setInt(16, if (artEnt.ordFactor) 1 else 0) // VIELFACH_KZ
            /*in export mode , if an article is distributed to store  then status would be "UPD" */
            if (isFromExpQtyUpd) pstmtChild.setString(17, STATUS_UPD) // STATUS
            else pstmtChild.setObject(17, null) // STATUS

            /*setting the export_nummer to make separate group based on the article(s) */
            var expNr = getExpNr(artEnt, filter, isFromExpQtyUpd, con)
            pstmtChild.setInt(18, expNr)

            isExpReq match {
              case true => {
                /*in case article is fresh distribution and doing directly export ie inserting into zb_t_export_steuerung_xd for asynchronus export  */
                pstmtChild.setString(19, STATUS_EPR) // STATUS_EXPORT_STORE
                pstmtChild.setString(20, STATUS_EPR) // STATUS_EXPORT_MDLS
              }
              case _ => {
                if (isFromExpQtyUpd) {
                  /*in case article is exported and distributing to  new store, then new store  has the same status of article  */
                  pstmtChild.setString(19, STATUS_EXP) // STATUS_EXPORT_STORE
                  pstmtChild.setString(20, artEnt.distOrdStatus) // STATUS_EXPORT_MDLS

                } else {
                  /*in case article is fresh distributing to  store(s) */
                  pstmtChild.setString(19, STATUS_NEW) // STATUS_EXPORT_STORE
                  pstmtChild.setString(20, STATUS_NEW) // STATUS_EXPORT_MDLS
                }
              }
            }

            /* To set the maintenance fields */
            pstmtChild.setString(21, filter.get.loggedInUserID) //ERST_PERS_NR
            pstmtChild.setTimestamp(22, DateUtil.utilDateToSqlTimestamp(new Date())) //ERST_DAT
            pstmtChild.setString(23, filter.get.loggedInUserID) //AEND_PERS_NR
            pstmtChild.setTimestamp(24, DateUtil.utilDateToSqlTimestamp(new Date())) //LETZ_AEND_DAT

            pstmtChild.setInt(25, artEnt.projArtId) // PROJEKTARTIKEL_XD_ID
            /*** UFM-1177 ***/
            var skuValue=get_sku_pred(con,artEnt.art,artEnt.variant,artEnt.gebi,stEle.hier_lfd,DateUtil.getCurrentDate())
            pstmtChild.setInt(26, skuValue) //vk_sku_gebi_nr
            pstmtChild.addBatch()
          }) // end of article loop
          if (isExcuteHeadIns) pstmtHead.executeBatch()
          pstmtChild.executeBatch()

          log.debug(" OMSDCUDGlue() => article Add  successfully done .. for artNr[ " + artEnt.art + "]")

          /*set back the difference  qty in zb_lief_bestellung.verteilte_menge column*/
          var updQty = 0f

          /*get the  updated new qty  */
          addList.foreach(stEle => {
            updQty += (stEle.distQty1 + stEle.distQty2 + stEle.distQty3 + stEle.distQty4)
          }) // end of stEle loop          

          /*find the distribution fro the stores and update in stock table */
          val stockDiff = updQty
          /*set back the deleted qty in zb_lief_bestellung.verteilte_menge column*/
          setBackStock(stockDiff, artEnt.tid, artEnt.projArtId, filter, con)
        } // end of case false
      } // end of match      

    } catch {
      case sqlE: SQLException => {
        log.error("OMSDCUDGlue() => doSave() SQL operation is failed:" ,sqlE)
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("OMSDCUDGlue() =>  doSave() operation is failed:" ,e)
        result = -1
        throw e
      }
    } finally {
      /* do finally operations */
      if (pstmtHead != null) pstmtHead.close()
      if (pstmtChild != null) pstmtChild.close()

    } //end of try
    result
  } // end of  doSaveNewDist

  /**
   * This method will insert  record into zb_t_export_steuerung_xd table with exp_type values 10 and 11
   */
  def doIns2Steuerung(filter: Option[OMFilterEntity], con: Connection): Int = {
    var result = 0
    var pstmt: PreparedStatement = null
    val expTypeMDLS = 10
    val expTypeStore = 11
    try {

      pstmt = con.prepareStatement(qry2In2Steuerung)
      log.debug(" doIns2Steuerung()=> qry2In2Steuerung : " + qry2In2Steuerung)

      //      if (!isRecExistInSteuerung(filter, expTypeMDLS, con)) {
      //        pstmt.setInt(1, expTypeMDLS) //EXP_TYP 10 for MDLS
      //        pstmt.setDate(2, DateUtil.getCurrentDate()) //BESTELL_DAT
      //        pstmt.setDate(3, DateUtil.toSqlDate(filter.get.delDayFrom)) // LIEFER_DAT
      //        pstmt.setInt(4, RootApp.vl_HierLfd) //VL_HIER_LFD
      //        /* To set the maintenance fields */
      //        pstmt.setString(5, filter.get.loggedInUserID) //ERST_PERS_NR
      //        pstmt.setTimestamp(6, DateUtil.utilDateToSqlTimestamp(new Date())) //ERST_DAT
      //        pstmt.setString(7, filter.get.loggedInUserID) //AEND_PERS_NR
      //        pstmt.setTimestamp(8, DateUtil.utilDateToSqlTimestamp(new Date())) //LETZ_AEND_DAT				
      //
      //        pstmt.setInt(9, filter.get.puar) // EKSG
      //        pstmt.setInt(10, filter.get.dcNo.toInt) // LAGER_LIEF_NR
      //
      //        pstmt.execute()
      //      }

      val result = doExport(con)
      if (result == null) {
        log.debug(" OMSDCUDGlue() => PRED Orders Exported successfully ")
      }

      if (!isRecExistInSteuerung(filter, expTypeStore, con)) {
        pstmt.setInt(1, expTypeStore) //EXP_TYP 11 for STORE
        pstmt.setDate(2, DateUtil.getCurrentDate()) //BESTELL_DAT
        pstmt.setDate(3, DateUtil.toSqlDate(filter.get.delDayFrom)) // LIEFER_DAT
        pstmt.setInt(4, RootApp.vl_HierLfd) //VL_HIER_LFD
        /* To set the maintenance fields */
        pstmt.setString(5, filter.get.loggedInUserID) //ERST_PERS_NR
        pstmt.setTimestamp(6, DateUtil.utilDateToSqlTimestamp(new Date())) //ERST_DAT
        pstmt.setString(7, filter.get.loggedInUserID) //AEND_PERS_NR
        pstmt.setTimestamp(8, DateUtil.utilDateToSqlTimestamp(new Date())) //LETZ_AEND_DAT				

        pstmt.setInt(9, filter.get.puar) // EKSG
        pstmt.setInt(10, filter.get.dcNo.toInt) // LAGER_LIEF_NR

        pstmt.execute()

      }
      log.debug(" OMSDCUDGlue() => record added into zb_t_export_steuerung_xd   successfully done ")

    } catch {
      case sqlE: SQLException => {
        log.error("OMSDCUDGlue() => doIns2Steuerung() SQL operation is failed:" ,sqlE)
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("OMSDCUDGlue() =>  doIns2Steuerung() operation is failed:" ,e)
        result = -1
        throw e
      }
    } finally {
      /* do finally operations */
      if (pstmt != null) pstmt.close()
    } //end of try
    result
  } // end of  doIns2Steuerung  

  /**
   * This method will  update zb_bkz_verteilung.status_export_mdls,zb_bkz_verteilung.status_export_store to EPR for teh export trigger
   */
  def doSetEPR4Export(artEnt: OMSDArticleEntity, filter: Option[OMFilterEntity], con: Connection): Int = {
    var result = 0
    var pstmt: PreparedStatement = null
    try {

      pstmt = con.prepareStatement(qry2UpdEPR)
      val updList = artEnt.stores.filter(ele => ele.tid > 0l)
      updList.isEmpty match {
        case true => log.debug("")
        case false => {
          log.debug(" doSetEPR4Export() => qry2UpdEPR : " + qry2UpdEPR)

          updList.foreach(stEle => {
            /* To set the auditing fields */
            pstmt.setString(1, filter.get.loggedInUserID)
            pstmt.setTimestamp(2, DateUtil.utilDateToSqlTimestamp(new Date()))

            /*where clause*/
            pstmt.setLong(3, stEle.tid) // tid
            pstmt.setLong(4, stEle.tid_lief) // tid_lief
            pstmt.setInt(5, artEnt.projArtId) // projektartikel_xd_id
            pstmt.addBatch()
          }) // end of article loop

          pstmt.executeBatch()
          log.debug(" OMSDCUDGlue() =>   doSetEPR4Export() article update  successfully done .. for artNr[ " + artEnt.art + "]")
        } // end of case false
      } // end of match      

    } catch {
      case sqlE: SQLException => {
        log.error("OMSDCUDGlue() =>   doSetEPR4Export() SQL operation is failed:" ,sqlE)
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("OMSDCUDGlue() =>  doSetEPR4Export() operation is failed:" ,e)
        result = -1
        throw e
      }
    } finally {
      /* do finally operations */
      if (pstmt != null) pstmt.close()

    } //end of try
    result
  } // end of  doSetEPR4Export    

  /**
   * This method will  update ordQty of an article for the store  . record will be update in  zb_bkz_verteilung table
   * And also set back the quantity difference in  zb_lief_bestellung.verteilte_menge column.
   */
  def doQtyUpd(artEnt: OMSDArticleEntity, filter: Option[OMFilterEntity], con: Connection): Int = {
    var result = 0
    var pstmt: PreparedStatement = null
    val isExpQtyUpd = true
    try {
      pstmt = con.prepareStatement(qry4QtyUpd)
      val updList = artEnt.stores.filter(ele => ele.getChangeType == StateChangeType.UPDATE)
      updList.isEmpty match {
        case true => log.debug("")
        case false => {
          log.debug("doQtyUpd()=>  qry4QtyUpd: " + qry4QtyUpd)
          updList.foreach(stEle => {
            log.debug(" artEnt.distOrdStatus:" + artEnt.distOrdStatus)
            log.debug(" stEle.salesOrdNo:" + stEle.salesOrdNo)
            /* Updating status */
            if (artEnt.isAddedArticle) pstmt.setString(1, STATUS_ADD) // status
            else pstmt.setString(1, STATUS_UPD) // akt_menge_1
            /* Updating the order qty and price */
            pstmt.setFloat(2, stEle.distQty1) // akt_menge_1
            pstmt.setFloat(3, stEle.distQty2) // akt_menge_2
            pstmt.setFloat(4, stEle.distQty3) // akt_menge_3
            pstmt.setFloat(5, stEle.distQty4) // akt_menge_4
            pstmt.setFloat(6, stEle.orgDistQty) // letzte_ges_menge

            /* To set the auditing fields */
            pstmt.setString(7, filter.get.loggedInUserID)
            pstmt.setTimestamp(8, DateUtil.utilDateToSqlTimestamp(new Date()))

            /*where clauss*/
            pstmt.setLong(9, stEle.tid) // tid
            pstmt.setLong(10, stEle.tid_lief) // tid_lief
            pstmt.setInt(11, artEnt.projArtId) // projektartikel_xd_id
            pstmt.setLong(12, artEnt.expNr) // markt_bestell_nr_1

            stEle.salesOrdNo match {
              case x if (x > 0l) => pstmt.setLong(13, stEle.salesOrdNo)
              case _ => pstmt.setLong(13, 0l)
            }
            pstmt.addBatch()

          }) // end of store  loop
          pstmt.executeBatch()
          log.debug(" OMSDCUDGlue() => doQtyUpd() article update  successfully done .. for artNr[ " + artEnt.art + "]")

          /*set back the difference  qty in zb_lief_bestellung.verteilte_menge column*/
          var updQty = 0f
          var totalOrgQty = 0f
          /*get the  updated new qty  */
          updList.foreach(stEle => {
            updQty += (stEle.distQty1 + stEle.distQty2 + stEle.distQty3 + stEle.distQty4)
            totalOrgQty += stEle.orgDistQty
          }) // end of stEle loop          

          /*find the difference stock  from original assigned qty and updated assigned qty*/
          val stockDiff = updQty - totalOrgQty
          /*set back the deleted qty in zb_lief_bestellung.verteilte_menge column*/
          setBackStock(stockDiff, artEnt.tid, artEnt.projArtId, filter, con)

        } // end of case false
      } // end of match      

      /*call save method to insert save request if any */
      if (artEnt.isAddedArticle) doAddArt(artEnt, filter, false, con)
      else doSaveFreshDist(artEnt, filter, false, true, isExpQtyUpd, con)

    } catch {
      case sqlE: SQLException => {
        log.error("OMSDCUDGlue() =>  doQtyUpd() SQL operation is failed:" ,sqlE)
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("OMSDCUDGlue() =>  doQtyUpd() operation is failed:" ,e)
        result = -1
        throw e
      }
    } finally {
      /* do finally operations */
      if (pstmt != null) pstmt.close()

    } //end of try
    result
  } // end of  doQtyUpd  

  /*update the delivery day */
  def doDelDayUpd(artEnt: OMSDArticleEntity, filter: Option[OMFilterEntity], con: Connection): Int = {
    var result = 0
    var isExcHeadIns = false
    var isExcChildIns = false
    var isExcBBSTDist = false
    var isExcPREDDist = false
    var pstmtHead: PreparedStatement = null
    var pstmtChildDist: PreparedStatement = null
    var pstmtUpdDist: PreparedStatement = null
    var pstmtBBSTUpd: PreparedStatement = null
    try {
      artEnt.distBestellTyp match {
        /* in case of BBST distribution set the distribution to zero and set the status to UPD and communicate to MDLS*/
        case RootAppConstants.BBST_TYP => {
          isExcBBSTDist = true
          pstmtBBSTUpd = con.prepareStatement(qry2UpdBSTDist2Zero)
          log.debug("doDelDayUpd()=>  qry2UpdBSTDist2Zero: " + qry2UpdBSTDist2Zero)

          pstmtBBSTUpd.setString(1, filter.get.loggedInUserID)
          pstmtBBSTUpd.setTimestamp(2, DateUtil.utilDateToSqlTimestamp(new Date()))
          pstmtBBSTUpd.setLong(3, artEnt.tid) // existing TID
          pstmtBBSTUpd.setLong(4, artEnt.projArtId) // project article ID 
          pstmtBBSTUpd.setString(5, artEnt.distBestellTyp) // distribution type BBST
          pstmtBBSTUpd.addBatch()

        }
        /* case => For postponement of delivery day 
         * in case of STAS/PRED distribution set the status column to DAT_UPD and communicate to MDLS
         * */
        case _ => {
          isExcPREDDist = true
          /*insert into header table zb_bestellung*/
          pstmtHead = con.prepareStatement(qry4PredAndSTASHeaderTab)
          pstmtUpdDist = con.prepareStatement(qry2UpdDistWithDelDay)
          pstmtChildDist = con.prepareStatement(qry4XDDistIns)
          log.debug("doDelDayUpd()=>  query4DistHeaderTab: " + query4DistHeaderTab)
          log.debug("doDelDayUpd()=>  qry4XDDistIns: " + qry4XDDistIns)
          log.debug("doDelDayUpd()=>  qry2UpdDistWithDelDay: " + qry2UpdDistWithDelDay)

          val projVLID = getProjectVlXdId(artEnt.projId, con)
          
          artEnt.stores.foreach(stEle => {
            /*get the existing TID for the store and same distribution delivery day*/
            var tid = getExistingTID(stEle.hier_lfd, projVLID, filter.get.dcNo.toInt, DateUtil.toSqlDate(artEnt.distDelDay), DateUtil.toSqlDate(artEnt.distOrdDay), con, artEnt.distBestellTyp)
            /*if record already exists in header table skip the insert in header table */
            if (tid == -1) {
              /* Get the TID from the sequence TID_SEQ  */
              tid = getTID(con)

              /*setting required parameter to header table zb_bestellung */
              pstmtHead.setLong(1, tid) //TID
               pstmtHead.setString(2, artEnt.distBestellTyp)
              pstmtHead.setDate(3, DateUtil.toSqlDate(DateUtil.getDate(""))) // distribution order Day .In addArticle case always it is current bussiness day  

              pstmtHead.setDate(4, DateUtil.toSqlDate(artEnt.distDelDay)) // distribution Day
              pstmtHead.setInt(5, filter.get.dcNo.toInt) //LAGER_LIEF_NR
              pstmtHead.setLong(6, artEnt.projId) //PROJEKT_XD_ID
              pstmtHead.setInt(7, projVLID) //projekt_vl_xd_id
              pstmtHead.setInt(8, stEle.hier_lfd) // HIER_LFD    (store id)  
              pstmtHead.setInt(9, RootApp.vl_HierLfd) // HIER_LFD    (store id)  
              /* To set the maintenance fields */
              pstmtHead.setString(10, filter.get.loggedInUserID)
              pstmtHead.setTimestamp(11, DateUtil.utilDateToSqlTimestamp(new Date()))
              pstmtHead.setString(12, filter.get.loggedInUserID)
              pstmtHead.setTimestamp(13, DateUtil.utilDateToSqlTimestamp(new Date()))

              pstmtHead.setDate(14, DateUtil.toSqlDate(artEnt.oldDistDelDay)) // old distribution Day ( LIEFER_DAT_LETZT )
              pstmtHead.setInt(15, filter.get.puarId) // Puar id
              pstmtHead.addBatch()
              isExcHeadIns = true
            }
            /** update the distribution status with UPD in zb_bkz_verteilung for each store distribution record */
            pstmtUpdDist.setString(1, filter.get.loggedInUserID)
            pstmtUpdDist.setTimestamp(2, DateUtil.utilDateToSqlTimestamp(new Date()))
            pstmtUpdDist.setLong(3, stEle.tid) // existing TID
            pstmtUpdDist.setLong(4, stEle.tid_lief) // existing order reference 
            pstmtUpdDist.setLong(5, artEnt.projArtId) // project article ID 
            pstmtUpdDist.addBatch()

            /** insert the new distribution in zb_bkz_verteilung with Dat_upd status for each store distribution record */

            pstmtChildDist.setLong(1, tid) //TID
            pstmtChildDist.setLong(2, stEle.tid_lief) //TID_LIEF

            pstmtChildDist.setLong(3, 0) // MARKT_BESTELL_POS_1
            pstmtChildDist.setLong(4, 0) // MARKT_BESTELL_POS_2
            pstmtChildDist.setLong(5, 0) // MARKT_BESTELL_POS_3
            pstmtChildDist.setLong(6, 0) // MARKT_BESTELL_POS_4

            pstmtChildDist.setLong(7, 0) // MARKT_BESTELL_NR_1
            pstmtChildDist.setLong(8, 0) // MARKT_BESTELL_NR_2
            pstmtChildDist.setLong(9, 0) // MARKT_BESTELL_NR_3
            pstmtChildDist.setLong(10, 0) // MARKT_BESTELL_NR_4

            pstmtChildDist.setString(11, RootAppConstants.STATUS_DAT_UPD) // STATUS
            pstmtChildDist.setString(12, STATUS_EXP) // STATUS_EXPORT_STORE
            pstmtChildDist.setString(13, STATUS_EXP) // STATUS_EXPORT_MDLS

            pstmtChildDist.setString(14, filter.get.loggedInUserID)
            pstmtChildDist.setTimestamp(15, DateUtil.utilDateToSqlTimestamp(new Date()))
            pstmtChildDist.setString(16, filter.get.loggedInUserID)
            pstmtChildDist.setTimestamp(17, DateUtil.utilDateToSqlTimestamp(new Date()))

            /* where clause parameter setting */
            pstmtChildDist.setLong(18, stEle.tid) //TID
            pstmtChildDist.setLong(19, stEle.tid_lief) //TID_LIEF
            pstmtChildDist.setInt(20, artEnt.projArtId) //Project art id
            pstmtChildDist.addBatch()

            isExcChildIns = true

          }) // end of store loop 
        } // end of STAS/PRED type implementation

      } // end of match 
      /*excution block */
      if (isExcHeadIns) pstmtHead.executeBatch()
      if (isExcBBSTDist) pstmtBBSTUpd.executeBatch()
      if (isExcChildIns) pstmtChildDist.executeBatch()
      if (isExcPREDDist) pstmtUpdDist.executeBatch()

    } catch {
      case sqlE: SQLException => {
        log.error("OMSDCUDGlue() =>  doDelDayUpd() SQL operation is failed:" ,sqlE)
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("OMSDCUDGlue() =>  doDelDayUpd() operation is failed:" ,e)
        result = -1
        throw e
      }
    } finally {
      /* do finally operations */
      if (pstmtHead != null) pstmtHead.close()
      if (pstmtUpdDist != null) pstmtUpdDist.close()
      if (pstmtBBSTUpd != null) pstmtBBSTUpd.close()
      if (pstmtChildDist != null) pstmtChildDist.close()
    } //end of try
    result
  } // end of  doDelDayUpd  

  /**
   * This method will  delte  an article from the all sales orders
   * record will be update in  zb_bkz_verteilung table.
   */
  def doDelete(artEnt: OMSDArticleEntity, filter: Option[OMFilterEntity], con: Connection): Int = {
    var result = 0
    var pstmt: PreparedStatement = null
    try {

      val delLi = artEnt.stores.filter(_.tid > 0l)
      delLi.isEmpty match {
        case true => log.debug("")
        case false => {
          pstmt = con.prepareStatement(qry4DelDistArt)
          log.debug(" OMSDCUDGlue() => doDelete()  qry4DelDistArt: " + qry4DelDistArt)
          var delTotalQty = 0f

          /*preparing the tid for joining in the main query */
          delLi.foreach(stEle => {
            delTotalQty += stEle.orgDistQty
            /*in "new" mode, if an article is deleted then letzte_ges_menge = 0 else in "exp" mode deleted qty need to be maintaned in letzte_ges_menge column   */
            pstmt.setFloat(1, stEle.orgDistQty) // letzte_ges_menge
            /* To set the auditing fields */
            pstmt.setString(2, filter.get.loggedInUserID)
            pstmt.setTimestamp(3, DateUtil.utilDateToSqlTimestamp(new Date()))
            /*where clauss*/
            pstmt.setLong(4, stEle.tid) // tid 
            pstmt.setLong(5, artEnt.tid) //  which is tid_lief in zb_bkz_verteilung 
            pstmt.setInt(6, artEnt.projArtId) // projektartikel_xd_id
            pstmt.setInt(7, artEnt.expNr) // export_nummer

            pstmt.addBatch()

          }) // end of stEle loop
          /*executing article delete ie updating qty fields to zero*/
          pstmt.executeBatch()
          log.debug(" OMSDCUDGlue() => doDelete() article delete ( UPDATE )  successfully done .. for artNr[ " + artEnt.art + "]")
          /*set back the deleted qty in zb_lief_bestellung.verteilte_menge column*/
          val stockDiff = delTotalQty * -1
          setBackStock(stockDiff, artEnt.tid, artEnt.projArtId, filter, con)

        } // end of case false
      } // end of match      

    } catch {
      case sqlE: SQLException => {
        log.error("OMSDCUDGlue() =>  doDelete() SQL operation is failed:" ,sqlE)
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("OMSDCUDGlue() =>  doDelete() operation is failed:" ,e)
        result = -1
        throw e
      }
    } finally {
      /* do finally operations */
      if (pstmt != null) pstmt.close()

    } //end of try
    result
  } // end of  doDelete  

  /**
   * This method will  delte  an article from the all sales orders
   * record will be update in  zb_bkz_verteilung table.
   */
  def doPysDelete(artEnt: OMSDArticleEntity, filter: Option[OMFilterEntity], con: Connection): Int = {
    var result = 0
    var pstmt: PreparedStatement = null
    try {

      val delLi = artEnt.stores.filter(_.tid > 0l)
      delLi.isEmpty match {
        case true => log.debug("")
        case false => {
          pstmt = con.prepareStatement(qry4PhyDelDistArt)
          log.debug(" OMSDCUDGlue() => doPysDelete()  qry4PhyDelDistArt: " + qry4PhyDelDistArt)
          var delTotalQty = 0f

          /*preparing the tid for joining in the main query */
          delLi.foreach(stEle => {
            delTotalQty += stEle.orgDistQty
            /*where clauss*/
            pstmt.setLong(1, stEle.tid) // tid 
            pstmt.setLong(2, artEnt.tid) //  which is tid_lief in zb_bkz_verteilung 
            pstmt.setInt(3, artEnt.projArtId) // projektartikel_xd_id
            pstmt.setInt(4, artEnt.expNr) // export_nummer

            pstmt.addBatch()

          }) // end of stEle loop
          /*executing article delete ie updating qty fields to zero*/
          pstmt.executeBatch()
          log.debug(" OMSDCUDGlue() => doPysDelete() article delete  successfully done .. for artNr[ " + artEnt.art + "]")
          /*set back the deleted qty in zb_lief_bestellung.verteilte_menge column*/
          val stockDiff = delTotalQty * -1
          setBackStock(stockDiff, artEnt.tid, artEnt.projArtId, filter, con)

        } // end of case false
      } // end of match      

    } catch {
      case sqlE: SQLException => {
        log.error("OMSDCUDGlue() =>  doPysDelete() SQL operation is failed:" ,sqlE)
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("OMSDCUDGlue() =>  doPysDelete() operation is failed:" ,e)
        result = -1
        throw e
      }
    } finally {
      /* do finally operations */
      if (pstmt != null) pstmt.close()

    } //end of try
    result
  } // end of  doPysDelete  

  /*set back the deleted qty in zb_lief_bestellung.verteilte_menge column*/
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
      log.debug(" OMSDCUDGlue() => setBackStock()   successfully done .. for tid[ " + tid + "]")
    } catch {
      case sqlE: SQLException => {
        log.error("OMSDCUDGlue() =>  setBackStock() SQL operation is failed:" ,sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("OMSDCUDGlue() =>  setBackStock() operation is failed:" ,e)
        throw e
      }
    } finally {
      /* do finally operations */
      if (pstmt != null) pstmt.close()
    } //end of try
  } // end of setBackStock

  /**
   * Generate sequence ID  for the table zb_bestellung table from the sequence  TID_SEQ
   */
  def getTID(con: Connection): Long = {
    var seq: Long = -1;
    var pstmt: PreparedStatement = null
    try {
      pstmt = con.prepareStatement(query4TID)
      log.debug(" query4TID =>" + query4TID)
      if (con != null) {
        var rs = pstmt.executeQuery()
        if (rs.next()) seq = rs.getLong("tid")
        if (rs != null) rs.close()
      }
    } catch {
      case sqlE: SQLException => {
        log.error(" OMSDCUDGlue() => getTID() is failed:" ,sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("OMSDCUDGlue() => getTID() is failed:" ,e)
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close()
    } //end of try
    seq
  } //end of getTID 

  /* To get the sales line id by giving project ID */
  def getProjectVlXdId(projXdId: Long, con: Connection): Int = {
    var result: Int = -1
    var pstmt: PreparedStatement = null
    try {
      pstmt = con.prepareStatement(sqlToFetchProjVlXdId)
      log.debug(" sqlToFetchProjVlXdId=> " + sqlToFetchProjVlXdId)
      pstmt.setLong(1, projXdId)
      val rs = pstmt.executeQuery()
      while (rs.next()) {
        result = rs.getInt("PROJEKT_VL_XD_ID")
      } //end of while			
      if (rs != null) rs.close()
    } catch {
      case sqlE: SQLException => {
        log.error(" OMSDCUDGlue() => getProjectVlXdId () Getting the project vl xd id failed for ga given proj xd id:" ,sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error(" OMSDCUDGlue() => getProjectVlXdId () Getting the project vl xd id failed for ga given proj xd id:" ,e)
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close()
    } //end of try
    result
  } //end of getProjectVlXdId  

  /* get the existing tid for the existing distribution store */
  def getExistingTID(stHierLfd: Int, projVLID: Int, dcNo: Int, delDay: Date, distDay: Date, con: Connection, distTyp: String = RootAppConstants.PRED_TYP): Long = {
    var result: Long = -1
    var pstmt: PreparedStatement = null
    try {
      log.debug(" sqlToFetchExistingTID=> " + sqlToFetchExistingTID)
      pstmt = con.prepareStatement(sqlToFetchExistingTID)
      pstmt.setDate(1, DateUtil.toSqlDate(distDay)) // distribution order day
      pstmt.setDate(2, DateUtil.toSqlDate(delDay)) // distribution delivery day
      pstmt.setInt(3, dcNo)
      pstmt.setInt(4, stHierLfd)
      pstmt.setInt(5, projVLID)
      pstmt.setString(6, distTyp)

      val rs = pstmt.executeQuery()
      while (rs.next()) {
        result = rs.getLong("tid")
      } //end of while			
      if (rs != null) rs.close()
    } catch {
      case sqlE: SQLException => {
        log.error(" OMSDCUDGlue() => getExistingTID ()  Getting  tid  failed  :" ,sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("OMSDCUDGlue() =>  getExistingTID ()  Getting  tid failed :" ,e)
        throw e
      }
    } finally {

      if (pstmt != null) pstmt.close()
    } //end of try
    result
  } //end of getExistingTID 

  /* check MDLS/STORE record existence in  zb_t_export_steuerung_xd table for the export triggering */
  def isRecExistInSteuerung(filter: Option[OMFilterEntity], expType: Int, con: Connection): Boolean = {
    var blnExists = false
    var pstmt: PreparedStatement = null
    try {
      log.debug(" qry2CheckRecInSteuerung=> " + qry2CheckRecInSteuerung)
      pstmt = con.prepareStatement(qry2CheckRecInSteuerung)
      pstmt.setInt(1, expType)
      pstmt.setInt(2, RootApp.vl_HierLfd)
      pstmt.setInt(3, filter.get.puar)
      pstmt.setInt(4, filter.get.dcNo.toInt)
      pstmt.setDate(5, DateUtil.getCurrentDate())
      pstmt.setDate(6, DateUtil.toSqlDate(filter.get.delDayFrom))
      val rs = pstmt.executeQuery()
      while (rs.next()) {
        val cnt = rs.getLong("cnt")
        blnExists = if (cnt == 0) false else true

      } //end of while			
      if (rs != null) rs.close()
    } catch {
      case sqlE: SQLException => {
        log.error(" OMSDCUDGlue() => isMDLSRecExistInSteuerung ()      failed  :" ,sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("OMSDCUDGlue() =>  isMDLSRecExistInSteuerung ()     failed :" ,e)
        throw e
      }
    } finally {

      if (pstmt != null) pstmt.close()
    } //end of try
    blnExists
  } //end of isMDLSRecExistInSteuerung   

  /**
   * This method will add the new article for the same sales order number
   */
  def doAddArt(artEnt: OMSDArticleEntity, filter: Option[OMFilterEntity], isExpReq: Boolean = false, con: Connection): Int = {
    var result = 0
    var pstmtHead: PreparedStatement = null
    var pstmtChild: PreparedStatement = null
    var pstmt: PreparedStatement = null
    try {

      /*insert into header table zb_bestellung*/
      pstmtHead = con.prepareStatement(query4DistHeaderTab)
      /*insert into child  table zb_bkz_verteilung*/
      pstmtChild = con.prepareStatement(query4DistChildTab)

      val addArtLi = artEnt.stores.filter(ele => ele.getChangeType == StateChangeType.ADD && ele.distQty > 0)

      var isExcuteHeadIns = false
      addArtLi.isEmpty match {
        case true => log.debug("")
        case false => {
          log.debug(" query4DistHeaderTab=> " + query4DistHeaderTab)
          log.debug(" ================================== ")
          log.debug(" query4DistChildTab=> " + query4DistChildTab)

          addArtLi.foreach(stEle => {

            val projVLID = getProjectVlXdId(artEnt.projId, con)

            /*get the existing TID for the store and same distribution delivery day*/
            val distDelDay = if (filter.get.delDayFrom != null) filter.get.delDayFrom
            else filter.get.delDayUntil

            var tid = getExistingTID(stEle.hier_lfd, projVLID, filter.get.dcNo.toInt, DateUtil.toSqlDate(distDelDay), DateUtil.toSqlDate(DateUtil.getDate("")), con)

            /*get the existing sales order number for the store (store hier_lfd ) and for the same delday*/
            var soNr = getExistingSoNr(stEle.hier_lfd, projVLID, filter.get.dcNo.toInt, DateUtil.toSqlDate(artEnt.distDelDay), DateUtil.toSqlDate(artEnt.distOrdDay), con)

            /*if record already exists in header table skip the insert in header table */
            if (tid == -1) {
              /* Get the TID from the sequence TID_SEQ  */
              tid = getTID(con)

              /*setting required parameter to header table zb_bestellung */
              pstmtHead.setLong(1, tid) //TID
              pstmtHead.setDate(2, DateUtil.toSqlDate(DateUtil.getDate(""))) // distribution order Day .In addArticle case always it is current bussiness day 

              pstmtHead.setDate(3, DateUtil.toSqlDate(distDelDay)) // distribution Day
              pstmtHead.setInt(4, filter.get.dcNo.toInt) //LAGER_LIEF_NR
              pstmtHead.setLong(5, artEnt.projId) //PROJEKT_XD_ID
              pstmtHead.setInt(6, projVLID) //projekt_vl_xd_id
              pstmtHead.setInt(7, stEle.hier_lfd) // HIER_LFD    (store id) 
              pstmtHead.setInt(8, RootApp.vl_HierLfd)
              /* To set the maintenance fields */
              pstmtHead.setString(9, filter.get.loggedInUserID)
              pstmtHead.setTimestamp(10, DateUtil.utilDateToSqlTimestamp(new Date()))
              pstmtHead.setString(11, filter.get.loggedInUserID)
              pstmtHead.setTimestamp(12, DateUtil.utilDateToSqlTimestamp(new Date()))
              pstmtHead.setObject(13, null) // LIEFER_DAT_LETZT
              pstmtHead.setInt(14, filter.get.puarId) // Puar id
              pstmtHead.addBatch()
              isExcuteHeadIns = true
            }
            /*setting required parameter to child table zb_bkz_verteilung */
            pstmtChild.setLong(1, tid) // TID
            pstmtChild.setLong(2, artEnt.tid) // TID_LIEF
            pstmtChild.setInt(3, artEnt.art) // ART_NR
            pstmtChild.setInt(4, artEnt.variant) // VAR
            pstmtChild.setInt(5, artEnt.gebi) // GEBI_NR
            pstmtChild.setInt(6, artEnt.subSysNo) // SUBSYS_ART_NR

            pstmtChild.setFloat(7, stEle.distQty1) // AKT_MENGE_1
            pstmtChild.setFloat(8, stEle.distQty2) // AKT_MENGE_2
            pstmtChild.setFloat(9, stEle.distQty3) // AKT_MENGE_3
            pstmtChild.setFloat(10, stEle.distQty4) // AKT_MENGE_4

            pstmtChild.setLong(11, soNr) // MARKT_BESTELL_NR_1
            pstmtChild.setLong(12, 0) // MARKT_BESTELL_NR_2
            pstmtChild.setLong(13, 0) // MARKT_BESTELL_NR_3
            pstmtChild.setLong(14, 0) // MARKT_BESTELL_NR_4

            pstmtChild.setFloat(15, artEnt.moq) // MIAB_MENGE
            pstmtChild.setInt(16, if (artEnt.ordFactor) 1 else 0) // VIELFACH_KZ
            pstmtChild.setObject(17, STATUS_ADD) // STATUS

            /*in add article case  always status is setting to  "EPR" so setting the export_nummer =1 */
            /*setting the export_nummer to make separate group based on the article(s) */
            //var expNr= getExpNr (artEnt,filter,false,con)
            pstmtChild.setInt(18, 1)
            
            /*set the status to "EPR" */
            pstmtChild.setString(19, STATUS_EXP) // STATUS_EXPORT_STORE
            pstmtChild.setString(20, STATUS_EPR) // STATUS_EXPORT_MDLS

            /* To set the maintenance fields */
            pstmtChild.setString(21, filter.get.loggedInUserID) //ERST_PERS_NR
            pstmtChild.setTimestamp(22, DateUtil.utilDateToSqlTimestamp(new Date())) //ERST_DAT
            pstmtChild.setString(23, filter.get.loggedInUserID) //AEND_PERS_NR
            pstmtChild.setTimestamp(24, DateUtil.utilDateToSqlTimestamp(new Date())) //LETZ_AEND_DAT

            pstmtChild.setInt(25, artEnt.projArtId) // PROJEKTARTIKEL_XD_ID

            pstmtChild.addBatch()
          }) // end of article loop

          if (isExcuteHeadIns) pstmtHead.executeBatch()
          pstmtChild.executeBatch()

          log.debug(" OMSDCUDGlue() => doAddArt()  successfully done .. for artNr[ " + artEnt.art + "]")

          /*set back the difference  qty in zb_lief_bestellung.verteilte_menge column*/
          var updQty = 0f

          /*get the  updated new qty  */
          addArtLi.foreach(stEle => {
            updQty += (stEle.distQty1 + stEle.distQty2 + stEle.distQty3 + stEle.distQty4)
          }) // end of stEle loop          

          /*find the distribution fro the stores and update in stock table */
          val stockDiff = updQty
          /*set back the deleted qty in zb_lief_bestellung.verteilte_menge column*/
          setBackStock(stockDiff, artEnt.tid, artEnt.projArtId, filter, con)
        } // end of case false
      } // end of match     

      log.debug(" OMSDCUDGlue() =>   doAddArt() article add  successfully done .. for artNr[ " + artEnt.art + "]")
    } catch {
      case sqlE: SQLException => {
        log.error("OMSDCUDGlue() => doAddArt() SQL operation is failed:" ,sqlE)
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("OMSDCUDGlue() =>  doAddArt() operation is failed:" ,e)
        result = -1
        throw e
      }
    } finally {
      /* do finally operations */
      if (pstmtHead != null) pstmtHead.close()
      if (pstmtChild != null) pstmtChild.close()
      if (pstmt != null) pstmt.close()
    } //end of try
    result
  } // end of  doAddArt    

  /* get the existing sales order no  for the store and same delday*/
  def getExistingSoNr(stHierLfd: Int, projVLId: Int, dcNo: Int, delDay: Date, distDay: Date, con: Connection): Long = {
    var result: Long = 0l
    var pstmt: PreparedStatement = null
    try {
      log.debug(" qryToFetchExistingSONr=> " + qryToFetchExistingSONr)
      pstmt = con.prepareStatement(qryToFetchExistingSONr)

      pstmt.setDate(1, DateUtil.toSqlDate(delDay))
      pstmt.setDate(2, DateUtil.toSqlDate(distDay))
      pstmt.setInt(3, stHierLfd)
      pstmt.setInt(4, dcNo)
      //pstmt.setInt(5, projVLId)

      val rs = pstmt.executeQuery()
      while (rs.next()) {
        result = rs.getLong("salesOrdNo")
      } //end of while			
      if (rs != null) rs.close()
    } catch {
      case sqlE: SQLException => {
        log.error(" OMSDCUDGlue() => getExistingSoNr () Getting salesOrdNo failed :" ,sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("OMSDCUDGlue() =>  getExistingSoNr ()  Getting salesOrdNo failed :" ,e)
        throw e
      }
    } finally {

      if (pstmt != null) pstmt.close()
    } //end of try
    result
  } //end of getExistingSONr   

  /*setting the export_nummer to make separate group based on the article(s) */
  def getExpNr(artEnt: OMSDArticleEntity, filter: Option[OMFilterEntity], isFromExpQtyUpd: Boolean = false, con: Connection): Int = {
    var result: Int = 0
    var pstmt: PreparedStatement = null
    var rs: ResultSet = null

    try {
      log.debug(" qryToFetchExpNr=> " + qryToFetchExpNr)
      pstmt = con.prepareStatement(qryToFetchExpNr)
      pstmt.setInt(1, artEnt.projArtId)
      pstmt.setLong(2, artEnt.tid)
      pstmt.setDate(3, DateUtil.toSqlDate(filter.get.delDayFrom))
      pstmt.setDate(4, DateUtil.getCurrentDate())

      /*in case after export, qty upd is performing then check  for the status of article group */
      isFromExpQtyUpd match {
        case true =>
          pstmt.setString(5, artEnt.distOrdStatus); pstmt.setString(6, artEnt.distOrdStatus)
        case _ => pstmt.setString(5, STATUS_NEW); pstmt.setString(6, STATUS_NEW)
      }

      rs = pstmt.executeQuery()
      while (rs.next()) {
        result = rs.getInt("expNr")
      } //end of while	

      result match {
        case 0 => { // check for status STATUS_EPR
          pstmt.setString(5, STATUS_EPR)
          pstmt.setString(6, STATUS_EPR)

          rs = pstmt.executeQuery()
          while (rs.next()) {
            result = rs.getInt("expNr")
            if (result != 0) result = result + 1
          } //end of while
          result match {
            case 0 => { // check for status STATUS_EXP
              pstmt.setString(5, STATUS_EXP)
              pstmt.setString(6, STATUS_EXP)

              rs = pstmt.executeQuery()
              while (rs.next()) {
                result = rs.getInt("expNr")
                if (result != 0) result = result + 1
              } //end of while
            } // end of inner case 0

            case _ => {}

          } // end of inner match

        } // end of outer case 0

        case _ => {}

      } // end of outer match 

    } catch {
      case sqlE: SQLException => {
        log.error(" OMSDCUDGlue() => getExpNr () Getting salesOrdNo failed :" ,sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("OMSDCUDGlue() =>  getExpNr ()  Getting salesOrdNo failed :" ,e)
        throw e
      }
    } finally {
      if (rs != null) rs.close()
      if (pstmt != null) pstmt.close()

    } //end of try
//    if (result == 0) 2 else result
    // UFM-343
    artEnt.distBestellTyp match{
      case "STAS" => if (result == 0) 1 else result
      case _ => if (result == 0) 2 else result
    }
  } //end of getExpNr    

  def getSalesOrdNo(stHierLfd: Int, filter: Option[OMFilterEntity], con: Connection): Long = {
    var pstmt: PreparedStatement = null
    var salesOrdNo = 0L
    var stOrdNumQuery = ""
    try {
      stOrdNumQuery = "select " + filter.get.getSalesOrdNoWhereClause + " +  " + salesOrdNoQuery + " from dual "
      log.debug(" stOrdNumQuery:" + stOrdNumQuery)

      pstmt = con.prepareStatement(stOrdNumQuery)

      pstmt.setDate(1, DateUtil.getCurrentDate) //pi_bestell_dat 
      pstmt.setInt(2, RootApp.vl_HierLfd) //pi_hier_lfd_vl
      pstmt.setInt(3, stHierLfd) //pi_hier_lfd_markt	
      pstmt.setInt(4, filter.get.puar) //eksg
      pstmt.setDate(5, DateUtil.toSqlDate(DateUtil.toSqlDate(filter.get.delDayFrom))) //pi_liefer_dat
      pstmt.setInt(6, filter.get.dcNo.toInt) //l_lager_lief_nr

      val rs = pstmt.executeQuery()
      while (rs.next()) {
        salesOrdNo = rs.getLong("salesOrdNo")
      } //end of while			
      if (rs != null) rs.close()

    } catch {
      case e: Exception => {
        log.error(" getSalesOrdNo() failed:" ,e)
        throw e
      }
    } finally {
      /* do finally operations */
      if (pstmt != null) pstmt.close()

    } //end of try 

    salesOrdNo
  } // end of getSalesOrdNo

  /** Responds to the button panel export button action */
  def doExport(con: Connection): String = {
    log.info("Start: PRED Order Export clicked");
    try {
      val result = exportPredOrders(con)
      log.debug("PRED Order doExport() result:" + result)
      result
    } catch {
      case e: Exception => {
        log.debug("  OMSDCUDGlue() => doExport() for PRED Orders export failed " ,e)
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
  
 /*** get the sku_bdle value for pred articles ***/
 def get_sku_pred(con: Connection, art_nr: Int, variant: Int, gebi:Int, hier_lfd: Int, date: Date):Int={ 
      var stmt: CallableStatement = null
      try{
      stmt = con.prepareCall("{? = call ZB450K01.get_sku_vkGebiNr(?,?,?,?, ?)}")
      var rs: ResultSet = null
      stmt.registerOutParameter(1, java.sql.Types.NUMERIC);
      stmt.setInt(2,art_nr); // pi_art_nr     
      stmt.setInt(3,variant ); // pi_var      
      stmt.setInt(4,gebi ); // pi_ek_gebi_nr
      stmt.setInt(5,hier_lfd); // pi_hier_lfd  
      stmt.setDate(6, DateUtil.getCurrentDate()); // pi_dat
      stmt.execute(); 
      var skuValue = stmt.getInt(1); //sku_bdle
      skuValue 
      }
      catch {
      case sqlE: SQLException => {
        throw sqlE
      }
      case e: Exception => {
        throw e
      }
    } finally {
      if (stmt != null) stmt.close()
    } //end of finally
 } // end of get_sku_pred
  ///  ------------SQL QUERIES----------////  
   val qry4PredAndSTASHeaderTab =
     """
						    	insert into ZB_BESTELLUNG(
						          TID,                                                               
						          BESTELL_NR,                                                                      
						          BESTELL_TYP,                                                                     
						          BESTELL_DAT ,                                                                    
						          LIEFER_DAT,                                                                      
						          ERSTE_ZWEITE_LIEF_KZ,                                                            
						          LIEF_NR,                                                                         
						          LAGER_LIEF_NR,                                                                   
						          STATUS ,                                                                         
						          BESTELL_STATUS ,                                                                 
						          BESTELL_ART,                                                                     
						          PROJEKT_XD_ID,                                                                   
						          PROJEKT_VL_XD_ID  ,                                                              
						          HIER_LFD   ,                                                                     
						          HIER_LFD_VL  ,                                                                   
						          ZEITPUNKT_MARKT_IMPORT,                                                          
						          LIEFER_DAT_NAECHST,                                                              
						          LIEF_DAT_NAECHST_MARKT_ABW ,                                                     
						          FAX_STATUS ,                                                                     
						          KOMMENTAR ,                                                                       
						          ERST_PERS_NR ,                                                                   
						          ERST_DAT   ,                                                                     
						          AEND_PERS_NR ,                                                                   
						          LETZ_AEND_DAT,
    							  LIEFER_DAT_LETZT,
    							  EKSG_XD_ID 
						    	) values(
						    	 ?			    --  TID          1
						        ,null 			--  BESTELL_NR                                                           
						        ,?      --'""" + PRED_TYP + """'     --  BESTELL_TYP  2                                                       
						        ,?             --  BESTELL_DAT  3                                                      
						        ,?             --  LIEFER_DAT   4                                                       
						        ,1       	   --  ERSTE_ZWEITE_LIEF_KZ                                               
						        ,null          --  LIEF_NR                                                         
						        ,?             --  LAGER_LIEF_NR    5                                                  
						        ,'""" + STATUS_INITIAL + """'     --  STATUS                                                             
						        ,null          --  BESTELL_STATUS                                                     
						        ,null          --  BESTELL_ART                                                         
						        ,?          --  PROJEKT_XD_ID    6                                               
						        ,?          --  PROJEKT_VL_XD_ID 7                                                       
						        ,?          --  HIER_LFD    (store id) 8                                              
						        ,?          --  HIER_LFD_VL             9                                           
						        ,null       --  ZEITPUNKT_MARKT_IMPORT                                             
						        ,null       --  LIEFER_DAT_NAECHST                                                 
						        ,null       --  LIEF_DAT_NAECHST_MARKT_ABW                                         
						        ,null       --  FAX_STATUS                                                         
						        ,null       --  KOMMENTAR                                                          
						        ,?          --  ERST_PERS_NR  10                                    
						        ,?          --  ERST_DAT      11                                                      
						        ,?          --  AEND_PERS_NR  12                                                       
						        ,?         --  LETZ_AEND_DAT 13
						        ,?         --  LIEFER_DAT_LETZT 14
						        ,?           --  EKSG_XD_ID 15
						        )
						        		""" 

  
  
  /* Query to insert a new PRED record into zb_bestellung. */
 val query4DistHeaderTab = """
						    	insert into ZB_BESTELLUNG(
						          TID,                                                               
						          BESTELL_NR,                                                                      
						          BESTELL_TYP,                                                                     
						          BESTELL_DAT ,                                                                    
						          LIEFER_DAT,                                                                      
						          ERSTE_ZWEITE_LIEF_KZ,                                                            
						          LIEF_NR,                                                                         
						          LAGER_LIEF_NR,                                                                   
						          STATUS ,                                                                         
						          BESTELL_STATUS ,                                                                 
						          BESTELL_ART,                                                                     
						          PROJEKT_XD_ID,                                                                   
						          PROJEKT_VL_XD_ID  ,                                                              
						          HIER_LFD   ,                                                                     
						          HIER_LFD_VL  ,                                                                   
						          ZEITPUNKT_MARKT_IMPORT,                                                          
						          LIEFER_DAT_NAECHST,                                                              
						          LIEF_DAT_NAECHST_MARKT_ABW ,                                                     
						          FAX_STATUS ,                                                                     
						          KOMMENTAR ,                                                                       
						          ERST_PERS_NR ,                                                                   
						          ERST_DAT   ,                                                                     
						          AEND_PERS_NR ,                                                                   
						          LETZ_AEND_DAT,
    							  LIEFER_DAT_LETZT,
    							  EKSG_XD_ID 
						    	) values(
						    	 ?			    --  TID          1
						        ,null 			--  BESTELL_NR   2                                                        
						        ,'""" + PRED_TYP + """'     --  BESTELL_TYP                                                         
						        ,?             --  BESTELL_DAT  3                                                      
						        ,?             --  LIEFER_DAT   4                                                       
						        ,1       	   --  ERSTE_ZWEITE_LIEF_KZ                                               
						        ,null          --  LIEF_NR                                                         
						        ,?             --  LAGER_LIEF_NR    5                                                  
						        ,'""" + STATUS_INITIAL + """'     --  STATUS                                                             
						        ,null          --  BESTELL_STATUS                                                     
						        ,null          --  BESTELL_ART                                                         
						        ,?          --  PROJEKT_XD_ID    6                                                     
						        ,?          --  PROJEKT_VL_XD_ID 7                                                       
						        ,?          --  HIER_LFD    (store id)                                              
						        ,?          --  HIER_LFD_VL                                                        
						        ,null       --  ZEITPUNKT_MARKT_IMPORT                                             
						        ,null       --  LIEFER_DAT_NAECHST                                                 
						        ,null       --  LIEF_DAT_NAECHST_MARKT_ABW                                         
						        ,null       --  FAX_STATUS                                                         
						        ,null       --  KOMMENTAR                                                          
						        ,?          --  ERST_PERS_NR  8                                                        
						        ,?          --  ERST_DAT      9                                                       
						        ,?          --  AEND_PERS_NR  10                                                       
						        ,?         --  LETZ_AEND_DAT 11
						        ,?         --  LIEFER_DAT_LETZT 12
						        ,?           --  EKSG_XD_ID 13 
						        )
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
                                                ,VK_SKU_GEBI_NR                          
												) 
										values (
										        ?            ----TID                            
										       ,?             ----TID_LIEF                       
										       ,?             ----ART_NR                         
										       ,?             ----VAR                            
										       ,?             ----GEBI_NR                        
										       ,?             ----SUBSYS_ART_NR                  
										       ,0            ----SOLL_MENGE_1                   
										       ,0             ----SOLL_MENGE_2                   
										       ,0             ----SOLL_MENGE_3                   
										       ,0             ----SOLL_MENGE_4                   
										       ,?              ----AKT_MENGE_1                    
										       ,?             ----AKT_MENGE_2                    
										       ,?             ----AKT_MENGE_3                    
										       ,?             ----AKT_MENGE_4                    
										       ,null          ----LETZTE_GES_MENGE               
										       ,0             ----MARKT_BESTELL_POS_1            
										       ,0             ----MARKT_BESTELL_POS_2            
										       ,0             ----MARKT_BESTELL_POS_3            
										       ,0             ----MARKT_BESTELL_POS_4            
										       ,?             ----MARKT_BESTELL_NR_1             
										       ,?             ----MARKT_BESTELL_NR_2             
										       ,?             ----MARKT_BESTELL_NR_3             
										       ,?             ----MARKT_BESTELL_NR_4             
										       ,?             ----MIAB_MENGE                     
										       ,?             ----VIELFACH_KZ                    
										       ,0             ----GESPERRT                       
										       ,0             ----VERTEIL_KZ                     
										       ,?             ----STATUS                         
										       ,?             ----EXPORT_NUMMER                  
										       ,?             ----STATUS_EXPORT_STORE            
										       ,?             ----STATUS_EXPORT_MDLS             
										       ,?             ----ERST_PERS_NR                   
										       ,?             ----ERST_DAT                       
										       ,?             ----AEND_PERS_NR                   
										       ,?             ----LETZ_AEND_DAT                  
										       ,?             ----PROJEKTARTIKEL_XD_ID  
										       ,0             ----BESTELLUNG_ZUGEORDNET         
										       ,null          ----WA_MENGE                       
										       ,null          ----WA_BOX                         
                                               ,?             ----VK_SKU_GEBI_NR                 
										    )
      """

  /* Query to get the sales line id by giving the sales line number */
  val sqlToFetchProjVlXdId = """
	    select a.PROJEKT_VL_XD_ID from zb_PROJEKTE_VL_XD a , zb_projekte_xd b
		where b.PROJEKT_XD_ID = ?
		and a.PROJEKT_XD_ID  = b.PROJEKT_XD_ID 
		and b.status != '""" + STATUS_CLO + """'
	  """
  /* Query to get the TID of ZB_BESTELLUNG table*/
  val query4TID = "SELECT TID_SEQ.NEXTVAL as tid FROM dual"

  /*query to get the existing TID for the store of the same distribution delivery Day */
  val sqlToFetchExistingTID = """
	    select tid as tid 
    	from  zb_bestellung zb
		where 1=1 
		and trunc(bestell_dat) = ?
		and trunc(liefer_dat)  = ?
		and lager_lief_nr      = ? 
		and hier_lfd           = ?
		and projekt_vl_xd_id   = ?
    	and zb.bestell_typ     = ?
	  """

  /* query to update qty fields and status fields   when qty update operation is performed in stock distribution */
  val qry4QtyUpd = """ 
						update    zb_bkz_verteilung zbv 
	  									   set zbv.status 	       = ?
						                  ,zbv.akt_menge_1 		 = ?
						                  ,zbv.akt_menge_2 		 = ?
						                  ,zbv.akt_menge_3 		 = ?
						                  ,zbv.akt_menge_4 		 = ?
	     								  , zbv.letzte_ges_menge = ?
						                  ,zbv.aend_pers_nr = ?
						                  ,zbv.letz_aend_dat = ?
						where 1              = 1 
						and zbv.tid          =  ?
						and zbv.tid_lief     =  ?
  						and zbv.projektartikel_xd_id    = ?
	     		        and zbv.export_nummer			= ?  
	     			    and zbv.markt_bestell_nr_1      = ? 
	     			      
    """

  /* query to update qty fields when fresh new updated  operation is performed in stock distribution */
  val updQry4Dist = """ 
						update    zb_bkz_verteilung zbv 
						            set    zbv.akt_menge_1 = ?
						                  ,zbv.akt_menge_2 = ?
						                  ,zbv.akt_menge_3 = ?
						                  ,zbv.akt_menge_4 = ?  
                                 		  ,zbv.status_export_mdls  = ?
                                 		  ,zbv.status_export_store = ?      
    
						                  ,zbv.aend_pers_nr = ?
						                  ,zbv.letz_aend_dat = ?
						where 1          = 1 
						and zbv.tid          =  ?
						and zbv.tid_lief     =  ?
  						and  zbv.projektartikel_xd_id   = ?
    					and zbv.status_export_mdls = ?
						and zbv.status_export_store = ?    
    """

  /* query to update qty fields to zero when delete operation is performed in stock distribution */
  val qry4DelDistArt = """ 
						 update    zb_bkz_verteilung zbv 
								set zbv.status 			  = decode(zbv.status_export_mdls,'""" + STATUS_EPR + """', '""" + STATUS_PRE_DEL + """'
						
																												  ,'""" + STATUS_EXP + """', '""" + STATUS_PRE_DEL + """'
																												  ,zbv.status
																												)
                                          ,zbv.akt_menge_1   = 0
                                          ,zbv.akt_menge_2   = 0
                                          ,zbv.akt_menge_3   = 0
                                          ,zbv.akt_menge_4   = 0
									      ,zbv.letzte_ges_menge = ?																												  
                                          ,zbv.aend_pers_nr  = ?
                                          ,zbv.letz_aend_dat = ?
                        where 1          				= 1 
                       -- and  ( akt_menge_1 +akt_menge_2 + akt_menge_3 +akt_menge_4) > 0
						and  zbv.tid                    = ?																												  
		                and  zbv.tid_lief               = ?
                        and  zbv.projektartikel_xd_id   = ?
						and  zbv.export_nummer			= ? 
				"""
  /* query to update qty fields to zero when delete operation is performed in stock distribution */
  val qry4PhyDelDistArt = """ 
							 delete zb_bkz_verteilung zbv
							where 1=1 
					    	and zbv.status_export_mdls      = '""" + STATUS_NEW + """'
					    	and zbv.status_export_store     = '""" + STATUS_NEW + """'
							and  zbv.tid                    = ?
							and  zbv.tid_lief               = ?
							and  zbv.projektartikel_xd_id   = ?
					    	and  zbv.export_nummer		    = ?
					  """

  /* query to update status  fields to EPR for the export trigger, @tobedone */
  val qry2UpdEPR = """ 
						 update    zb_bkz_verteilung zbv 
								set zbv.status_export_mdls = '""" + STATUS_EPR + """'
                                 ,zbv.status_export_store  = '""" + STATUS_EPR + """'
                                 ,zbv.aend_pers_nr  = ?
                                 ,zbv.letz_aend_dat = ?
                        where 1          				= 1 
					    and zbv.status_export_mdls      = '""" + STATUS_NEW + """'
						and zbv.status_export_store     = '""" + STATUS_NEW + """'
						and  ( akt_menge_1 +akt_menge_2 + akt_menge_3 +akt_menge_4) > 0
						and  zbv.tid                    = ?
		                and  zbv.tid_lief               = ?
                        and  zbv.projektartikel_xd_id   = ?
				"""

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

  /*query to fetch the existing sales order number for the store and delday */
  val qryToFetchExistingSONr = """ 
							select  
							max(markt_bestell_nr_1)  as salesOrdNo
							from  
							 zb_bestellung dist 
							,zb_bkz_verteilung zbv
							where 1             = 1 
  							and  bestell_typ    = '""" + PRED_TYP + """'
							and dist.tid                = zbv.tid 
							and trunc(dist.liefer_dat)  = ?
  							and trunc(dist.bestell_dat) = ?
  							and dist.hier_lfd           = ?
  							and dist.lager_lief_nr      = ? 
  							--and dist.projekt_vl_xd_id   = ?
"""

  val qryToFetchExpNr = """ 
							select  
							   nvl(  max( nvl(EXPORT_NUMMER,0)),0)   as expNr
  							
							from  
							 zb_bestellung dist 
							,zb_bkz_verteilung zbv
							where 1             			= 1 
  							and  bestell_typ    			= '""" + PRED_TYP + """'
							and dist.tid        			= zbv.tid 
  							and zbv.projektartikel_xd_id   = ?
  							and  zbv.tid_lief               = ?
							and dist.liefer_dat 			= ?
  							and dist.bestell_dat 			= ?
  							and ( zbv.status_export_mdls    = ?  OR  zbv.status_export_mdls     = ? )

"""

  /*Insert query -- inserting stock distribution data into table 'ZB_T_EXPORT_STEUERUNG_XD'*/
  var qry2In2Steuerung = """
	  insert into ZB_T_EXPORT_STEUERUNG_XD(
    						T_EXPORT_STEUERUNG_XD_ID, 	-- NUMBER(19,0) NOT NULL ENABLE,
    					  	EXP_TYP,                  		-- NUMBER(2,0) NOT NULL ENABLE,
    					  	PROJECT_XD_ID,            		-- NUMBER(19,0) NOT NULL ENABLE,
    					  	BESTELL_DAT, 					-- DATE NOT NULL ENABLE,
    						LIEFER_DAT, 					-- DATE NOT NULL ENABLE,
    						VL_HIER_LFD,          			-- NUMBER(7,0) NOT NULL ENABLE,
    						ERSTE_ZWEITE_LIEF_KZ,		  	-- NUMBER(1,0) NOT NULL ENABLE,
    						MARKT_HIER_LFD,       			-- NUMBER(7,0),
    						STATUS,		                	-- NUMBER(1,0) NOT NULL ENABLE,
    						ERST_PERS_NR,		          	-- VARCHAR2(12 CHAR) NOT NULL ENABLE,
    						ERST_DAT,						-- DATE NOT NULL ENABLE,
    						AEND_PERS_NR,					-- VARCHAR2(12 CHAR) NOT NULL ENABLE,
    						LETZ_AEND_DAT,					-- DATE NOT NULL ENABLE,
    						EKSG,						    -- NUMBER(3,0) DEFAULT 0 NOT NULL ENABLE,
    						LIEF_NR,						-- NUMBER(5,0) DEFAULT 0 NOT NULL ENABLE,
    						LAGER_LIEF_NR,					-- NUMBER(5,0) DEFAULT 0 NOT NULL ENABLE,
    						EXP_NR					        -- NUMBER(10,0),                                                               
    			) values(
						 HB6_SEQ01.nextval
	  					,?						--10/11 MDLS/Store		1
	  					,0						-- PROJECT_XD_ID		2
	  					,TRUNC(?)						-- BESTELL_DAT			3
	  					,TRUNC(?)						-- LIEFER_DAT			4
	  					,?						-- VL_HIER_LFD			5
	  					,0						-- ERSTE_ZWEITE_LIEF_KZ	6
	  					,null					-- MARKT_HIER_LFD		
	  					,1 						-- STATUS  (1)			7
	  					,?						-- ERST_PERS_NR			8
	  					,?						-- ERST_DAT				9
	  					,?						-- AEND_PERS_NR			10
	  					,?						-- LETZ_AEND_DAT		11
	  					,?						-- EKSG					12
	  					,0						-- LIEF_NR				13
	  					,?						-- LAGER_LIEF_NR		14
	  					,null					-- EXP_NR				
    					)         
	  """
  var qry2CheckRecInSteuerung = """
							    select count(*)  as cnt 
							from zb_t_export_steuerung_xd
							where 1=1 
							and status             = 1						
							and exp_typ 		   = ?
    						and vl_hier_lfd        = ?
    						and eksg               = ?
                            and lager_lief_nr      = ?    
    						and trunc(bestell_dat) = ?
							and trunc(liefer_dat)  = ?
    """

  /*Query to get store order number */
  val salesOrdNoQuery = """  
								      zb020k01.get_new_ordernumber(    
								                                        ?   --pi_bestell_dat
								                                       ,?   --pi_hier_lfd_vl
								                                       ,?   --pi_hier_lfd_markt
								                                       ,?   --l_projart.eksg
								                                       ,?   --pi_liefer_dat
								                                       ,-1
								                                       ,1
								                                       ,'""" + PRED_TYP + """'
								                                       ,?   --l_lager_lief_nr
								                                       )     as salesOrdNo 
								                                       
	 
"""

  /* query to update status  fields to EPR for the export trigger, @tobedone */
  val qry2UpdDistWithDelDay = """ 
						 update    zb_bkz_verteilung zbv 
								set zbv.status = '""" + RootAppConstants.STATUS_PRE_DEL + """'	
								   ,akt_menge_1             = 0
     							   ,akt_menge_2             = 0
     							   ,akt_menge_3             = 0
     							   ,akt_menge_4             = 0								
                                 ,zbv.aend_pers_nr   = ?
                                 ,zbv.letz_aend_dat  = ?
								 
                        where 1          				= 1 
						and nvl(zbv.markt_bestell_nr_1,0) != 0
						and  zbv.tid                    = ?
		                and  zbv.tid_lief               = ?
                        and  zbv.projektartikel_xd_id   = ?
				"""

  /* in case of BBST distribution set the distribution to zero and set the status to UPD and communicate to MDLS*/
  var qry2UpdBSTDist2Zero = """ 
						update  zb_bkz_verteilung zbv  set
   															zbv.status 			  = decode(zbv.status_export_mdls,'""" + RootAppConstants.STATUS_EPR + """', '""" + RootAppConstants.STATUS_UPD + """'
																												  ,'""" + RootAppConstants.STATUS_EXP + """', '""" + RootAppConstants.STATUS_UPD + """'
																												  ,zbv.status
																												)
														 ,akt_menge_1             = 0
     													 ,akt_menge_2             = 0
     													 ,akt_menge_3             = 0
     													 ,akt_menge_4             = 0
     													 ,aend_pers_nr            = ?
     										    		 ,letz_aend_dat           = ?       
						where 1=1 
						--and  ( akt_menge_1 +akt_menge_2 + akt_menge_3 +akt_menge_4) > 0
						and   wa_menge is null 
						and  zbv.status_export_mdls in (  '""" + RootAppConstants.STATUS_EXP + """' ) 																						  	
						and  tid_lief 				    = ?
					    and  zbv.projektartikel_xd_id   = ?
		                and  zbv.tid in ( select tid from  zb_bestellung zb
							                        where 1=1 
							                        and   zb.tid=zbv.tid
							                        and   zb.bestell_typ=?
                           						)
	   			"""

  val qry4XDDistIns = """
						insert into zb_bkz_verteilung 
								select  
								
								 ?  -- TID                            
								,?  -- TID_LIEF                       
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
								,? --MARKT_BESTELL_POS_1            
								,? --MARKT_BESTELL_POS_2            
								,? --MARKT_BESTELL_POS_3            
								,? --MARKT_BESTELL_POS_4            
								,? --MARKT_BESTELL_NR_1             
								,? --MARKT_BESTELL_NR_2             
								,? --MARKT_BESTELL_NR_3             
								,? --MARKT_BESTELL_NR_4             
								,MIAB_MENGE                     
								,VIELFACH_KZ                    
								,GESPERRT                       
								,VERTEIL_KZ                     
								,? -- STATUS                         
								,EXPORT_NUMMER                  
								,? -- STATUS_EXPORT_STORE            
								,? -- STATUS_EXPORT_MDLS             
								,? -- ERST_PERS_NR                   
								,? -- ERST_DAT                       
								,? -- AEND_PERS_NR                   
								,? -- LETZ_AEND_DAT                  
								,MARKT_BESTELL_ART_XD_ID        
								,MARKT_BESTELL_ART_LIEF_XD_ID   
								,PROJEKTARTIKEL_XD_ID           
								,MARKT_BESTELL_XD_ID            
								,BESTELLUNG_XD_ID               
								,MARKT_BEST_DAT_STATUS_XD_ID    
								,MARKT_BESTELL_VORBEST_XD_ID    
								,VORBEST_ART_XD_ID              
								,BESTELLUNG_ZUGEORDNET          
								,WA_MENGE                       
								,WA_BOX 
								,NULL--VK_SKU_GEBI_NR                         
								from zb_bkz_verteilung 
								where 1=1 
								and tid = ?
								and tid_lief = ?
								and projektartikel_xd_id = ? 
	  """

}  // end of class OMSDCUDGlue
