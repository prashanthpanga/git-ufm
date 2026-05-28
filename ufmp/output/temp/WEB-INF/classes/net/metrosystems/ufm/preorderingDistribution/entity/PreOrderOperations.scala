package net.metrosystems.ufm.preorderingDistribution.entity

import net.metrosystems.ufm.supplierassignment.entity.SAUtilGlue
import java.sql.Connection
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.RootAppConstants.FAX_STATUS
import net.metrosystems.base.web.RootAppConstants.RUST_TYP
import net.metrosystems.base.web.RootAppConstants.RUSU_TYP
import net.metrosystems.base.web.RootAppConstants.BBST_TYP
import net.metrosystems.base.web.RootAppConstants.BBSU_TYP
import net.metrosystems.base.web.RootAppConstants.STAS_TYP
import net.metrosystems.base.web.RootAppConstants.STATUS_ADD
import net.metrosystems.base.web.RootAppConstants.STATUS_CLO
import net.metrosystems.base.web.RootAppConstants.STATUS_EPR
import net.metrosystems.base.web.RootAppConstants.STATUS_EXP
import net.metrosystems.base.web.RootAppConstants.STATUS_INITIAL
import net.metrosystems.base.web.RootAppConstants.STATUS_NEW
import net.metrosystems.base.web.RootAppConstants.STATUS_NOTIFIED
import net.metrosystems.base.web.RootAppConstants.STATUS_PRE_DEL
import net.metrosystems.base.web.RootAppConstants.STATUS_QU_UPD
import net.metrosystems.base.web.RootAppConstants.STATUS_PR_UPD
import net.metrosystems.base.web.RootAppConstants.STATUS_DEL
import net.metrosystems.base.web.RootAppConstants.STATUS_ORDERED
import net.metrosystems.base.web.RootAppConstants.STATUS_UPD
import net.metrosystems.base.web.RootAppConstants.STATUS_PR_QU_UPD
import net.metrosystems.base.web.RootAppConstants.STOC_TYP
import net.metrosystems.base.web.RootAppConstants.PRED_TYP
import java.sql.Connection
import java.sql.PreparedStatement
import java.sql.ResultSet
import java.sql.SQLException
import java.sql.Statement
import java.text.SimpleDateFormat
import java.util.Date
import net.metrosystems.base.util.DateUtil
import java.math.BigInteger
import net.metrosystems.base.web.RootApp
import scala.collection.mutable.ListBuffer
import net.metrosystems.ufm.common.util.UFMUtils
import java.sql.Types
import net.metrosystems.base.web.RootAppConstants
import net.metrosystems.ufm.stockassignment.entity.StockAssignArticleEntity
import net.metrosystems.ufm.stockassignment.entity.StockAssignSelectedEntity
import java.sql.CallableStatement

@serializable
class PreOrderOperations() {

   def InsertIntoTransitionTableSTAS(delDateEnty:PreOrderDelDatePeriodInfo,artEnty:PreOrderArticleInfo,filterEnty:PreOrderSelFilterEntity,userId:String):(Int,ListBuffer[Long])= {
    var result = 0
    var con:Connection =  null
    var insertQuery: String = ""
    var pstmtHead: PreparedStatement = null
     var pstmtAdd : PreparedStatement = null
    var tidPstmt: PreparedStatement = null
    var ordNrPstmt: PreparedStatement = null
    var ordNrTidPstmt: PreparedStatement = null
    var insertOrdArtRecQuery = ""
    var insertSTASDistQuery: String = ""
    var inserOrdArtPstmt: PreparedStatement = null
    var updateStocDistRecord:PreparedStatement = null
    var isExcuteHeadIns = false
    var isExcutepstmtAdd = false
    var isExcuteupdateStocDistRecord = false
     
    var updArtPstmt: PreparedStatement = null
    val addList = delDateEnty.storesInfoList.filter(stEnty => (stEnty.storeQty > 0))
    var userName =""
     
     if (userId.length() > 12) {
        userName = userId.substring(0, 12)
      }
    var TID = -1L
    var Tid_lief = -1L
    var ordNr = -1L
    var execIdExisits: Boolean = false
    
    var dcLevelStores=ListBuffer[PreOrderStoreInfo]()
    var stocOrdersForProj =ListBuffer[Long]()
    try {
      con = RootApp.datasource.getConnection()
      val projVLID = getProjectVlXdId(artEnty.projID, con)
      /* Get the required insert query to insert records in zb_bestellung */
      insertQuery = getInsertHeaderTabQuery
      pstmtHead = con.prepareStatement(insertQuery)

      /*
       * To get the parent tid
       */
      ordNrTidPstmt = con.prepareStatement(OrdNrTidQuery)

      log.debug(" getInsertHeaderTabQuery:" + insertQuery)
      
      delDateEnty.suppsList.foreach(dc=>{
            
             dcLevelStores =addList.filter { ele => (ele.dc==dc._1 && ele.storeQty>0)}
            
            dc._2.filter { ele => ele._qty>0 }.foreach(supplierInfo =>{
              
              Tid_lief = -1L; ordNr = -1L
              
              val ordNrandTid = getOrdNrAndTid(supplierInfo.suppNO,dc._1,artEnty.preordID,delDateEnty.delDayDc,artEnty.projID.toLong, con, ordNrTidPstmt)
              var isOrdExist = false
        ordNrandTid._1 match {
          case true =>
            ordNr = ordNrandTid._2; Tid_lief = ordNrandTid._3; isOrdExist = true; stocOrdersForProj.+=(ordNr)
          case false => {
            /** Get the TID  from the sequence  */
            Tid_lief = getTID(con)
            /** Get the Order Number  from the sequence  */
            ordNr = getOrdNr(con)
            log.debug("parentTID " + Tid_lief)
            log.debug("Order Number" + ordNr)

            // Assign the values and insert a record for each  header table 
            pstmtHead.setLong(1, Tid_lief) // ZB.TID
            pstmtHead.setLong(2, ordNr) // ZB.BESTELL_NR    
            pstmtHead.setString(3, STOC_TYP)
            pstmtHead.setDate(4, DateUtil.toSqlDate(delDateEnty.delDayDc)) // ZB.LIEFER_DAT
            pstmtHead.setInt(5, supplierInfo.suppNO) // ZB.LIEF_NR
            pstmtHead.setInt(6, dc._1) // ZB.LAGER_LIEF_NR
            pstmtHead.setLong(7, artEnty.projID.toLong) //zb_bestellung.projekt_xd_id             
            pstmtHead.setInt(8, projVLID) //zb_bestellung.projekt_vl_xd_id
            //To set the maintenance fields
            pstmtHead.setObject(9, null)
            pstmtHead.setString(10,RootAppConstants.PREORDER)
            pstmtHead.setTimestamp(11, DateUtil.utilDateToSqlTimestamp(new Date()))
            pstmtHead.setString(12, userName)
            pstmtHead.setTimestamp(13, DateUtil.utilDateToSqlTimestamp(new Date()))
            pstmtHead.setInt(14, filterEnty.eksg)
            pstmtHead.setInt(15, artEnty.preordID)
            //To execute the query to insert a record
            isOrdExist = (pstmtHead.executeUpdate() > 0)
            stocOrdersForProj.+=(ordNr)

          }
        }
              
      insertOrdArtRecQuery = getInsertZLBTabQuery
      inserOrdArtPstmt = con.prepareStatement(insertOrdArtRecQuery)

      updArtPstmt = con.prepareStatement(updateQuery)

      log.debug(" getInsertZLBTabQuery:" + insertOrdArtRecQuery)
      log.debug(" updateQuery:" + updateQuery)
      
        /*
             * check if record exist for the tid,ordNr,art,var and gebi combination in zb_lief_bestellung
             * if exists update the existing record else insert the new record.
             */
        val isArtRecExists = isRecExists(Tid_lief: Long, ordNr: Long, artEnty.artNo,artEnty.varNo,artEnty.gebi, con)
        
        var qtyadded=0f
        qtyadded  =supplierInfo.qty + isArtRecExists._2
       
        val ordQty = UFMUtils.getRounded2MOQWithFactor(qtyadded, supplierInfo.suppMoq, supplierInfo.suppOrderFactor)
        isArtRecExists._1 match {
          case true => {
            /*
           * Updating the order qty and price
           */
            updArtPstmt.setFloat(1, ordQty) // quantity update 
            updArtPstmt.setFloat(2, ordQty)
            updArtPstmt.setNull(3, Types.NUMERIC)
            /*if (supplierInfo.price == 0f) updArtPstmt.setNull(2, Types.NUMERIC)
            else updArtPstmt.setDouble(2, (supplierInfo.price).toDouble) // price update
*/
            /* To set the maintenance fields */
            updArtPstmt.setString(4, userName)
            updArtPstmt.setTimestamp(5, DateUtil.utilDateToSqlTimestamp(new Date()))

            /*
           * where Clause 
           */
            updArtPstmt.setInt(6, artEnty.artNo)
            updArtPstmt.setInt(7, artEnty.varNo)
            updArtPstmt.setInt(8, artEnty.gebi)
            updArtPstmt.setLong(9, Tid_lief)

            /* To execute the query to update a record*/
            result = updArtPstmt.executeUpdate()
          }
          case false => {
            /*
          * If article is not added then only add the article for the same group of assorment,supp,dc,delday   
          */
            inserOrdArtPstmt.setLong(1, Tid_lief)
            inserOrdArtPstmt.setLong(2, ordNr)
            inserOrdArtPstmt.setInt(3, artEnty.artNo)
            inserOrdArtPstmt.setInt(4, artEnty.varNo)
            inserOrdArtPstmt.setInt(5, artEnty.gebi)
            inserOrdArtPstmt.setInt(6, artEnty.subSysNr)
            inserOrdArtPstmt.setFloat(7, ordQty) // bestell_menge
            inserOrdArtPstmt.setNull(8, Types.NUMERIC)
           // if (supplierInfo.price == 0f) inserOrdArtPstmt.setNull(8, Types.NUMERIC)
           // else inserOrdArtPstmt.setDouble(8, (supplierInfo.price).toDouble) // price update

            /* To set the maintenance fields */
            inserOrdArtPstmt.setString(9, RootAppConstants.PREORDER)
            inserOrdArtPstmt.setTimestamp(10, DateUtil.utilDateToSqlTimestamp(new Date()))
            inserOrdArtPstmt.setString(11, userName)
            inserOrdArtPstmt.setTimestamp(12, DateUtil.utilDateToSqlTimestamp(new Date()))
            inserOrdArtPstmt.setFloat(13, ordQty)
            inserOrdArtPstmt.setInt(14, artEnty.proArtId)
            pstmtHead.setInt(15, artEnty.preordID)
            

            inserOrdArtPstmt.execute()

          }
        }
        
             if (pstmtHead != null) pstmtHead.clearParameters() 
             /* Insert query for left table record, zb_bkz_verteilung */
               insertSTASDistQuery = getInsertDistributeQuery()
               /* Prepare the insert statement for zb_bkz_verteilung */
              pstmtAdd = con.prepareStatement(insertSTASDistQuery)
               updateStocDistRecord = con.prepareStatement(updateStocBBXDDistQuery)
               
             
             dcLevelStores.foreach(strEnty =>{
               
               
                 var tid = getExistingTID(RootAppConstants.PRED_TYP, dc._1, 0, 0, projVLID, strEnty.hier_lfd.toInt,supplierInfo.suppNO, DateUtil.toSqlDate(DateUtil.today), DateUtil.toSqlDate(delDateEnty.delDayStore), con)
            var soNr = 0l
            /*filter.get.isNewDist match {
              get the existing sales order number for the store (store hier_lfd ) and for the same delday
              case false => soNr = getExistingSoNr(stEle.hier_lfd, projVLID, filter.get.dcNo.toInt, DateUtil.toSqlDate(artEnt.distDelDay), DateUtil.toSqlDate(artEnt.distOrdDay), ordTyp, con)
              case _ => Nothing to do 
            }*/ // end of match 

            tid match {
              case -1 => {
                tid = getTID(con);
                pstmtHead.setLong(1, tid)
                pstmtHead.setObject(2, null)
                pstmtHead.setString(3, RootAppConstants.PRED_TYP)
                
                pstmtHead.setDate(4, DateUtil.toSqlDate(delDateEnty.delDayStore))
                pstmtHead.setObject(5, null)
                pstmtHead.setInt(6, dc._1)
                pstmtHead.setLong(7, artEnty.projID.toLong)
                pstmtHead.setInt(8, projVLID)
                
                pstmtHead.setInt(9, strEnty.hier_lfd)
                pstmtHead.setString(10, RootAppConstants.PREORDER)
                pstmtHead.setTimestamp(11, DateUtil.utilDateToSqlTimestamp(new Date()))
                pstmtHead.setString(12, userName)
                pstmtHead.setTimestamp(13, DateUtil.utilDateToSqlTimestamp(new Date()))
                pstmtHead.setInt(14, filterEnty.eksg)
                pstmtHead.setInt(15, 0)
                
                pstmtHead.addBatch()
                isExcuteHeadIns = true
               
                
              }
              case _ => /*nothing */
            } // end of match

            val isStRecExist = isStoreRecExistInDist(tid, Tid_lief, artEnty.proArtId, con)
            
            var qtyDistAdded=0f
             qtyDistAdded =strEnty.storeQty+isStRecExist._2
            
            
            isStRecExist._1 match {
              /* if record exist then update record in zb_bkz_verteilung table */
              case true => {
                updateStocDistRecord.setFloat(1, qtyDistAdded) // quantity update 
                updateStocDistRecord.setFloat(2, qtyDistAdded)
              
                /* To set the maintenance fields */
                updateStocDistRecord.setString(3, userName)
                updateStocDistRecord.setTimestamp(4, DateUtil.utilDateToSqlTimestamp(new Date()))
                updateStocDistRecord.setInt(5, artEnty.proArtId)
                updateStocDistRecord.setLong(6, tid)

                updateStocDistRecord.setLong(7, Tid_lief)

                /* To execute the query to update a record*/
                updateStocDistRecord.addBatch()
                isExcuteupdateStocDistRecord= true
                
              }
              /*  insert distribution into zb_bkz_verteilung table */
              case _ => {

                pstmtAdd.setLong(1, tid)
                /* tid_lief will added below from order entity */

                pstmtAdd.setInt(3, artEnty.artNo)
                pstmtAdd.setInt(4, artEnty.varNo)
                pstmtAdd.setInt(5, artEnty.gebi)
                pstmtAdd.setInt(6, artEnty.subSysNr)

                pstmtAdd.setFloat(7, strEnty.storeQty)
                pstmtAdd.setFloat(8, 0)
                pstmtAdd.setFloat(9, 0)
                pstmtAdd.setFloat(10, 0)

                pstmtAdd.setFloat(11, strEnty.storeQty)
                pstmtAdd.setFloat(12, 0)
                pstmtAdd.setFloat(13, 0)
                pstmtAdd.setFloat(14, 0)

                pstmtAdd.setNull(15, java.sql.Types.FLOAT) //LETZTE_GES_MENGE

                pstmtAdd.setInt(16, 0) //MARKT_BESTELL_POS_1
                pstmtAdd.setInt(17, 0)
                pstmtAdd.setInt(18, 0)
                pstmtAdd.setInt(19, 0)

                //pstmtAdd.setLong(20, stEnty.storeOrdNum) //MARKT_BESTELL_NR_1

                var soNr: Long = 0l
                soNr = getExistingSoNr(strEnty.hier_lfd, projVLID, dc._1.toInt, DateUtil.toSqlDate(delDateEnty.delDayStore), DateUtil.toSqlDate(DateUtil.today), con)

                pstmtAdd.setLong(20, soNr)
                pstmtAdd.setInt(21, 0)
                pstmtAdd.setInt(22, 0)
                pstmtAdd.setInt(23, 0)

                pstmtAdd.setInt(2, Tid_lief.toInt)

                /* Get moq and factor 24 and 25 here */
                if (true) {
                  //Redesign change
                  /*if(stkOrderEnty == None ) {
          pstmt.setNull(24, java.sql.Types.FLOAT)   //Moq
          pstmt.setNull(25, java.sql.Types.INTEGER) //Factor
           Remove this alter
          log.debug(" 24:" + liMoqFact(0).asInstanceOf[Float] + " 25:" + liMoqFact(1).asInstanceOf[Int]) 
        } else {*/
                  /* Get the moq and factor of a DC for a given article */
                  val liMoqFact = getMoqAndFactor(dc._1, artEnty.artNo, artEnty.varNo, artEnty.gebi)
                  val (moq, fact) = liMoqFact.isEmpty match {
                    case true => (1f, 0)
                    case _    => liMoqFact.head
                  }
                  pstmtAdd.setFloat(24, moq) //Moq
                  pstmtAdd.setInt(25, fact) //Factor
                }

                pstmtAdd.setInt(26, 0)
                pstmtAdd.setInt(27, 0)
                pstmtAdd.setInt(28, 1)
                pstmtAdd.setString(29, STATUS_NEW)
                pstmtAdd.setString(30, STATUS_NEW)
                /* To set the maintenance fields */
                pstmtAdd.setString(31, RootAppConstants.PREORDER)
                pstmtAdd.setTimestamp(32, DateUtil.utilDateToSqlTimestamp())
                pstmtAdd.setString(33, userName)
                pstmtAdd.setTimestamp(34, DateUtil.utilDateToSqlTimestamp())
                pstmtAdd.setInt(35, artEnty.proArtId)
                //pstmt.setInt(36, if (stkOrderEnty != None && stkOrderEnty.get.isSelected) 1 else 0) //BESTELLUNG_ZUGEORDNET
                pstmtAdd.setInt(36, 1)
                pstmtAdd.setInt(37, 0)

                

                /* To execute the query to insert a record*/
                pstmtAdd.addBatch() //pstmt.execute()
                
                isExcutepstmtAdd = true
              }
            }

          })
          
          if (isExcuteHeadIns) pstmtHead.executeBatch()
        if (isExcutepstmtAdd) pstmtAdd.executeBatch()
        if(isExcuteupdateStocDistRecord) updateStocDistRecord.executeBatch()
        })

      })
    }
    catch {
      case sqlE: SQLException => {
        log.error("InsertIntoTransitionTableSTAS is failed:", sqlE)
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("InsertIntoTransitionTableSTAS is failed:", e)
        result = -1
        throw e
      }
    } finally {
      /* do finally operations */
      if(con!=null) con.close()
      if (pstmtHead != null) pstmtHead.close()
      if(pstmtAdd!= null) pstmtAdd.close()
      if(tidPstmt!= null) tidPstmt.close()
      if(ordNrTidPstmt!= null) ordNrTidPstmt.close()
      if (ordNrTidPstmt != null) ordNrTidPstmt.close()
      if (updateStocDistRecord != null) updateStocDistRecord.close()
    } //end of try
    (result,stocOrdersForProj)
   }
  
   
    def InsertIntoTransitionTableSTASPUSH(artList:ListBuffer[StockAssignArticleEntity],filterEnty:StockAssignSelectedEntity,userId:String):(Int,ListBuffer[Long])= {
    var result = 0
    var con:Connection =  null
    var insertQuery: String = ""
    var pstmtHead: PreparedStatement = null
     var pstmtAdd : PreparedStatement = null
    var tidPstmt: PreparedStatement = null
    var ordNrPstmt: PreparedStatement = null
    var ordNrTidPstmt: PreparedStatement = null
    var insertOrdArtRecQuery = ""
    var insertSTASDistQuery: String = ""
    var inserOrdArtPstmt: PreparedStatement = null
    var updateStocDistRecord:PreparedStatement = null
    var isExcuteHeadIns = false
    var isExcutepstmtAdd = false
    var isExcuteupdateStocDistRecord = false
     
    var updArtPstmt: PreparedStatement = null
    //val addList = delDateEnty.storesInfoList.filter(stEnty => (stEnty.storeQty > 0))
    var userName =""
     
     if (userId.length() > 12) {
        userName = userId.substring(0, 12)
      }
    var TID = -1L
    var Tid_lief = -1L
    var ordNr = -1L
    var execIdExisits: Boolean = false
    
    var dcLevelStores=ListBuffer[PreOrderStoreInfo]()
    var stocOrdersForProj =ListBuffer[Long]()
    try {
      con = RootApp.datasource.getConnection()
      val projVLID = getProjectVlXdId(filterEnty.projektID, con)
      val eksgID = getEksgId(con, filterEnty.puar)
      /* Get the required insert query to insert records in zb_bestellung */
      insertQuery = getInsertHeaderTabQuery
      pstmtHead = con.prepareStatement(insertQuery)

      /*
       * To get the parent tid
       */
      ordNrTidPstmt = con.prepareStatement(OrdNrTidQuery)

      log.debug(" getInsertHeaderTabQuery:" + insertQuery)
      artList.filter(_.wishQty >0).foreach(artEnty=>{ 
      
      artEnty.dcEntities.filter(_.wishQty >0).foreach(dc=>{
            
         //    dcLevelStores =addList.filter { ele => (ele.dc==dc._1 && ele.storeQty>0)}
            
           // dc._2.filter { ele => ele._qty>0 }.foreach(supplierInfo =>{
              
              Tid_lief = -1L; ordNr = -1L
              
              val ordNrandTid = getOrdNrAndTid(dc._dcno,dc._dcno,-1,filterEnty.delDayDc.get,filterEnty.projektID.toLong, con, ordNrTidPstmt)
              var isOrdExist = false
        ordNrandTid._1 match {
          case true =>
            ordNr = ordNrandTid._2; Tid_lief = ordNrandTid._3; isOrdExist = true; stocOrdersForProj.+=(ordNr)
          case false => {
            /** Get the TID  from the sequence  */
            Tid_lief = getTID(con)
            /** Get the Order Number  from the sequence  */
            ordNr = getOrdNr(con)
            log.debug("parentTID " + Tid_lief)
            log.debug("Order Number" + ordNr)

            // Assign the values and insert a record for each  header table 
            pstmtHead.setLong(1, Tid_lief) // ZB.TID
            pstmtHead.setLong(2, ordNr) // ZB.BESTELL_NR    
            pstmtHead.setString(3, STOC_TYP)
            pstmtHead.setDate(4, DateUtil.toSqlDate(filterEnty.delDayDc.get)) // ZB.LIEFER_DAT
            pstmtHead.setInt(5, dc._dcno) // ZB.LIEF_NR
            pstmtHead.setInt(6, dc._dcno) // ZB.LAGER_LIEF_NR
            pstmtHead.setLong(7, filterEnty.projektID.toLong) //zb_bestellung.projekt_xd_id             
            pstmtHead.setInt(8, projVLID) //zb_bestellung.projekt_vl_xd_id
            //To set the maintenance fields
            pstmtHead.setObject(9, null)
            pstmtHead.setString(10,RootAppConstants.PUSHTHROUGH)
            pstmtHead.setTimestamp(11, DateUtil.utilDateToSqlTimestamp(new Date()))
            pstmtHead.setString(12, userName)
            pstmtHead.setTimestamp(13, DateUtil.utilDateToSqlTimestamp(new Date()))
            pstmtHead.setInt(14, eksgID)
            pstmtHead.setInt(15, -1)
            //To execute the query to insert a record
            isOrdExist = (pstmtHead.executeUpdate() > 0)
            stocOrdersForProj.+=(ordNr)

          }
        }
              
      insertOrdArtRecQuery = getInsertZLBTabQuery
      inserOrdArtPstmt = con.prepareStatement(insertOrdArtRecQuery)

      updArtPstmt = con.prepareStatement(updateQuery)

      log.debug(" getInsertZLBTabQuery:" + insertOrdArtRecQuery)
      log.debug(" updateQuery:" + updateQuery)
      
        /*
             * check if record exist for the tid,ordNr,art,var and gebi combination in zb_lief_bestellung
             * if exists update the existing record else insert the new record.
             */
        val isArtRecExists = isRecExists(Tid_lief: Long, ordNr: Long, artEnty.artNo,artEnty.varNo,artEnty._bundleNo, con)
        
       /* var qtyadded=0f
        qtyadded  =supplierInfo.qty + isArtRecExists._2
       */
      //  val ordQty = UFMUtils.getRounded2MOQWithFactor(dc.wishQty, supplierInfo.suppMoq, supplierInfo.suppOrderFactor)
        isArtRecExists._1 match {
          case true => {
            /*
           * Updating the order qty and price
           */
            updArtPstmt.setFloat(1, dc.wishQty) // quantity update 
            updArtPstmt.setFloat(2, dc.wishQty)
            updArtPstmt.setNull(3, Types.NUMERIC)
            /*if (supplierInfo.price == 0f) updArtPstmt.setNull(2, Types.NUMERIC)
            else updArtPstmt.setDouble(2, (supplierInfo.price).toDouble) // price update
*/
            /* To set the maintenance fields */
            updArtPstmt.setString(4, userName)
            updArtPstmt.setTimestamp(5, DateUtil.utilDateToSqlTimestamp(new Date()))

            /*
           * where Clause 
           */
            updArtPstmt.setInt(6, artEnty.artNo)
            updArtPstmt.setInt(7, artEnty.varNo)
            updArtPstmt.setInt(8, artEnty._bundleNo)
            updArtPstmt.setLong(9, Tid_lief)

            /* To execute the query to update a record*/
            result = updArtPstmt.executeUpdate()
          }
          case false => {
            /*
          * If article is not added then only add the article for the same group of assorment,supp,dc,delday   
          */
            inserOrdArtPstmt.setLong(1, Tid_lief)
            inserOrdArtPstmt.setLong(2, ordNr)
            inserOrdArtPstmt.setInt(3, artEnty.artNo)
            inserOrdArtPstmt.setInt(4, artEnty.varNo)
            inserOrdArtPstmt.setInt(5, artEnty._bundleNo)
            inserOrdArtPstmt.setInt(6, artEnty.subSysNo)
            inserOrdArtPstmt.setFloat(7, dc.wishQty) // bestell_menge
            inserOrdArtPstmt.setNull(8, Types.NUMERIC)
           // if (supplierInfo.price == 0f) inserOrdArtPstmt.setNull(8, Types.NUMERIC)
           // else inserOrdArtPstmt.setDouble(8, (supplierInfo.price).toDouble) // price update

            /* To set the maintenance fields */
            inserOrdArtPstmt.setString(9, RootAppConstants.PUSHTHROUGH)
            inserOrdArtPstmt.setTimestamp(10, DateUtil.utilDateToSqlTimestamp(new Date()))
            inserOrdArtPstmt.setString(11, userName)
            inserOrdArtPstmt.setTimestamp(12, DateUtil.utilDateToSqlTimestamp(new Date()))
            inserOrdArtPstmt.setFloat(13, dc.wishQty)
            inserOrdArtPstmt.setInt(14, artEnty.projArtId)
            pstmtHead.setInt(15, -1)
            

            inserOrdArtPstmt.execute()

          }
        }
        
             if (pstmtHead != null) pstmtHead.clearParameters() 
             /* Insert query for left table record, zb_bkz_verteilung */
               insertSTASDistQuery = getInsertDistributeQuery()
               /* Prepare the insert statement for zb_bkz_verteilung */
              pstmtAdd = con.prepareStatement(insertSTASDistQuery)
               updateStocDistRecord = con.prepareStatement(updateStocBBXDDistQuery)
               
             
             dc.stEntities.filter(_.wishQty1 >0).foreach(strEnty =>{
               
               
                 var tid = getExistingTID(RootAppConstants.STAS_TYP, dc._dcno, 0, 0, projVLID, strEnty.hier_lfd.toInt,dc._dcno, DateUtil.toSqlDateSync(DateUtil.today), DateUtil.toSqlDateSync(filterEnty.deliveryDaySID), con)
            
                val skuID = getSkuId(artEnty.artNo,artEnty.varNo,artEnty.bundleNo)   
                 var soNr = 0l
            /*filter.get.isNewDist match {
              get the existing sales order number for the store (store hier_lfd ) and for the same delday
              case false => soNr = getExistingSoNr(stEle.hier_lfd, projVLID, filter.get.dcNo.toInt, DateUtil.toSqlDate(artEnt.distDelDay), DateUtil.toSqlDate(artEnt.distOrdDay), ordTyp, con)
              case _ => Nothing to do 
            }*/ // end of match 

            tid match {
              case -1 => {
                tid = getTID(con);
                pstmtHead.setLong(1, tid)
                pstmtHead.setObject(2, null)
                pstmtHead.setString(3, RootAppConstants.STAS_TYP)
                
                pstmtHead.setDate(4, DateUtil.toSqlDate(filterEnty.deliveryDaySID))
                pstmtHead.setObject(5, null)
                pstmtHead.setInt(6, dc._dcno)
                pstmtHead.setLong(7, filterEnty.projektID.toLong)
                pstmtHead.setInt(8, projVLID)
                
                pstmtHead.setInt(9, strEnty.hier_lfd)
                pstmtHead.setString(10, RootAppConstants.PUSHTHROUGH)
                pstmtHead.setTimestamp(11, DateUtil.utilDateToSqlTimestamp(new Date()))
                pstmtHead.setString(12, userName)
                pstmtHead.setTimestamp(13, DateUtil.utilDateToSqlTimestamp(new Date()))
                pstmtHead.setInt(14, eksgID)
                pstmtHead.setInt(15, 0)
                
                pstmtHead.addBatch()
                isExcuteHeadIns = true
               
                
              }
              case _ => /*nothing */
            } // end of match

            val isStRecExist = isStoreRecExistInDist(tid, Tid_lief, artEnty.projArtId, con)
            
          /*  var qtyDistAdded=0f
             qtyDistAdded =strEnty.storeQty+isStRecExist._2
           */ 
            
            isStRecExist._1 match {
              /* if record exist then update record in zb_bkz_verteilung table */
              case true => {
                updateStocDistRecord.setFloat(1, strEnty.wishQty) // quantity update 
                updateStocDistRecord.setFloat(2, strEnty.wishQty)
              
                /* To set the maintenance fields */
                updateStocDistRecord.setString(3, userName)
                updateStocDistRecord.setTimestamp(4, DateUtil.utilDateToSqlTimestamp(new Date()))
                updateStocDistRecord.setInt(5, artEnty.projArtId)
                updateStocDistRecord.setLong(6, tid)

                updateStocDistRecord.setLong(7, Tid_lief)

                /* To execute the query to update a record*/
                updateStocDistRecord.addBatch()
                isExcuteupdateStocDistRecord= true
                
              }
              /*  insert distribution into zb_bkz_verteilung table */
              case _ => {
                log.info("pre order pushthoughhhhhhhhhhhhhhhhhhhhhhhhhh")
                 val duplicateCehck = isPushThroughRecExistInDist(tid,artEnty.projArtId, con)
                
                if(duplicateCehck._1)
                {
                  log.info("Trying to insert Duplidate record for store " +tid  +" with tid_lief " + Tid_lief +" and projArtId" +artEnty.projArtId )
                  isExcutepstmtAdd= false
                }else {

                pstmtAdd.setLong(1, tid)
                /* tid_lief will added below from order entity */

                pstmtAdd.setInt(3, artEnty.artNo)
                pstmtAdd.setInt(4, artEnty.varNo)
                pstmtAdd.setInt(5, artEnty.bundleNo)
                pstmtAdd.setInt(6, artEnty.subSysNo)

                pstmtAdd.setFloat(7, strEnty.wishQty)
                pstmtAdd.setFloat(8, 0)
                pstmtAdd.setFloat(9, 0)
                pstmtAdd.setFloat(10, 0)

                pstmtAdd.setFloat(11, strEnty.wishQty)
                pstmtAdd.setFloat(12, 0)
                pstmtAdd.setFloat(13, 0)
                pstmtAdd.setFloat(14, 0)

                pstmtAdd.setNull(15, java.sql.Types.FLOAT) //LETZTE_GES_MENGE

                pstmtAdd.setInt(16, 0) //MARKT_BESTELL_POS_1
                pstmtAdd.setInt(17, 0)
                pstmtAdd.setInt(18, 0)
                pstmtAdd.setInt(19, 0)

                //pstmtAdd.setLong(20, stEnty.storeOrdNum) //MARKT_BESTELL_NR_1
    
                /*
				var soNr: Long = 0l
                soNr = getExistingSoNr(strEnty.hier_lfd, projVLID, dc._dcno, DateUtil.toSqlDate(filterEnty.deliveryDaySID), DateUtil.toSqlDate(DateUtil.today), con)
				*/

                pstmtAdd.setLong(20, 0)
                pstmtAdd.setInt(21, 0)
                pstmtAdd.setInt(22, 0)
                pstmtAdd.setInt(23, 0)

                pstmtAdd.setInt(2, Tid_lief.toInt)

                /* Get moq and factor 24 and 25 here */
                if (true) {
                  //Redesign change
                  /*if(stkOrderEnty == None ) {
          pstmt.setNull(24, java.sql.Types.FLOAT)   //Moq
          pstmt.setNull(25, java.sql.Types.INTEGER) //Factor
           Remove this alter
          log.debug(" 24:" + liMoqFact(0).asInstanceOf[Float] + " 25:" + liMoqFact(1).asInstanceOf[Int]) 
        } else {*/
                  /* Get the moq and factor of a DC for a given article */
                  val liMoqFact = getMoqAndFactor(dc._dcno, artEnty.artNo, artEnty.varNo, artEnty.bundleNo)
                  val (moq, fact) = liMoqFact.isEmpty match {
                    case true => (1f, 0)
                    case _    => liMoqFact.head
                  }
                  pstmtAdd.setFloat(24, moq) //Moq
                  pstmtAdd.setInt(25, fact) //Factor
                }

                pstmtAdd.setInt(26, 0)
                pstmtAdd.setInt(27, 0)
                //pstmtAdd.setInt(28,1)
                pstmtAdd.setInt(28, filterEnty.cutOffTime.toInt)
                pstmtAdd.setString(29, STATUS_NEW)
                pstmtAdd.setString(30, STATUS_NEW)
                /* To set the maintenance fields */
                pstmtAdd.setString(31, RootAppConstants.PUSHTHROUGH)
                pstmtAdd.setTimestamp(32, DateUtil.utilDateToSqlTimestamp())
                pstmtAdd.setString(33, userName)
                pstmtAdd.setTimestamp(34, DateUtil.utilDateToSqlTimestamp())
                pstmtAdd.setInt(35, artEnty.projArtId)
                //pstmt.setInt(36, if (stkOrderEnty != None && stkOrderEnty.get.isSelected) 1 else 0) //BESTELLUNG_ZUGEORDNET
                pstmtAdd.setInt(36, 1)
                pstmtAdd.setInt(37, skuID)

                

                /* To execute the query to insert a record*/
                pstmtAdd.addBatch() //pstmt.execute()
                
                isExcutepstmtAdd = true
              }
              }
            }

          })
          
          if (isExcuteHeadIns) pstmtHead.executeBatch()
        if (isExcutepstmtAdd) pstmtAdd.executeBatch()
        if(isExcuteupdateStocDistRecord) updateStocDistRecord.executeBatch()
      })

      })
    }
    catch {
      case sqlE: SQLException => {
        log.error("InsertIntoTransitionTableSTAS is failed:", sqlE)
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("InsertIntoTransitionTableSTAS is failed:", e)
        result = -1
        throw e
      }
    } finally {
      /* do finally operations */
      if(con!=null) con.close()
      if (pstmtHead != null) pstmtHead.close()
      if(pstmtAdd!= null) pstmtAdd.close()
      if(tidPstmt!= null) tidPstmt.close()
      if(ordNrTidPstmt!= null) ordNrTidPstmt.close()
      if (ordNrTidPstmt != null) ordNrTidPstmt.close()
      if (updateStocDistRecord != null) updateStocDistRecord.close()
    } //end of try
    (result,stocOrdersForProj)
   }
  
  
  def InsertIntoTransitionTableBBXD(delDateEnty:PreOrderDelDatePeriodInfo,artEnty:PreOrderArticleInfo,filterEnty:PreOrderSelFilterEntity,userId:String):Int= {
    var result = 0
    var con:Connection = null
    var pstmtHead: PreparedStatement = null
    var pstmtRUSTChild: PreparedStatement = null
    var pstmtRUSUChild: PreparedStatement = null
    var updateBbxdDistRecord:PreparedStatement = null
    var isExcuteupdateBbxdDistRecord = false
    val addList = delDateEnty.storesInfoList.filter(stEnty => (stEnty.storeQty > 0))
    var userName =""
     
     if (userId.length() > 12) {
        userName = userId.substring(0, 12)
      }
     
     val ordTyp: String =  RUST_TYP
     var tidLief:Long = -1
     var dcLevelStores=ListBuffer[PreOrderStoreInfo]()
      var isExcuteHeadIns = false
          var isExcuteDistIns = false
          var isExcuteDistUpd = false
          var isExcuteDELtoADD = false
          var utilGlue: Option[SAUtilGlue] = None
          
          try{
            con = RootApp.datasource.getConnection()
            utilGlue = Some(new SAUtilGlue(con))
          val paxdSupList = utilGlue.get.getPaxdSupplierList()
          val projVLID = getProjectVlXdId(artEnty.projID, con)
          delDateEnty.suppsList.foreach(dc=>{
            
             dcLevelStores =addList.filter { ele => (ele.dc==dc._1 && ele.storeQty>0)}
            
            dc._2.filter { ele => ele._qty>0 }.foreach(supplierInfo =>{
              
              
              (paxdSupList.contains(supplierInfo.suppNO) || artEnty.flowType.equals("BBXDDSD")) match {
          case true =>{
                   
               dcLevelStores.foreach(stEnty => { /*changed*/
      dcLevelStores.isEmpty match {
        case true => log.debug("")
        case false => {
          tidLief= -1
        //  tidLief = stEnty.tid_lief  /*For PAXD supplier we assign store tid_lef instead of aritcle tid*/      
          pstmtHead = con.prepareStatement(query4DistHeaderIns)
          /*check the RUSU or BUSU record in the zb_bestellung table ,if not exists then insert the record */
          if (tidLief == -1) {
            val ordTyp: String =  RUSU_TYP
            tidLief = getExistingTIDPAXD(ordTyp, dc._1,artEnty.preordID, artEnty.projID.toLong,projVLID, supplierInfo.suppNO, stEnty.hier_lfd, DateUtil.toSqlDate(DateUtil.today), DateUtil.toSqlDate(delDateEnty.delDayStore), con)
          }
          tidLief match {
            case -1 => {
              tidLief = getTID(con)
              
              val ordNbr = genRUSHOrderNumber(con)
              pstmtHead.setLong(1, tidLief)
              pstmtHead.setLong(2, ordNbr)
              pstmtHead.setString(3, RUSU_TYP)
              pstmtHead.setDate(4, DateUtil.toSqlDate(DateUtil.today))
              pstmtHead.setDate(5, DateUtil.toSqlDate(delDateEnty.delDayStore))
              pstmtHead.setInt(6, supplierInfo.suppNO)
              pstmtHead.setInt(7, dc._1)
              pstmtHead.setObject(8, null)
              pstmtHead.setString(9, STATUS_NEW)
              pstmtHead.setString(10, null)
              pstmtHead.setLong(11, artEnty.projID.toLong)
              pstmtHead.setObject(12, null)
              pstmtHead.setObject(13, stEnty.hier_lfd) /*changed*/
              pstmtHead.setObject(14, RootApp.vl_HierLfd) /*changed*/
              pstmtHead.setString(15, FAX_STATUS)
              pstmtHead.setString(16, RootAppConstants.PREORDER)
              pstmtHead.setTimestamp(17, DateUtil.utilDateToSqlTimestamp(new Date()))
              pstmtHead.setString(18, userName)
              pstmtHead.setTimestamp(19, DateUtil.utilDateToSqlTimestamp(new Date()))
              pstmtHead.setInt(20, filterEnty.eksg)
              pstmtHead.setInt(21, artEnty.preordID)
              
              pstmtHead.execute()
            }
            
            case _ => /*nothing */
          } // end of match 
              stEnty.tid_lief = tidLief
          /* insert record into child table zb_lief_bestellung for price information */
              isArticleExistInLiefBestellung(tidLief, artEnty.proArtId, con) match {
            /*If record not existing in zb_lief_bestellung table then insert record with price info */
            case -1 => {
              pstmtRUSUChild = con.prepareStatement(query4RUSUChildTab)
              pstmtRUSUChild.setLong(1, tidLief)
              pstmtRUSUChild.setLong(2, artEnty.artNo)
              pstmtRUSUChild.setLong(3, artEnty.varNo)
              pstmtRUSUChild.setLong(4, artEnty.gebi)
              pstmtRUSUChild.setLong(5, artEnty.subSysNr)

             /* if (artEnt.ufmOrdPrice == 0f) pstmtRUSUChild.setObject(6, null)
              else pstmtRUSUChild.setFloat(6, artEnt.ufmOrdPrice)*/
              pstmtRUSUChild.setFloat(6, supplierInfo.price)

              pstmtRUSUChild.setString(7, RootAppConstants.PREORDER)
              pstmtRUSUChild.setTimestamp(8, DateUtil.utilDateToSqlTimestamp(new Date()))
              pstmtRUSUChild.setString(9,userName)
              pstmtRUSUChild.setTimestamp(10, DateUtil.utilDateToSqlTimestamp(new Date()))
              pstmtRUSUChild.setInt(11, artEnty.proArtId)
              pstmtRUSUChild.setFloat(12, 0)
              pstmtRUSUChild.setFloat(13, 0)
              pstmtRUSUChild.setInt(14, 0)
              pstmtRUSUChild.setString(15, null)
              pstmtRUSUChild.setFloat(16, 0)
              pstmtRUSUChild.setFloat(17, 0)
              pstmtRUSUChild.setFloat(18, 0)
              pstmtRUSUChild.setFloat(19, 0)
              pstmtRUSUChild.execute()
                      }
          case _ => /*nothing */
          } // end of recored check match 
    
         } // end of outer case 
        }
       })
      }
        
      case false =>{
     
      dcLevelStores.isEmpty match {
        case true => log.debug("")
        case false => {
          /*insert into header table zb_bestellung*/
          val projVLID = getProjectVlXdId(artEnty.projID, con)
          
          var isExcuteHeadIns = false
          var isExcuteDistIns = false
          var isExcuteDistUpd = false
          var isExcuteDELtoADD = false

          tidLief = -1
          pstmtHead = con.prepareStatement(query4DistHeaderIns)
          /*check the RUSU record in the zb_bestellung table ,if not exists then insert the record */
          if (tidLief == -1) {
            tidLief = getExistingTID(RUSU_TYP, dc._1, artEnty.preordID,artEnty.projID, projVLID, 0,supplierInfo.suppNO, DateUtil.toSqlDate(DateUtil.today), DateUtil.toSqlDate(delDateEnty.delDayStore), con)
          }
          tidLief match {
            case -1 => {
              tidLief = getTID(con)
              val ordNbr = genRUSHOrderNumber(con)
              pstmtHead.setLong(1, tidLief)
              pstmtHead.setLong(2, ordNbr)
              pstmtHead.setString(3, RUSU_TYP)
              pstmtHead.setDate(4, DateUtil.toSqlDate(DateUtil.today))
              pstmtHead.setDate(5, DateUtil.toSqlDate(delDateEnty.delDayStore))
              pstmtHead.setInt(6, supplierInfo.suppNO)
              pstmtHead.setInt(7, dc._1)
              pstmtHead.setObject(8, null)
              pstmtHead.setString(9, STATUS_NEW)
              pstmtHead.setString(10, null)
              pstmtHead.setLong(11, artEnty.projID)
              pstmtHead.setObject(12, null)
              pstmtHead.setObject(13, null)
              pstmtHead.setObject(14, RootApp.vl_HierLfd)
              pstmtHead.setString(15, FAX_STATUS)
              pstmtHead.setString(16, RootAppConstants.PREORDER)
              pstmtHead.setTimestamp(17, DateUtil.utilDateToSqlTimestamp(new Date()))
              pstmtHead.setString(18, userName)
              pstmtHead.setTimestamp(19, DateUtil.utilDateToSqlTimestamp(new Date()))
              pstmtHead.setInt(20, filterEnty.eksg)
              pstmtHead.setInt(21, artEnty.preordID)
              pstmtHead.execute()
            }
            case _ => /*nothing */
          } // end of match 

          /* insert record into child table zb_lief_bestellung for price information */
          isArticleExistInLiefBestellung(tidLief, artEnty.proArtId, con) match {
            /*If record not existing in zb_lief_bestellung table then insert record with price info */
            case -1 => {
              pstmtRUSUChild = con.prepareStatement(query4RUSUChildTab)
              pstmtRUSUChild.setLong(1, tidLief)
              pstmtRUSUChild.setLong(2, artEnty.artNo)
              pstmtRUSUChild.setLong(3, artEnty.varNo)
              pstmtRUSUChild.setLong(4, artEnty.gebi)
              pstmtRUSUChild.setLong(5, artEnty.subSysNr)

              /*if (artEnt.ufmOrdPrice == 0f) pstmtRUSUChild.setObject(6, null)
              else pstmtRUSUChild.setFloat(6, artEnt.ufmOrdPrice)*/
              pstmtRUSUChild.setFloat(6, supplierInfo.price)

              pstmtRUSUChild.setString(7, RootAppConstants.PREORDER)
              pstmtRUSUChild.setTimestamp(8, DateUtil.utilDateToSqlTimestamp(new Date()))
              pstmtRUSUChild.setString(9, userName)
              pstmtRUSUChild.setTimestamp(10, DateUtil.utilDateToSqlTimestamp(new Date()))
              pstmtRUSUChild.setInt(11, artEnty.proArtId)
              pstmtRUSUChild.setFloat(12, 0)
              pstmtRUSUChild.setFloat(13, 0)
              pstmtRUSUChild.setInt(14, 0)
              pstmtRUSUChild.setString(15, "")
              pstmtRUSUChild.setFloat(16, 0)
              pstmtRUSUChild.setFloat(17, 0)
              pstmtRUSUChild.setFloat(18, 0)
              pstmtRUSUChild.setFloat(19, 0)
              pstmtRUSUChild.execute()
            }
             case _ => /*nothing */
        
          } // end of recored check match 

          
        } // end of outer case 
      }
        }// end of ouer match 
      
      }
          if (pstmtHead != null) pstmtHead.clearParameters()
      
          /*insert into child  table zb_bkz_verteilung*/
          pstmtRUSTChild = con.prepareStatement(query4RUSTChildTab)
          updateBbxdDistRecord = con.prepareStatement(updateStocBBXDDistQuery)
              
        
          log.debug(" query4DistHeaderIns=> " + query4DistHeaderIns)
          log.debug(" ================================== ")
          log.debug(" query4RUSTChildTab=> " + query4RUSTChildTab)
          log.debug(" ================================== ")
        
          dcLevelStores.foreach(stEle => {
           if(paxdSupList.contains(supplierInfo.suppNO) || artEnty.flowType.equalsIgnoreCase("BBXDDSD"))
           {
             tidLief=stEle.tid_lief
           }
            var tid = getExistingTID(ordTyp, dc._1, 0, 0, projVLID, stEle.hier_lfd.toInt,supplierInfo.suppNO, DateUtil.toSqlDate(DateUtil.today), DateUtil.toSqlDate(delDateEnty.delDayStore), con)
            var soNr = 0l
            /*filter.get.isNewDist match {
              get the existing sales order number for the store (store hier_lfd ) and for the same delday
              case false => soNr = getExistingSoNr(stEle.hier_lfd, projVLID, filter.get.dcNo.toInt, DateUtil.toSqlDate(artEnt.distDelDay), DateUtil.toSqlDate(artEnt.distOrdDay), ordTyp, con)
              case _ => Nothing to do 
            }*/ // end of match 

            tid match {
              case -1 => {
                tid = getTID(con);
                pstmtHead.setLong(1, tid)
                pstmtHead.setObject(2, null)
                pstmtHead.setString(3, ordTyp)
                pstmtHead.setDate(4, DateUtil.toSqlDate(DateUtil.today))
                pstmtHead.setDate(5, DateUtil.toSqlDate(delDateEnty.delDayStore))
                pstmtHead.setObject(6, null)
                pstmtHead.setInt(7, dc._1)
                pstmtHead.setString(8, STATUS_INITIAL)
                pstmtHead.setObject(9, null)
                pstmtHead.setObject(10, null)
                pstmtHead.setObject(11, null)
                pstmtHead.setInt(12, projVLID)
                pstmtHead.setInt(13, stEle.hier_lfd)
                pstmtHead.setObject(14, RootApp.vl_HierLfd)
                pstmtHead.setObject(15, FAX_STATUS) 
                pstmtHead.setString(16, RootAppConstants.PREORDER)
                pstmtHead.setTimestamp(17, DateUtil.utilDateToSqlTimestamp(new Date()))
                pstmtHead.setString(18, userName)
                pstmtHead.setTimestamp(19, DateUtil.utilDateToSqlTimestamp(new Date()))
                pstmtHead.setInt(20, filterEnty.eksg)
                pstmtHead.setInt(21, 0)
                pstmtHead.addBatch()
                isExcuteHeadIns = true
              }
              case _ => /*nothing */
            } // end of match 

            /*check the distribution record already exists */
            val isStRecExist = isStoreRecExistInDist(tid, tidLief, artEnty.proArtId, con)
            var qtyBbxdDistAdded=0f
             qtyBbxdDistAdded =stEle.storeQty+isStRecExist._2
            isStRecExist._1 match {
              /* if record exist then update record in zb_bkz_verteilung table */
              case true => {
                 updateBbxdDistRecord.setFloat(1, qtyBbxdDistAdded) // quantity update 
                updateBbxdDistRecord.setFloat(2, qtyBbxdDistAdded)
              
                /* To set the maintenance fields */
                updateBbxdDistRecord.setString(3, userName)
                updateBbxdDistRecord.setTimestamp(4, DateUtil.utilDateToSqlTimestamp(new Date()))
                updateBbxdDistRecord.setInt(5, artEnty.proArtId)
                updateBbxdDistRecord.setLong(6, tid)

                updateBbxdDistRecord.setLong(7, tidLief)

                /* To execute the query to update a record*/
                updateBbxdDistRecord.addBatch()
                isExcuteupdateBbxdDistRecord= true
              }

              /*  insert distribution into zb_bkz_verteilung table */
              case _ => {
                pstmtRUSTChild.setLong(1, tid)
                pstmtRUSTChild.setLong(2, tidLief)
                pstmtRUSTChild.setInt(3, artEnty.artNo)
                pstmtRUSTChild.setInt(4, artEnty.varNo)
                pstmtRUSTChild.setInt(5, artEnty.gebi)
                pstmtRUSTChild.setInt(6, artEnty.subSysNr)
                pstmtRUSTChild.setFloat(7, stEle.storeQty)
                pstmtRUSTChild.setFloat(8, stEle.storeQty)
                pstmtRUSTChild.setFloat(9, 0)
                pstmtRUSTChild.setFloat(10, 0)
                pstmtRUSTChild.setFloat(11, 0)

                if (stEle.storeQty > 0f) pstmtRUSTChild.setLong(12, soNr) // MARKT_BESTELL_NR_1
                else pstmtRUSTChild.setLong(12, 0) // MARKT_BESTELL_NR_1
                pstmtRUSTChild.setLong(13, 0) // MARKT_BESTELL_NR_2
                pstmtRUSTChild.setLong(14, 0) // MARKT_BESTELL_NR_3
                pstmtRUSTChild.setLong(15, 0) // MARKT_BESTELL_NR_4

                pstmtRUSTChild.setFloat(16, artEnty.dcMoqMap.get(dc._1).get._1)
                pstmtRUSTChild.setInt(17, if (artEnty.dcMoqMap.get(dc._1).get._2) 1 else 0)

                pstmtRUSTChild.setObject(18, null) // zb_bkz_verteilung.status
                pstmtRUSTChild.setString(19, STATUS_NEW) // zb_bkz_verteilung.STATUS_EXPORT_STORE
                pstmtRUSTChild.setString(20, STATUS_NEW) //zb_bkz_verteilung.STATUS_EXPORT_MDLS 

                pstmtRUSTChild.setString(21, RootAppConstants.PREORDER)
                pstmtRUSTChild.setTimestamp(22, DateUtil.utilDateToSqlTimestamp(new Date()))
                pstmtRUSTChild.setString(23, userName)
                pstmtRUSTChild.setTimestamp(24, DateUtil.utilDateToSqlTimestamp(new Date()))
                pstmtRUSTChild.setInt(25, artEnty.proArtId)
                pstmtRUSTChild.addBatch()
                isExcuteDistIns = true
              } // end of case 
            } // end of isStRecExist match  
          }) // end of store loop 


          /*executing the batch */
          if (isExcuteHeadIns) pstmtHead.executeBatch()
          if (isExcuteDistIns) pstmtRUSTChild.executeBatch()
          if (isExcuteupdateBbxdDistRecord) updateBbxdDistRecord.executeBatch()
          
          

          // log.debug(" OMXDCUDGlue() doSave => article Add/upd  successfully done .. for artNr[ " + artEnt.art + "]")
    })
  })
  
          }
    catch {
      case sqlE: SQLException => {
        log.error("InsertIntoTransitionTableBBXD() SQL operation is failed:" ,sqlE)
        result = -1
        con.rollback()
        throw sqlE
      }
      case e: Throwable => {
        log.error("InsertIntoTransitionTableBBXD() operation is failed:" ,e)
        result = -1
        con.rollback()
        throw e
      }
    } finally {
       if(con!=null) con.close()
      if (pstmtHead != null) pstmtHead.close(); if (pstmtRUSTChild != null) pstmtRUSTChild.close()
      if (pstmtRUSUChild != null) pstmtRUSUChild.close()
      if (updateBbxdDistRecord !=null) updateBbxdDistRecord.close()
      
    }
    result
          
}

  def insertDSDRecords(delDateEnty: PreOrderDelDatePeriodInfo, strEnty: PreOrderStoreInfo, artEnty: PreOrderArticleInfo, filterEnty: PreOrderSelFilterEntity, userId: String): Int = {
    var result = 0
    var insertParentQuery: String = ""
    var pstmt: PreparedStatement = null
    var childParentQuery: String = ""
    var pchildstmt: PreparedStatement = null
    var updDSDArtPstmt: PreparedStatement = null
    var distGlue =new PreOrderDistributionGlue()

    var con: Connection = null
    var userName = ""
    if (userId.length() > 12) userName = userId.substring(0, 12)

    var TID = -1L
    var ordNr = -1L

    try {
      con = RootApp.datasource.getConnection()
      val projVLID = getProjectVlXdId(artEnty.projID, con)
      val ordNrandTid = getDSDOrdNrAndTid(strEnty.dc, strEnty.hier_lfd, artEnty.preordID, delDateEnty.delDayStore, artEnty.projID.toLong, con)
      var isOrdExist = false
      ordNrandTid._1 match {
        case true => ordNr = ordNrandTid._2; TID = ordNrandTid._3; isOrdExist = true;
        case false => {
          /** Get the required insert query to insert records in zb_t_markt_best_temp_xd */
          insertParentQuery = getInsertParentQuery
          log.debug(" insertParentRecords=> Proj Id:" + artEnty.projID + " Store no: " + strEnty.hier_lfd + " DelDay " + delDateEnty.delDayStore + " supplier" + strEnty.dc + "")
          pstmt = con.prepareStatement(insertParentQuery)
          log.debug(" parentQuery:" + insertParentQuery)
          /** Get the TID  from the sequence  */
          TID = getTID(con)
          /** Get the Order Number  from the sequence  */
          //ordNr = getOrdNr(con) exportDsdOrderNum
         ordNr= distGlue.exportDsdOrderNum(strEnty.hier_lfd,filterEnty.puar,strEnty.dc,artEnty.projID,delDateEnty.delDayStore, con)
         var recordInfo = isExportedDsdOrder(ordNr, con)
         while(recordInfo._3 >0)
         {
          ordNr= distGlue.exportDsdOrderNum(strEnty.hier_lfd,filterEnty.puar,strEnty.dc,artEnty.projID,delDateEnty.delDayStore, con)
         recordInfo = isExportedDsdOrder(ordNr, con)
         }
         pstmt.setLong(1, TID) //tid
          pstmt.setLong(2, ordNr) //bestell_nr
          pstmt.setString(3, "DSD") //bestell_typ
          pstmt.setDate(4, DateUtil.toSqlDate()) //bestell_dat
          pstmt.setDate(5, DateUtil.toSqlDate(delDateEnty.delDayStore)) //liefer_dat 
          pstmt.setInt(6, strEnty.dc) //lief_nr
          pstmt.setString(7, "NEW") //bestell_status
          pstmt.setInt(8, filterEnty.eksg) //eksg_xd_id
          pstmt.setInt(9, strEnty.hier_lfd) //store hier_lfd
          pstmt.setInt(10, projVLID) //vl hier_lfd
          //pstmt.setString(11, RootAppConstants.Fax_NEW) //fax_status
          /** To set the maintenance fields */
          pstmt.setString(11, RootAppConstants.PREORDER) //erst_pers_nr
          // pstmt.setTimestamp(13, DateUtil.utilDateToSqlTimestamp(new Date())) //erst_dat
          pstmt.setString(12, userName) //aend_pers_nr
          pstmt.setTimestamp(13, DateUtil.utilDateToSqlTimestamp(new Date())) //letz_aend_dat
         // pstmt.setInt(14, strEnty.dc) //(to differentiate between various dcs for DSD orders) - SA
          pstmt.setString(14, "")
          pstmt.setLong(15, artEnty.preordID)
          pstmt.setInt(16, artEnty.projID)
          pstmt.setInt(17, 1)
          /** To execute the query to update a record*/
          result = pstmt.executeUpdate()

        }
      }

      childParentQuery = getInsertChildQuery
      pchildstmt = con.prepareStatement(childParentQuery)
      updDSDArtPstmt = con.prepareStatement(updateDSDQuery)
      log.debug(" child Query:" + childParentQuery)

      val isArtRecExists = isDSDRecExists(TID: Long, ordNr: Long, artEnty.artNo, artEnty.varNo, artEnty.gebi, con)
      
      var updatedQty =0f
      updatedQty=strEnty.storeQty + isArtRecExists._2
     // val l_ek_preis_eur := zb450k01.get_bubp_price(pi_liefer_dat, pi_bestell_dat, pi_proj_art_xd_id, l_lief_nr);
       val bewBubpPrice =distGlue.getBUBPPrice(artEnty.avg, strEnty.dc, delDateEnty.delDayStore, DateUtil.today, delDateEnty.delDayStore, con)

      isArtRecExists._1 match {
        case true => {
            /*
           * Updating the order qty and price
           */
            updDSDArtPstmt.setFloat(1, updatedQty) // quantity update 
            updDSDArtPstmt.setNull(2, Types.NUMERIC)
            /*if (supplierInfo.price == 0f) updArtPstmt.setNull(2, Types.NUMERIC)
            else updArtPstmt.setDouble(2, (supplierInfo.price).toDouble) // price update
*/
            /* To set the maintenance fields */
            updDSDArtPstmt.setString(3, userName)
            updDSDArtPstmt.setTimestamp(4, DateUtil.utilDateToSqlTimestamp(new Date()))

            /*
           * where Clause 
           */
            updDSDArtPstmt.setInt(5, artEnty.artNo)
            updDSDArtPstmt.setInt(6, artEnty.varNo)
            updDSDArtPstmt.setInt(7, artEnty.gebi)
            updDSDArtPstmt.setLong(8, TID)

            /* To execute the query to update a record*/
            result = updDSDArtPstmt.executeUpdate()
          
        }
        case false => {
          pchildstmt.setLong(1, TID) //tid
          pchildstmt.setLong(2, ordNr) //bestell_nr
          pchildstmt.setString(3, "DSD") //bestell_typ
          pchildstmt.setInt(4, artEnty.artNo) //article no
          pchildstmt.setInt(5, artEnty.varNo) //var no 
          pchildstmt.setInt(6, artEnty.gebi) //gebi no
          pchildstmt.setFloat(7, strEnty.storeQty) //soll menge
          pchildstmt.setFloat(8, bewBubpPrice) //price in Eur
          pchildstmt.setFloat(9, bewBubpPrice) //price
          /** To set the maintenance fields */
          pchildstmt.setString(10, RootAppConstants.PREORDER) //erst_pers_nr
          //pstmt.setTimestamp(13, DateUtil.utilDateToSqlTimestamp(new Date())) //erst_dat
          pchildstmt.setString(11, userName) //aend_pers_nr
          pchildstmt.setTimestamp(12, DateUtil.utilDateToSqlTimestamp(new Date())) //letz_aend_dat
          pchildstmt.setInt(13, artEnty.proArtId) //projektartikel_xd_id
          pchildstmt.setInt(14, artEnty.subSysNr) //subsysNr
          /**Insert TID to differentiate the SA DSD order and normal DSD order*/
          pchildstmt.setString(15, "")
          pchildstmt.setFloat(16, 0) //mrp
          pchildstmt.setFloat(17, 0) //vat
          pchildstmt.setInt(18, 0)
          pchildstmt.setString(19, "")
          pchildstmt.setFloat(20, 0)
          pchildstmt.setFloat(21, 0)
          pchildstmt.setFloat(22, 0)
          pchildstmt.setFloat(23, 0)
           /** To execute the query to update a record*/
          result = pchildstmt.executeUpdate()

        }
      }

    } catch {
      case sqlE: SQLException => {
        log.error("insertDSDRecords is failed:", sqlE)
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("insertDSDRecords is failed:", e)
        result = -1
        throw e
      }
    } finally {
      /* do finally operations */
      if (con != null) con.close()

    } //end of try
    result
  }
  
   /*method to update Child Record in the multisuppliers detail table*/
  
  def updatePreOrderdelDateExportStattus(preOrdDelDayId:Int,preOrdAvgId:Int, userId: String): Int = {
    var result = 0
    var pstmt: PreparedStatement = null
    var con:Connection =null
   try {
      con = RootApp.datasource.getConnection()
      pstmt = con.prepareStatement("update zb_pre_order_avg_deldays set is_exported =1 where preord_dd_id=? and preord_avg_id=? ")
         pstmt.setInt(1, preOrdDelDayId) 
          pstmt.setInt(2, preOrdAvgId) 
        /** To set the auditing fields */
       
      pstmt.executeUpdate()
      log.debug(" updatePreOrderdelDateExportStattus successfully done ")
    } catch {
      case sqlE: SQLException => {
        log.error("updatePreOrderdelDateExportStattus() SQL operation is failed:", sqlE)
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("updatePreOrderdelDateExportStattus() operation is failed:", e)
        result = -1
        throw e
      }
    } finally {
      /** do finally operations */
      if (pstmt != null) pstmt.close()
      if(con!=null) con.close()
    } //end of try

    result
  } //end of updateChildRecordSuppEnty
  
  
  
  
  /* To check article is exist in zb_lief_bestellung. returns true if exist otherwise false */
  def isArticleExistInLiefBestellung(tid: Long, projArtXdId: Int, con: Connection): Long = {
    var result: Long = -1
    var pstmt: PreparedStatement = null
    try {
      log.debug(" sqlToFetchExistingTID=> " + sqlToChkExistArt)
      pstmt = con.prepareStatement(sqlToChkExistArt)
      pstmt.setLong(1, tid)
      pstmt.setInt(2, projArtXdId)
      var rs = pstmt.executeQuery()
      while (rs.next()) {
        result = rs.getLong(1)
      }
      if (rs != null) rs.close()

    } catch {
      case sqlE: SQLException => {
        log.error(" OMXDCUDGlue() => getExistingTID ()  Getting  tid  failed  :" ,sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("OMXDCUDGlue() =>  getExistingTID ()  Getting  tid failed :" ,e)
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close()
    }
    result
  } // end of isArticleExistInLiefBestellung
    /**
   * This method creates RUSH order number
   */
  def genRUSHOrderNumber(con: Connection): Long = {
    var orderNr = 0L
    var stmt: Statement = null
    try {
      stmt = con.createStatement()
      val rs = stmt.executeQuery(rushOrderQuery);
      while (rs.next()) {
        orderNr = rs.getLong(1)
      }
      if (orderNr != 0) {
        orderNr = orderNr.+(getOrdAdditionalInfo(con));
        log.debug(" Generated Order number " + orderNr)
      }
    } catch {
      case e: Exception => {
        log.error("Could not able create RUSH order from unique sequence")
        val now = new Date();
        val uniqueDate = new SimpleDateFormat("yyyyMMWDDD");
        val uniqueTime = new SimpleDateFormat("HHmmssSSS");
        var orderNr = new BigInteger(uniqueDate.format(now)).add(new BigInteger(uniqueTime.format(now)));
        orderNr.longValue()
      }
    }
    orderNr
  }
  
  /* To check store dist record  exist in zb_bkz_verteilung. returns true if exist otherwise false */
  def isStoreRecExistInDist(tid: Long, tidLief: Long, projArtId: Int, con: Connection): (Boolean,Int) = {
    var result: Boolean = false
    var qty:Int =0
    var pstmt: PreparedStatement = null
    try {
      log.debug(" isStoreRecExistInDist()=>  qry4StoreExistInDist=> " + qry4StoreExistInDist)
      pstmt = con.prepareStatement(qry4StoreExistInDist)
      pstmt.setLong(1, tid)
      pstmt.setLong(2, tidLief)
      pstmt.setInt(3, projArtId)
      var rs = pstmt.executeQuery()
      while (rs.next()) {
         qty = rs.getInt("qty")
        if (qty != 0) result = true
      }
      if (rs != null) rs.close()

    } catch {
      case sqlE: SQLException => {
        log.error(" OMXDCUDGlue() => isStoreRecExistInDist ()    failed  :" ,sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("OMXDCUDGlue() =>  isStoreRecExistInDist ()   failed :" ,e)
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close()
    }
    (result,qty)
  } // end of isStoreRecExistInDist  
  
  /* To check store push through dist record  exist in zb_bkz_verteilung. returns true if exist otherwise false */
  def isPushThroughRecExistInDist(tid: Long, projArtId: Int, con: Connection): (Boolean,Int) = {
    var result: Boolean = false
    var qty:Int =0
    var pstmt: PreparedStatement = null
    try {
      log.debug(" isPushThroughRecExistInDist()=>  qry4PushThroughStoreExistInDist=> " + qry4PushThroughStoreExistInDist)
      log.info("isPushThroughRecExistInDist ------>")
      pstmt = con.prepareStatement(qry4PushThroughStoreExistInDist)
      pstmt.setLong(1, tid)
      
      pstmt.setInt(2, projArtId)
      var rs = pstmt.executeQuery()
      while (rs.next()) {
         qty = rs.getInt("qty")
        if (qty != 0) result = true
      }
      if (rs != null) rs.close()

    } catch {
      case sqlE: SQLException => {
        log.error(" OMXDCUDGlue() => isPushThroughRecExistInDist ()    failed  :" ,sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("OMXDCUDGlue() =>  isPushThroughRecExistInDist ()   failed :" ,e)
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close()
    }
    (result,qty)
  } // end of isPushThroughRecExistInDist  
  
  
  /* get the existing tid for the supplier and store */
  def getExistingTID(bestllTyp: String, dc:Int, preOrdID:Int,projektXdId: Long, projVLID: Int, stHierLfd: Int,suppNo: Int = 0, ordDate: Date, deliveryDate: Date, con: Connection): Long = {
    var result: Long = -1
    var pstmt: PreparedStatement = null
    var finalQuery = ""
    try {
      
      if (bestllTyp == BBSU_TYP || bestllTyp == RUSU_TYP) {
        finalQuery = sqlToFetchExistingTID + checkProjektXdId(projektXdId)
        finalQuery = finalQuery + " " + checkSupplier(suppNo) +  " and markt_bestell_xd_id = ?"
      }
      if (bestllTyp == RUST_TYP || bestllTyp == BBST_TYP || bestllTyp == PRED_TYP || bestllTyp == STAS_TYP) {
        finalQuery = sqlToFetchExistingTIDFORStore + checkProjektVL(projVLID)
        finalQuery = finalQuery + " " + checkHierLfd(stHierLfd) 
      }

      pstmt = con.prepareStatement(finalQuery)
      pstmt.setString(1, bestllTyp)
      pstmt.setDate(2, DateUtil.toSqlDateSync(ordDate)) // distribution order day
      pstmt.setDate(3, DateUtil.toSqlDateSync(deliveryDate)) // distribution delivery day
      pstmt.setInt(4, dc)
      if(preOrdID!=0)pstmt.setInt(5, preOrdID)
      
      val rs = pstmt.executeQuery()
      while (rs.next()) {
        result = rs.getLong("tid")
      }
      if (rs != null) rs.close()
    } catch {
      case sqlE: SQLException => {
        log.error(" OMXDCUDGlue() => getExistingTID ()  Getting  tid  failed  :" ,sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("OMXDCUDGlue() =>  getExistingTID ()  Getting  tid failed :" ,e)
        throw e
      }
    } finally {

      if (pstmt != null) pstmt.close()
    }
    result
  }
  
  /**
   * To get the ordNr and  Tid    for the existing orders key
   */
  def getOrdNrAndTid(suppNo:Int,dcNr:Int,preOrdId:Int,delDay:Date,projID:Long, con: Connection, pstmt: PreparedStatement): (Boolean, Long, Long) = {
    var TID = -1L
    var ordNr = -1L
    var isOrdExist = false
    try {

      pstmt.setInt(1, suppNo) // lief_nr
      pstmt.setInt(2, dcNr) //lager_lief_nr
      pstmt.setDate(3, DateUtil.toSqlDate(delDay)) //liefer_dat
      pstmt.setLong(4, projID) //projekt_xd_id
      pstmt.setInt(5, preOrdId)
      val rs = pstmt.executeQuery()
      while (rs.next()) {
        ordNr = rs.getLong("ordNr")
        TID = rs.getLong("tid")
        isOrdExist = true
      } //end of while      
      if (rs != null) rs.close()
    } catch {
      case e: Exception =>
        log.error("getOrdNrAndTid is failed", e)
        throw e
    }
    (isOrdExist, ordNr, TID)
  } //end of getOrdNrAndTid
  
  /**
   * To get the ordNr and  Tid    for the existing orders key
   */
  def getDSDOrdNrAndTid(suppNo:Int,strHlfd:Int,preOrdId:Int,delDay:Date,projID:Long, con: Connection): (Boolean, Long, Long) = {
    var TID = -1L
    var ordNr = -1L
    var isOrdExist = false
    var ordNrTidPstmt: PreparedStatement = null
    try {
      ordNrTidPstmt = con.prepareStatement(dsdOrderCheck)
      
      ordNrTidPstmt.setDate(1, DateUtil.toSqlDate(delDay)) //liefer_dat
      ordNrTidPstmt.setLong(2, projID) // lief_nr
      ordNrTidPstmt.setInt(3, suppNo) //lager_lief_nr
      ordNrTidPstmt.setInt(4, strHlfd) //projekt_xd_id
      ordNrTidPstmt.setInt(5, preOrdId)
      val rs = ordNrTidPstmt.executeQuery()
      while (rs.next()) {
        ordNr = rs.getLong("orderNum")
        TID = rs.getLong("tid")
        isOrdExist = true
      } //end of while      
      if (rs != null) rs.close()
    } catch {
      case e: Exception =>
        log.error("getOrdNrAndTid is failed", e)
        throw e
    }
    finally {
      if (ordNrTidPstmt != null) ordNrTidPstmt.close()
    } 
    (isOrdExist, ordNr, TID)
  } //end of getOrdNrAndTid
  
  
  
   /**
   * This method returns order additional Information.
   */
  def getOrdAdditionalInfo(con: Connection): Long = {
    var addVal = 0L
    var stmt: Statement = null;
    try {
      stmt = con.createStatement()
      val rs = stmt.executeQuery(rushOrdAddtnalInfo)
      while (rs.next()) {
        addVal = rs.getLong(1)
      }
      addVal = addVal.-(1)
    } catch {
      case e: Exception => {
        log.error("Has some technical problem in getting order addtional information")
      }
    }
    addVal

  }

  /*
  * check if record exist for the tid,ordNr,art,var and gebi combination in zb_lief_bestellung
  */
  def isRecExists(parentTID: Long, ordId: Long, art:Int,variant:Int,gebi:Int, con: Connection): (Boolean,Int) = {
    var result = false;
    var Qty =0
    var pstmt: PreparedStatement = null
    try {
      if (con != null) {
        pstmt = con.prepareStatement(isRecExistQuery)
        pstmt.setLong(1, parentTID)
        pstmt.setLong(2, ordId)
        pstmt.setInt(3, art)
        pstmt.setInt(4, variant)
        pstmt.setInt(5, gebi)

        var rs = pstmt.executeQuery()
        while (rs.next()) {
          Qty = rs.getInt("Qty")
          if (Qty > 0) result = true
        } //end of while  
        if (rs != null) rs.close()
      }
    } catch {
      case sqlE: SQLException => {
        log.error("isRecExists is failed:", sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("isRecExists is failed:", e)
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close()
    } //end of try
    (result,Qty)
  } //end of isRecExists
  
  
   /*
  * check if record exist for the tid,ordNr,art,var and gebi combination in zb_lief_bestellung
  */
  def isDSDRecExists(parentTID: Long, ordId: Long, art:Int,variant:Int,gebi:Int, con: Connection): (Boolean,Int) = {
    var result = false;
    var Qty =0
    var pstmt: PreparedStatement = null
    try {
      if (con != null) {
        pstmt = con.prepareStatement(isDSDRecExistQuery)
        pstmt.setLong(1, parentTID)
        pstmt.setLong(2, ordId)
        pstmt.setInt(3, art)
        pstmt.setInt(4, variant)
        pstmt.setInt(5, gebi)

        var rs = pstmt.executeQuery()
        while (rs.next()) {
          Qty = rs.getInt("Qty")
          if (Qty > 0) result = true
        } //end of while  
        if (rs != null) rs.close()
      }
    } catch {
      case sqlE: SQLException => {
        log.error("isDSDRecExists is failed:", sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("isDSDRecExists is failed:", e)
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close()
    } //end of try
    (result,Qty)
  } //end of isDSDRecExists
  
  
  def getExistingTIDPAXD(bestllTyp: String, dc:Int, preOrdID:Int, projektXdId: Long, projVLID: Int,suppNo: Int, stHierLfd: Int, ordDate: Date, deliveryDate: Date, con: Connection): Long = {
    var result: Long = -1
    var pstmt: PreparedStatement = null
    var finalQuery = ""
    var supNo=0
    try {
      
       if (bestllTyp == BBSU_TYP || bestllTyp == RUSU_TYP) {
         supNo=suppNo
         finalQuery = sqlToFetchExistingTID + checkProjektXdId(projektXdId)
         finalQuery = finalQuery + " " + checkSupplier(suppNo)
         finalQuery = finalQuery + " " + checkHierLfd(stHierLfd) + " and markt_bestell_xd_id = ?"
      }
     
      
      pstmt = con.prepareStatement(finalQuery)
      pstmt.setString(1, bestllTyp)
      pstmt.setDate(2, DateUtil.toSqlDate(ordDate)) // distribution order day
      pstmt.setDate(3, DateUtil.toSqlDate(deliveryDate)) // distribution delivery day
      
      pstmt.setInt(4, dc)
      pstmt.setInt(5, preOrdID)
      
      
      log.debug(" final query=> " + finalQuery)
      val rs = pstmt.executeQuery()
      while (rs.next()) {
        result = rs.getLong("tid")
      }
      if (rs != null) rs.close()
    } catch {
      case sqlE: SQLException => {
        log.error(" OMXDCUDGlue() => getExistingTID ()  Getting  tid  failed  :" ,sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("OMXDCUDGlue() =>  getExistingTID ()  Getting  tid failed :" ,e)
        throw e
      }
    } finally {

      if (pstmt != null) pstmt.close()
    }
    result
  }
  
  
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
  
  
  
   def getSkuId(artNr:Int,varNr:Int,gebiNr:Int) = {
    val con = RootApp.datasource.getConnection()
    var stmt: CallableStatement = null
    var skuId = 0
    try {
       stmt = con.prepareCall("{? = call zb450k01.get_sku_vkGebiNr(?,?,?,?,?)}")
       val vlHierLfd = RootApp.vl_HierLfd
      
      //set out parameters
      stmt.registerOutParameter(1, java.sql.Types.INTEGER)
      //set Input parameters
      stmt.setInt(2, artNr)
      stmt.setInt(3,varNr)
      stmt.setInt(4,gebiNr)
      stmt.setInt(5,vlHierLfd)
      stmt.setDate(6, DateUtil.toSqlDate(DateUtil.today))
      
      // Execute the procedure call 
       stmt.execute()
       skuId = stmt.getInt(1)
      
     
    } catch {
      case ex: Exception => log.error("setSkuId for a given filter criteria is failed:", ex)
    } finally {
      if (con != null) con.close
      if (stmt != null) con.close
    }
    skuId
  }
  
  
   /**Any exported record existed or not */
 def isExportedDsdOrder(orderNo: Long, con: Connection): (Boolean, String, Int) = {
    val pStmt = con.prepareStatement(dsdExportedOrder)
    var rs: java.sql.ResultSet = null
    var status: String = null
    var tid = 0
    try {
      log.debug("isExistingDsdOrder:" + dsdExportedOrder)
      /** set the input values */
       pStmt.setLong(1, orderNo)
      rs = pStmt.executeQuery()
      while (rs.next()) {
        status = rs.getString("status")
        tid = rs.getInt("tid")
      } //end of while  
    } catch {
      case sqlE: SQLException => {
        log.error("isExistingDsdOrder()  failed:", sqlE)
        //throw sqlE
      }
      case e: Exception => {
        log.error("isExistingDsdOrder()  failed:", e)
        //throw e
      }
    } finally {
      if (pStmt != null) pStmt.close()
    } //end of finally
    val isExpStatus = if (status != null && status.equalsIgnoreCase(RootAppConstants.DSD_ORD_EXPORTED)) true else false
    tid = if (status != null && !status.equalsIgnoreCase(RootAppConstants.DSD_ORD_EXPORTED)) tid else { status = (RootAppConstants.DSD_ORD_OPEN); 0 }
    // status = if (status != null && !status.equalsIgnoreCase(RootAppConstants.DSD_ORD_EXPORTED)) status else RootAppConstants.DSD_ORD_OPEN
    //1.Exported record existed or not 2.status of the record 3.tid value
    (isExpStatus, status, tid)
  } //end of isExportedDsdOrder
  
  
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
        log.error(" OMXDCUDGlue() => getProjectVlXdId () Getting the project vl xd id failed for ga given proj xd id:" ,sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error(" OMXDCUDGlue() => getProjectVlXdId () Getting the project vl xd id failed for ga given proj xd id:" ,e)
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close()
    } //end of try
    result
  } //end of getProjectVlXdId  
  
  
  /**Get EksgId by using puar */
  def getEksgId(con: Connection, puar: Int): Int = {
    val pStmt = con.prepareStatement("select eksg_xd_id from zb_eksg_xd where eksg = ?")
    var rs: java.sql.ResultSet = null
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
        throw sqlE
      }
      case e: Exception => {
        log.error("getEksgId() operation is failed:" ,e)
        throw e
      }
    } finally {
      if (pStmt != null) pStmt.close()
      if (rs != null) rs.close()
    } //end of finally
    eksgId
  } //end of getEksgId
  
  
  
  /* To get the vk_sku_gebi_nr id by giving Store tid and avg  */
  /*def getSkuId(tid: Long,artEnty:StockAssignArticleEntity, con: Connection): Int = {
    var skuId: Int = -1
    var pstmt: PreparedStatement = null
    try {
      pstmt = con.prepareStatement("select vk_sku_gebi_nr from ZB_BKZ_VERTEILUNG where tid =? and art_nr =? and var=? and gebi_nr =? and vk_sku_gebi_nr is not null")
      pstmt.setLong(1, tid)
      pstmt.setInt(2, artEnty.artNo)
      pstmt.setInt(3, artEnty.varNo)
      pstmt.setInt(4, artEnty.bundleNo)
      
      val rs = pstmt.executeQuery()
      while (rs.next()) {
        skuId = rs.getInt("vk_sku_gebi_nr")
      } //end of while      
      if (rs != null) rs.close()
    } catch {
      case sqlE: SQLException => {
        log.error(" PushThrough() => getSkuId () Getting the SkuId failed for ga given tid:" ,sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error(" PushThrough() => getSkuId () Getting the SkuId failed for ga given tid id:" ,e)
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close()
    } //end of try
    skuId
  } */ //end of getSkuId 
  
  /*Generate sequence ID  for the table zb_bestellung table from the sequence  TID_SEQ  */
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
        log.error(" OMXDCUDGlue() => getTID() is failed:" ,sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("OMXDCUDGlue() => getTID() is failed:" ,e)
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close()
    } //end of try
    seq
  } //end of getTID 
  
  
   /**
   * To get the moq and factor of a given supplier and article
   * sqlToFetchMoqAndFactor
   */
  def getMoqAndFactor(suppNo: Int, artNo: Int, varNo: Int, bundNo: Int): List[(Float, Int)] = {
    var result = new ListBuffer[(Float, Int)]()

    val con = RootApp.datasource.getConnection()
    try {
      val pstmt = con.prepareStatement(sqlToFetchMoqAndFactor)
      pstmt.setInt(1, artNo)
      pstmt.setInt(2, varNo)
      pstmt.setInt(3, bundNo)
      pstmt.setInt(4, suppNo)

      /* Execute the query and get the result */
      val rs = pstmt.executeQuery()
      while (rs.next()) {
        result.append((rs.getFloat("miab_menge"), rs.getInt("vielf_kz")))
        //result.append(rs.getInt("vielf_kz"))
      } //end of while      
      if (rs != null) rs.close()
    } catch {
      case sqlE: SQLException => {
        log.error("getMoqAndFactor is failed:" ,sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("getMoqAndFactor is failed:" ,e)
        throw e
      }
    } finally {
      log.debug("Fetched MOQ and Factor for the given supplier:" + suppNo + ": " + result)
      if (con != null) con.close()
    } //end of try
    result.toList
  } //end of getMoqAndFactor
  
   /**
   * Generate new order number
   */
  def getOrdNr(con: Connection): Long = {
    var seq: Long = -1;
    var pstmt: PreparedStatement = null
    try {
      if (con != null) {
        pstmt = con.prepareStatement(newOrdNrQuery)
        var rs = pstmt.executeQuery()
        if (rs.next()) seq = rs.getLong("ordNr")
        if (rs != null) rs.close()
      }
    } catch {
      case sqlE: SQLException => {
        log.error("getOrdNr is failed:", sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("getOrdNr is failed:", e)
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close
    } //end of try
    seq
  } //end of getOrdNr
  
  def checkProjektXdId(projektXdId: Long) = "and zb.projekt_xd_id   = " + projektXdId
  def checkProjektVL(proVlId: Int) = "and zb.projekt_vl_xd_id   = " + proVlId
  def checkHierLfd(storeHierLfd: Int) = "and zb.hier_lfd   = " + storeHierLfd
  def checkSupplier(supplier: Int) = "and zb.lief_nr   = " + supplier
  
  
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

  
  
  /* Query to get the insert statement for stock distribution record */
  def getInsertDistributeQuery() = {
    var insertDistQuery = """
INSERT INTO ZB_BKZ_VERTEILUNG (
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
    ,VK_SKU_GEBI_NR
    ) VALUES (
     ? --TID       1
    ,? --TID_LIEF  2 
    ,? --ART_NR    3                    
    ,? --VAR       4                   
    ,? --GEBI_NR   5              
    ,? --SUBSYS_ART_NR  6                          
    ,? --SOLL_MENGE_1     (default 0) 7                      
    ,? --SOLL_MENGE_2     (default 0) 8                       
    ,? --SOLL_MENGE_3     (default 0) 9                       
    ,? --SOLL_MENGE_4     (default 0) 10                       
    ,? --AKT_MENGE_1   11                          
    ,? --AKT_MENGE_2   12                          
    ,? --AKT_MENGE_3   13                         
    ,? --AKT_MENGE_4   14                          
    ,? --LETZTE_GES_MENGE   15                        
    ,? --MARKT_BESTELL_POS_1   (default 0) 16  
    ,? --MARKT_BESTELL_POS_2   (default 0) 17 
    ,? --MARKT_BESTELL_POS_3   (default 0) 18
    ,? --MARKT_BESTELL_POS_4   (default 0) 19
    ,? --MARKT_BESTELL_NR_1    (default 0) 20  
    ,? --MARKT_BESTELL_NR_2    (default 0) 21 
    ,? --MARKT_BESTELL_NR_3    (default 0) 22 
    ,? --MARKT_BESTELL_NR_4    (default 0) 23      
    ,? --MIAB_MENGE         (Above selected value)  24    
    ,? --VIELFACH_KZ        (Above selected value)  25  
    ,? --GESPERRT           (default 0 )  26
    ,? --VERTEIL_KZ         (default 0)   27                
    ,null --STATUS                                 
    ,? -- EXPORT_NUMMER   (default is 1)           28     
    ,? -- STATUS_EXPORT_STORE (defualt is INITIAL) 29                   
    ,? -- STATUS_EXPORT_MDLS  (defualt is INITIAL) 30                    
    ,?    -- ERST_PERS_NR   31                         
    ,?    -- ERST_DAT       32                         
    ,?    -- AEND_PERS_NR   33                         
    ,?    -- LETZ_AEND_DAT  34                                   
    ,?    -- PROJEKTARTIKEL_XD_ID 35                                   
    ,?   --BESTELLUNG_ZUGEORDNET 36
    ,?   --VK_SKU_GEBI_NR  37
    )
"""
    insertDistQuery
  } //end of getInsertDistributeQuery
  
   def getInsertParentQuery: String = {
    var parentQuery = """
              insert into ZB_BESTELLUNG 
                (
              TID
              ,bestell_nr
              ,bestell_typ
              ,bestell_dat
              ,liefer_dat
              ,lief_nr
              ,bestell_status
              ,eksg_xd_id
              ,hier_lfd
              ,projekt_vl_xd_id
              ,fax_status
              ,erst_pers_nr
              ,erst_dat
              ,aend_pers_nr
              ,letz_aend_dat
               ,status
              ,MARKT_BESTELL_XD_ID
              ,projekt_xd_id
              ,erste_zweite_lief_kz
              )  
              values (
                  ?  --TID_seqid
                   ,?  --orderno
                           ,?  --order type'DSD'
                   ,?  --orderdate
                           ,?  --deliverydate
                   ,?  --supplierno
                   ,?  --status'IWO'
                   ,?  --puar_xd_id
                   ,?  --hierarcynumber
                   ,?  --projekt_vl_xd_id
                   ,'OPEN'  --fax status'OPEN'
                   ,?  --CreatedPerson
                   ,sysdate  --OrderCreationdate
                   ,?  --ModifiedPerson
                   ,?  --LastModifieddate
                   ,?
                   ,?
                   ,?  --projekt_xd_id
                   ,?  --erste_zweite_lief_kz
                     )
                        """

    parentQuery
  } //end of getInsertParentQuery

  def getInsertChildQuery: String = {
    var childQuery = """
            insert into zb_lief_bestellung
              (
              TID                     
              ,bestell_nr
              ,bestell_typ            
              ,art_nr
              ,var
              ,gebi_nr
              ,soll_menge       
              ,ek_preis_eur
              ,ek_preis           
              ,erst_pers_nr
              ,erst_dat           
              ,aend_pers_nr
              ,letz_aend_dat          
              ,projektartikel_xd_id
              ,subsys_art_nr
              ,markt_bestell_art_xd_id
              ,mrp 
              ,ststz  
              ,EK_MWST
              --markt_best_lief_xd_id 
              --markt_best_lief_art_xd_id
              ,HSN
              ,CGST
              ,SGST
              ,IGST
              ,CESS
              )
              values
                (
                ? ---TID_seqid
                ,?  ---orderno
                ,?  ---'DSD'
                ,?  ---articlenumber
                ,?  ---varnogebino
                ,?
                ,?  ---OrderQuanity
                ,?  ---priceineuros
                ,?  ---price
                ,?  ---CreatedPerson
                ,sysdate ---OrderCreationdate
                ,?  ---ModifiedPerson
                ,?  ---LastModifieddate
                ,?  ---Assortment Article ID
                ,?  ---SubsysNr
                ,?  --Markt_Bestell_ID(To be removed in redesign of Night Run) - SA
                ,?  ---mrp
                ,?  ---vat
                ,?  ---EK_MWST (vat indicator)
              --  ,?  ---markt_best_lief_xd_id_seqid
              --  ,?  ---markt_best_lief_art_xd_id_seqid 
                ,?  ---HSN
                ,?  --CGST
                ,?  ---SGST
                ,?  ---IGST
                ,?  ---CESS             
              )
      """

    childQuery
  } //end of getInsertChildQuery
  
  
  /*query to get the existing TID for the store of the same distribution delivery Day */
  val sqlToFetchExistingTID = """
      select tid 
      from  zb_bestellung zb
    where 1=1 
    and   zb.bestell_typ   = ?
    and   zb.bestell_status='NEW'
    and trunc(zb.bestell_dat) = trunc(?)
    and trunc(zb.liefer_dat)  = trunc(?)
    and zb.lager_lief_nr      = ?
    
    """
  /*query to get the existing TID for the store of the same distribution delivery Day */
  val sqlToFetchExistingTIDFORStore = """
      select tid 
      from  zb_bestellung zb
    where 1=1 
    and   zb.bestell_typ   = ?
    
    and trunc(zb.bestell_dat) = trunc(?)
    and trunc(zb.liefer_dat)  = trunc(?)
    and zb.lager_lief_nr      = ?
    
    """
  
  /*Query to get new RUSH order number */
  val rushOrderQuery = """
             SELECT HBJ_SEQ02.nextval FROM dual
      """
  /* Query to get the NEW ORDER NUMBER . the -1 is done to avoid any duplication from the legacy sequence generation. refer to : generateUniqueOrderNumber() */
  var newOrdNrQuery = "  select HBJ_SEQ02.nextval + (c02k01.C02P02_GET_PAR_N('ZB','BEST_NR_ADD', 99000000 )-1) ordNr from dual"

  
  
  /* query to get RUSH order additional information */
  val rushOrdAddtnalInfo = """
             select c02k01.C02P02_GET_PAR_N('ZB','BEST_NR_ADD', 99000000 ) MD_PLUS from dual """
  
   var isRecExistQuery: String = """
            select zlb.bestell_menge Qty from zb_lief_bestellung zlb
            where  zlb.tid        = ? 
            and    zlb.bestell_nr = ?
            and    zlb.art_nr     = ?
            and    zlb.var        = ?
            and    zlb.gebi_nr    = ?

        """
   
   var isDSDRecExistQuery: String = """
            select zlb.soll_menge Qty from zb_lief_bestellung zlb
            where  zlb.tid        = ? 
            and    zlb.bestell_nr = ?
            and    zlb.art_nr     = ?
            and    zlb.var        = ?
            and    zlb.gebi_nr    = ?

        """
    /* Query to get the Moq and Factor for a given supp and article */
  var sqlToFetchMoqAndFactor = """
select vielf_kz, miab_menge, lief_nr
from MA_HIER_VAR_EK_GEBI_LIEF_DT 
where art_nr = ?
and var = ?
and gebi_nr = ?
and lief_nr = ?
and trunc(sysdate) between gueltig_ab and gueltig_bis 
and (hier_lfd = 0 or hier_lfd in (select hier_lfd from zb_vl where kz_aktiv = 1))
"""
   
   
    

  /*query to get the existing TID for the store of the same distribution delivery Day */
  val sqlToChkExistArt = """
      select tid as tid 
      from  zb_lief_bestellung zb
    where 1=1 
    and   zb.tid   = ?
    and   zb.projektartikel_xd_id   = ?
    """

  /*query to check store record exists in distribution table*/
  val qry4StoreExistInDist = """
      select zbv.soll_menge_1 qty
      from  zb_bkz_verteilung zbv
    where 1=1 
    and   zbv.tid               = ?
    and   zbv.tid_lief          = ?
      and   zbv.projektartikel_xd_id    = ?
    """
  
   /*query to check store record exists in distribution table*/
  val qry4PushThroughStoreExistInDist = """
      select zbv.soll_menge_1 qty
      from  zb_bkz_verteilung zbv
    where 1=1 
    and   zbv.tid               = ?
    and   zbv.projektartikel_xd_id    = ?
    and zbv.akt_menge_1 >0
    and zbv.ERST_PERS_NR ='PUSH_THROUGH'
    """
  
   /* Query to insert a new PRED record into zb_bestellung. */
  val query4DistHeaderIns = """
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
                      LETZ_AEND_DAT ,
                    EKSG_XD_ID ,
                    markt_bestell_xd_id
                  ) values(
                   ?          --  TID          1
                    ,?      --  BESTELL_NR   2                                                        
                    ,?     --  BESTELL_TYP        3                                                 
                    ,?             --  BESTELL_DAT 4                                                       
                    ,?             --  LIEFER_DAT   5                                                       
                    ,1           --  ERSTE_ZWEITE_LIEF_KZ                                               
                    ,?          --  LIEF_NR    6                                                     
                    ,?             --  LAGER_LIEF_NR    7                                                  
                    ,?            --  STATUS     8                                                        
                    ,?          --  BESTELL_STATUS  9                                                   
                    ,?          --  BESTELL_ART   10
                  ,?          --  PROJEKT_XD_ID    11                                                     
                    ,?          --  PROJEKT_VL_XD_ID 12                                                       
                    ,?          --  HIER_LFD    (store id)   13                                           
                    ,?     --  HIER_LFD_VL     14                                                   
                    ,null       --  ZEITPUNKT_MARKT_IMPORT                                             
                    ,null       --  LIEFER_DAT_NAECHST                                                 
                    ,null       --  LIEF_DAT_NAECHST_MARKT_ABW                                         
                    ,?       --  FAX_STATUS           15                                              
                    ,null       --  KOMMENTAR                                                          
                    ,?          --  ERST_PERS_NR  16                                                      
                    ,?          --  ERST_DAT      17                                                       
                    ,?          --  AEND_PERS_NR  18                                                       
                    ,?          --  LETZ_AEND_DAT 19
                  ,?            --  EKSG_XD_ID   20
                  ,? )             --markt_bestell_xd_id 21
    
                        """
                        
  /**
   * Query to insert a new RUSH record into ZB_LIEF_BESTELLUNG.
   */
  val query4RUSUChildTab = """
            insert into ZB_LIEF_BESTELLUNG 
                        ( 
                        TID    
                        ,ART_NR                         
                        ,VAR                            
                        ,GEBI_NR
                            ,SUBSYS_ART_NR
                                                ,EK_PREIS_EUR
                                                ,ERST_PERS_NR
                        ,ERST_DAT                       
                        ,AEND_PERS_NR                   
                        ,LETZ_AEND_DAT                  
                        ,PROJEKTARTIKEL_XD_ID
                        ,mrp 
                        ,ststz  
                        ,EK_MWST
                        ,HSN
                        ,CGST
                        ,SGST
                        ,IGST
                        ,CESS
                        ) 
                    values (
                            ?             ----TID                       
                           ,?             ----ART_NR                         
                           ,?             ----VAR                            
                           ,?             ----GEBI_NR
                           ,?             ----SUBSYS_ART_NR
                           ,?             ----EK_PREIS_EUR
                           ,?             ----ERST_PERS_NR                   
                           ,?             ----ERST_DAT                       
                           ,?             ----AEND_PERS_NR                   
                           ,?             ----LETZ_AEND_DAT                  
                           ,?             ----PROJEKTARTIKEL_XD_ID
                           ,?             ----MRP
                           ,?             ----STSTZ
                           ,?             ----EK_MWST
                           ,?             ----HSN
                           ,?             ----CGST
                           ,?             ----SGST
                           ,?             ----IGST
                           ,?             ----CESS          
                        )
      """
  /**
   * Query to insert a new RUSH record into ZB_BKZ_VERTEILUNG.
   */
  val query4RUSTChildTab = """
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
                        ) 
                    values (
                            ?            ----TID    1                        
                           ,?             ----TID_LIEF   2                    
                           ,?             ----ART_NR     3                    
                           ,?             ----VAR       4                     
                           ,?             ----GEBI_NR    5                    
                           ,?             ----SUBSYS_ART_NR   6               
                           ,?            ----SOLL_MENGE_1                   
                           ,0             ----SOLL_MENGE_2                   
                           ,0             ----SOLL_MENGE_3                   
                           ,0             ----SOLL_MENGE_4                   
                           ,?              ----AKT_MENGE_1                    
                           ,?             ----AKT_MENGE_2                    
                           ,?             ----AKT_MENGE_3                    
                           ,?             ----AKT_MENGE_4   10                 
                           ,null          ----LETZTE_GES_MENGE               
                           ,0             ----MARKT_BESTELL_POS_1            
                           ,0             ----MARKT_BESTELL_POS_2            
                           ,0             ----MARKT_BESTELL_POS_3            
                           ,0             ----MARKT_BESTELL_POS_4            
                           ,?             ----MARKT_BESTELL_NR_1             
                           ,?             ----MARKT_BESTELL_NR_2             
                           ,?             ----MARKT_BESTELL_NR_3             
                           ,?             ----MARKT_BESTELL_NR_4             
                           ,?             ----MIAB_MENGE    11                 
                           ,?             ----VIELFACH_KZ    12                
                           ,0             ----GESPERRT                       
                           ,0             ----VERTEIL_KZ                     
                           ,?             ----STATUS                         
                           ,1             ----EXPORT_NUMMER  13                
                           ,?             ----STATUS_EXPORT_STORE  14          
                           ,?             ----STATUS_EXPORT_MDLS     15        
                           ,?             ----ERST_PERS_NR            16       
                           ,?             ----ERST_DAT                17       
                           ,?             ----AEND_PERS_NR            18       
                           ,?             ----LETZ_AEND_DAT            19      
                           ,?             ----PROJEKTARTIKEL_XD_ID  20
                           ,0             ----BESTELLUNG_ZUGEORDNET                           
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
  
   /*
   * This query used to check  for the existing orders with temp table.
   */
  var OrdNrTidQuery = """
          select bestell_nr  as ordNr
             ,tid         as tid
          from zb_bestellung 
          where  bestell_typ    ='STOC'
          and    bestell_status = 'NEW'
          and    lief_nr        = ?
          and    lager_lief_nr  = ?
          and    liefer_dat     = ?
          and    projekt_xd_id  = ?
          and    markt_bestell_xd_id =?
          
    """
  def getInsertZLBTabQuery: String = {
    var insertPredQuery = """
        insert into zb_lief_bestellung                                  
        (                                                               
        TID                            ,                                
        BESTELL_NR                     ,                                
        BESTELL_TYP                    ,                                
        ART_NR                         ,                                
        VAR                            ,                                
        GEBI_NR                        ,                                
        SUBSYS_ART_NR                  ,                                
        SOLL_MENGE                     ,                                
        BESTELL_MENGE                  ,                                
        EK_PREIS_EUR                   ,                                
        EK_PREIS_UKZ                   ,                                
        EK_PREIS                       ,                                
        LIEFER_MENGE                   ,                                
        ERST_PERS_NR                   ,                                
        ERST_DAT                       ,                                
        AEND_PERS_NR                   ,                                
        LETZ_AEND_DAT                  ,                                
        VERTEILTE_MENGE                ,                                
        ARTIKEL_STATUS                 ,                                
        PERS_NR_SPERR                  ,                                
        BESTELL_MENGE_LETZT            ,                                
        EK_PREIS_EUR_LETZT             ,                                
        VORBEST_XD_ID                  ,                                
        VORBEST_ART_XD_ID              ,                                
        PROJEKTARTIKEL_XD_ID           ,                                
        MARKT_BEST_LIEF_XD_ID          ,                                
        MARKT_BESTELL_ART_XD_ID        ,                                
        MARKT_BEST_LIEF_ART_XD_ID      ,                                
        MARKT_BESTELL_ART_LIEF_XD_ID   ,                                
        BESTELLUNG_XD_ID                                                           
        )                                                               
        values                                                          
        (                                                               
           ?                  ---TID          1                          
          ,?                  ---BESTELL_NR   2                          
          ,'STOC'                     ---BESTELL_TYP                    
          ,?                  ---ART_NR      3                            
          ,?                  ---VAR          4                          
          ,?                  ---GEBI_NR       5                          
          ,?                  ---SUBSYS_ART_NR   6                       
          ,null                   ---SOLL_MENGE                             
            ,?                  ---BESTELL_MENGE   7                     
          ,?                  ---EK_PREIS_EUR     8                      
            ,null               ---EK_PREIS_UKZ                         
          ,null               ---EK_PREIS                               
            ,null               ---LIEFER_MENGE                         
          ,?                  ---ERST_PERS_NR    9                       
          ,?                  ---ERST_DAT         10                      
          ,?                  ---AEND_PERS_NR       11                    
          ,?                  ---LETZ_AEND_DAT       12                   
          ,?                    ---VERTEILTE_MENGE                        
          ,null               ---ARTIKEL_STATUS                         
          ,null               ---PERS_NR_SPERR                          
          ,null               ---BESTELL_MENGE_LETZT                    
          ,null               ---EK_PREIS_EUR_LETZT                     
          ,null               ---VORBEST_XD_ID                          
          ,null               ---VORBEST_ART_XD_ID                      
          ,?                  ---PROJEKTARTIKEL_XD_ID 13                  
          ,null               ---MARKT_BEST_LIEF_XD_ID                  
          ,null               ---MARKT_BESTELL_ART_XD_ID                
          ,null               ---MARKT_BEST_LIEF_ART_XD_ID              
          ,null               ---MARKT_BESTELL_ART_LIEF_XD_ID           
          ,null               ---BESTELLUNG_XD_ID                       
                                                                        
        )                                                               
      """
    insertPredQuery
  } //end of getInsertSTASQuery
  
   /*
  * update query for the price and qty on ZB_LIEF_BESTELLUNG table based on the given  articles id  
  */
  var updateQuery = """ 
          update zb_lief_bestellung set bestell_menge = ? , verteilte_menge =? ,ek_preis_eur = ? ,aend_pers_nr = ?, letz_aend_dat=?  where art_nr = ? and var = ? and gebi_nr = ? and tid = ? 
          """
  
  var updateStocBBXDDistQuery = """ 
          update zb_bkz_verteilung zbv set zbv.soll_menge_1 = ? , zbv.AKT_MENGE_1 = ? ,zbv.aend_pers_nr = ?, zbv.letz_aend_dat=?  where zbv.projektartikel_xd_id = ? and zbv.tid = ? and zbv.tid_lief=?
          """
  var updateDSDQuery = """ 
          update zb_lief_bestellung set soll_menge = ? ,ek_preis_eur = ? ,aend_pers_nr = ?, letz_aend_dat=?  where art_nr = ? and var = ? and gebi_nr = ? and tid = ? 
          """
 
  
   def getInsertHeaderTabQuery: String = {
    var insertPredQuery = """
      insert into ZB_BESTELLUNG(tid,                                                               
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
          LETZ_AEND_DAT ,
        EKSG_XD_ID,
        markt_bestell_xd_id
      
      ) values(
       ?      --  TID          1
        ,?      --  BESTELL_NR   2                                                        
        ,?     --  BESTELL_TYP   3                                                      
        ,trunc(sysdate) --  BESTELL_DAT                                                        
        ,?          --  LIEFER_DAT   4                                                    
        ,1       --  ERSTE_ZWEITE_LIEF_KZ                                               
        ,?          --  LIEF_NR    5                                                    
        ,?          --  LAGER_LIEF_NR    6                                                 
        ,'INITIAL'  --  STATUS                                                             
        ,'NEW'       --  BESTELL_STATUS                                                     
        ,null       --  BESTELL_ART
        ,?          --  PROJEKT_XD_ID   7                                                     
        ,?          --  PROJEKT_VL_XD_ID 8                                                       
        ,?       --  HIER_LFD    (store id) 9                                             
        ,null       --  HIER_LFD_VL                                                        
        ,null       --  ZEITPUNKT_MARKT_IMPORT                                             
        ,null       --  LIEFER_DAT_NAECHST                                                 
        ,null       --  LIEF_DAT_NAECHST_MARKT_ABW                                         
        ,null       --  FAX_STATUS                                                         
        ,null       --  KOMMENTAR                                                          
        ,?          --  ERST_PERS_NR 10                                                     
        ,?          --  ERST_DAT      11                                                      
        ,?          --  AEND_PERS_NR  12                                                       
        ,?         --  LETZ_AEND_DAT 13
    ,?         --  EKSG_XD_ID  14
    ,?      ---markt_bestell_xd_id 15
        
        )
     """
    insertPredQuery
  } //end of getInsertSTASQuery
  
   
  val dsdOrderCheck = """select tid,bestell_nr orderNum from zb_bestellung where bestell_typ='DSD' 
    and liefer_dat=? and projekt_xd_id =? and lief_nr=? and bestell_status ='NEW' and hier_lfd=? and markt_bestell_xd_id=? 
    """
  val dsdExportedOrder = """
              select 
                zb.bestell_status as status,
                zb.tid            as tid
    
                from zb_bestellung zb
    
              where  1=1 
                and   zb.bestell_typ ='DSD'
              and   zb.bestell_nr= ?
      
                  """
  
}