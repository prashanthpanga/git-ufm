package net.metrosystems.ufm.preorderingDistribution.entity

import java.sql.Connection
import java.sql.PreparedStatement
import java.sql.ResultSet
import java.sql.SQLException
import scala.annotation.serializable
import scala.collection.mutable.HashMap
import scala.collection.mutable.ListBuffer
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.RootApp
import net.metrosystems.base.util.DateUtil
import java.util.Date
import net.metrosystems.ufm.common.calc.ArtVarGeb
import net.metrosystems.ufm.common.masterdata.ArticleInfoEntity
import net.metrosystems.ufm.common.masterdata.ArtDCStoreTreeEntity
import net.metrosystems.ufm.common.masterdata.StoreInfoGlue
import net.metrosystems.ufm.common.masterdata.StoreInfoEntity
import net.metrosystems.base.web.RootAppConstants
import java.sql.CallableStatement


@serializable
class PreOrderDistributionGlue() {

  /*get stores sales from and to   */
  def getStoresalesFrom_TO(puar: Int): ListBuffer[String] = {
    var seq: Int = -1;
    var pstmt: PreparedStatement = null
    var con: Connection = null
    var salesFromTo = ListBuffer[String]()
    try {
      con = RootApp.datasource.getConnection()
      pstmt = con.prepareStatement(getStoresalesFromTO)
      log.debug(" query to getStoresalesFrom_TO =>" + getStoresalesFromTO)
      pstmt.setInt(1, puar)
      var rs = pstmt.executeQuery()
      if (rs.next()) {
        val salesFrom = rs.getDate("store_sales_from")
        val salesTo = rs.getDate("store_sales_to")
        salesFromTo.+=(salesFrom.toString() + "-" + salesTo.toString())

      }
      if (rs != null) rs.close()

    } catch {
      case sqlE: SQLException => {
        log.error(" getStoresalesFrom_TO is failed:", sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("getStoresalesFrom_TO is failed:", e)
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close()
      if (con != null) con.close()
    } //end of try
    salesFromTo
  } //end of getStoresalesFrom_TO 
  
   /**
   * To get a complete data about a single definition
   */
  def getPreOrderDefList(filterEnty: PreOrderSelFilterEntity, defEnty: PreOrderDefinitionEntity = null, isFromArtRefresh: Boolean = false): ListBuffer[PreOrderDefinitionEntity] = {
    val con = RootApp.datasource.getConnection
    var pstmtSchedule: PreparedStatement = null
    var rs: ResultSet = null
    var defList: ListBuffer[PreOrderDefinitionEntity] = ListBuffer[PreOrderDefinitionEntity]()
    try {
    val scheduleListQry =getScheduleListQry +filterEnty.getWhereClause()
    pstmtSchedule = con.prepareStatement(scheduleListQry)
    pstmtSchedule.setInt(1, filterEnty.eksg)
     rs = pstmtSchedule.executeQuery()
    while(rs.next())
    {
       val defEnty = new PreOrderDefinitionEntity(rs.getInt("salespreordId"),rs.getDate("SalesFrom"),rs.getDate("SalesTo"),rs.getDate("CapFrom"),rs.getDate("CapTo"),rs.getString("Cot"),rs.getInt("CurrWeek"),rs.getString("Description"))
        defEnty.setStatusAndEligibility()
       defList.+:=(defEnty)
    }
    if((filterEnty._status != null && !filterEnty._status.equals("")))
      {
        defList = defList.filter { ele =>ele.getStatus.equalsIgnoreCase(filterEnty._status) }
      }
    } catch {
      case sqlE: SQLException => {
        log.error(" getPreOrderDefList is failed:", sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("getPreOrderDefList is failed:", e)
        throw e
      }
     
    } finally {
      if (con != null) con.close()
    }
    defList
  } // end of getPreOrderDefList
  

  def getPreorderListForsalesPeriod(filterEnty: PreOrderSelFilterEntity, defEnty :PreOrderDefinitionEntity): ListBuffer[PreOrderArticleInfo] = {
    val con = RootApp.datasource.getConnection()
    var pstmt: PreparedStatement = null
    var rs: ResultSet = null
    var hmResults = new scala.collection.mutable.HashMap[ArtVarGeb, PreOrderArticleInfo]()
    var artEntyList = ListBuffer[PreOrderArticleInfo]()
    var articleMD = new scala.collection.immutable.HashMap[ArtVarGeb, ArticleInfoEntity]
    var artDcStInfoMap = List[ArtDCStoreTreeEntity]()
    var mdResult = List[ArtDCStoreTreeEntity]()
    var storeMD = new scala.collection.immutable.HashMap[Int, StoreInfoEntity]()
    var storeInfoGlue: StoreInfoGlue = new StoreInfoGlue()
    

    try {
      articleMD = RootApp.proxyMD.getArticleInfoMap(defEnty.salesPeriodFrom)
      artDcStInfoMap = RootApp.proxyMD.getArtDCStoreInfoMap(DateUtil.today)
      mdResult = artDcStInfoMap.filter(ele => (ele.projStatus.equalsIgnoreCase("IWO")))
      storeMD = RootApp.proxyMD.getStoreInfoMap()

    } catch {
      case e: Exception => {
        throw new Exception("  In memory data not loaded.Please contact Administrator...")
      }
    }
    //var listOfArtciles = PreOrderArticleInfo ListBuffer[PreOrderArticleInfo]()
    var quertforArtDelStoreInfo =""
    try {
      if (filterEnty.assortmentID!=0) {
      quertforArtDelStoreInfo = QueryForArtDelStoreInfoList + "and poa.projekt_xd_id =? "
     
    }else quertforArtDelStoreInfo=QueryForArtDelStoreInfoList
    
    log.info("Pre order Supplier Assignment getPreorderListForsalesPeriod query " + quertforArtDelStoreInfo)
      pstmt = con.prepareStatement(quertforArtDelStoreInfo)
      pstmt.setInt(1, filterEnty.eksg)
      pstmt.setLong(2, defEnty.periodId)
      if (filterEnty.assortmentID!=0) pstmt.setInt(3, filterEnty.assortmentID)
      
      rs = pstmt.executeQuery()
      while (rs.next()) {

        val period_id = rs.getInt("salespreordId")
        val period_avg_id = rs.getInt("PreordAvgId")
        val preord_store_id = rs.getInt("PreordStoreId")
        val preord_Del_Day_id = rs.getInt("PreordDdId")
        val salesDay = rs.getDate("salesday")
        val storeDay = rs.getDate("storeday")
        var dcdelday = rs.getDate("dcdelday")
        val lager_lief_nr = rs.getInt("dcNr")
        val hier_lfd = rs.getInt("hier_lfd")
        val projId = rs.getInt("projid")
        val art_nr = rs.getInt("ArtNr")
        val pro_Art_Id = rs.getInt("proArtId")        
        val varno = rs.getInt("Var")
        val gebi_nr = rs.getInt("Gebi")
        val ordQty = rs.getInt("ordQty")
        val SalesFrom = rs.getDate("SalesFrom")

        val SalesTo = rs.getDate("SalesTo")
        val specialpr = rs.getFloat("specialpr")
        val buyingpr = rs.getFloat("buyingpr")
        val comments = rs.getString("comments")
        val proj_type = rs.getInt("proj_type")
        val preferred_Supplier= rs.getInt("preferred_lief_nr")
        val target_qty= rs.getInt("target_qty")
        val store_list= rs.getString("store_list")
        val isExported = rs.getBoolean("is_exported")

        val artID = new ArtVarGeb(art_nr, varno, gebi_nr)
        
        if(dcdelday!=null && DateUtil.isSameDay(storeDay, DateUtil.getCurrentDate())) dcdelday =storeDay
        else if (dcdelday==null && DateUtil.isSameDay(storeDay, DateUtil.getCurrentDate())) dcdelday =storeDay
        else if(dcdelday==null ) dcdelday =DateUtil.toSqlDate(DateUtil.getPriviousDayDate(storeDay))
       

        if (hmResults.contains(artID)) {

          val artInfoEnty = hmResults.get(artID).get
          val artDelDayMap = artInfoEnty.deldateList.groupBy(ele => (ele.preordArtID, ele.preOrderDelDayId))
          if (artDelDayMap.contains((period_avg_id, preord_Del_Day_id))) {

            val delDayEnity = artDelDayMap.get((period_avg_id, preord_Del_Day_id)).get.head

            val delDayStoreList = artDelDayMap.get((period_avg_id, preord_Del_Day_id)).get.head.storesInfoList

            val storeInfoMap = delDayStoreList.groupBy(ele => (ele.preOrderStoreId, ele.preordDeldayID))
            /* if store id is null (when no store is captured) skip the store adding */
            if (preord_store_id!=0 && !storeInfoMap.contains((preord_store_id, preord_Del_Day_id))) {
              val storeEnty = new PreOrderStoreInfo(preord_Del_Day_id, preord_store_id, hier_lfd, ordQty, lager_lief_nr)
              delDayEnity.storesInfoList.+:=(storeEnty)
            }

          } else {

            val delDayEnty = new PreOrderDelDatePeriodInfo(period_avg_id, preord_Del_Day_id, salesDay, storeDay,dcdelday, isExported)
            if (preord_store_id != 0) {
              val storeEnty = new PreOrderStoreInfo(preord_Del_Day_id, preord_store_id, hier_lfd, ordQty, lager_lief_nr)
              delDayEnty.storesInfoList.+:=(storeEnty)
            }

            artInfoEnty.deldateList.+:=(delDayEnty)
          }
        } else {
          val artEnty = new PreOrderArticleInfo(period_id, art_nr, varno, gebi_nr, 0, comments, 0,  projId , pro_Art_Id ,filterEnty.eksg.toInt, proj_type, preferred_Supplier)
          
          artEnty.targetQty=target_qty          
          artEnty.flowType=artEnty.getFlowtype
          artEnty.storeList =store_list
          artEnty.splPrice=specialpr
          artEnty.buyingPrice=buyingpr
                   

          val delDayEnty = new PreOrderDelDatePeriodInfo(period_avg_id, preord_Del_Day_id, salesDay, storeDay,dcdelday,isExported)
         if (preord_store_id != 0) {  
          val storeEnty = new PreOrderStoreInfo(preord_Del_Day_id, preord_store_id, hier_lfd, ordQty, lager_lief_nr)
          delDayEnty.storesInfoList.+:=(storeEnty)
         }
          artEnty.deldateList.+:=(delDayEnty)

          hmResults.+=(artID -> artEnty)

        }

      }
      if (hmResults.nonEmpty) {

        hmResults.foreach(ele =>
          {
            
            if(ele._2.proArtId==0 || ele._2.projID==0) hmResults.remove(ele._1)
            /** remaining articles which dont have store Dc relation ..Not for DSD type*/
            if (!ele._2.flowType.equals("DSD") && !(artDcStInfoMap.filter(_.avg == ele._1).size > 0)) hmResults.remove(ele._1)

            setRemainingStoresToDelDay(ele._2, mdResult,storeMD)

            if (!ele._2.flowType.equals("DSD")) addArtDelDaySuppliersInfo(ele._2, con)
            /** remaining articles which dont have suppliers ..Not for DSD type*/
            if (ele._2.suppliers.isEmpty && !ele._2.flowType.equals("DSD")) hmResults.remove(ele._1)

            /** remaining articles which dont have stores ..*/
            if (ele._2.deldateList.head.storesInfoList.isEmpty) hmResults.remove(ele._1)

          })
       
        artEntyList ++= (hmResults.valuesIterator.toList)
        artEntyList.filter(!_.flowType.equals("DSD")).foreach(ele => ele.setDCSuppInfo(con))
        artEntyList.filter(_.flowType.equals("DSD")).foreach(art => {

          art.deldateList.foreach(del => {

            del.storesInfoList.foreach(str => {

              val suppMoq = getSuppMOQAndFactor(art.avg, str.dc, con)
              str.suppMoq = suppMoq._1
              str.suppOrderFactor = suppMoq._2
              art.stores.+=:(str.hier_lfd)

            })

          })
          
          
          art.deldateList.foreach(del => {

            
             val diff = art.stores.distinct.diff(del.storesInfoList.map(_.hier_lfd))
              diff.foreach { ele1 =>
            {
              val store = storeMD.get(ele1).get
               val newStrEnty = new PreOrderStoreInfo(del.preOrderDelDayId, 111, ele1.toInt, 0.0f, 0, true)
               
                newStrEnty.storeID = store.stNr
                newStrEnty.storeEditable =false
                del.storesInfoList.+=(newStrEnty)
              
            }
             }
         })

        })
        
        setArticleInfo(artEntyList, articleMD, con)
        setBdlInfo(artEntyList, con)
        setPackageType(artEntyList, con)
        
        
      }
    } catch {
      case sqlE: SQLException => {
        log.error(" getPreorderListForsalesPeriod is failed:", sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("getPreorderListForsalesPeriod is failed:", e)
        throw e
      }
    } finally {
      if (rs != null) rs.close()
      if (pstmt != null) pstmt.close()
      if (con != null) con.close()
    }

    artEntyList

  }
  
  
  def doSaveOrUpdate(artList:ListBuffer[PreOrderArticleInfo],userId:String):Int={
    var result=0
    val con = RootApp.datasource.getConnection()
    var pstmt: PreparedStatement = null
    var rs: ResultSet = null
    var delDayIds = new StringBuffer()
    var storesInfoToInsert =ListBuffer[PreOrderStoreInfo]()
    var storesInfoToUpdate =ListBuffer[PreOrderStoreInfo]()
    var suppInfoToInsert =ListBuffer[PreOrderSupplierInfo]()
    var suppInfoToUpdate =ListBuffer[PreOrderSupplierInfo]()
    var savedStoresList = ListBuffer[PreOrderStoreInfo]()
    var savedSuppsList =ListBuffer[PreOrderSupplierInfo]()
    try
    {
    artList.foreach ( ele => {     
      
      val lst =ele.deldateList.map(_.preOrderDelDayId)
      lst.foreach(deldayId => {   delDayIds.append(deldayId)
        delDayIds.append(",")  
        })
    })
    
    delDayIds = delDayIds.deleteCharAt(delDayIds.length() - 1)
    
   if(delDayIds.length()>0) 
     {
     savedStoresList= loadSavedStoresInfo(delDayIds.toString(),con)
     savedSuppsList= loadSavedSuppliersInfo(delDayIds.toString(),con)
     }
   
      
      
     val savedStoreDelDayMap= savedStoresList.groupBy(ele=> (ele.preordDeldayID,ele.hier_lfd))
     val savedSuppsMap = savedSuppsList.groupBy(suppInfo => (suppInfo.delDayId, suppInfo.suppNO, suppInfo.dcNum))
    
    artList.foreach(artEnty =>{ 
      
    artEnty.deldateList.foreach( delEnty => { 
    
      /*getting udpate and insert store info*/
     delEnty.storesInfoList.foreach(storeInfo=>{
       
       if(savedStoreDelDayMap.contains((storeInfo.preordDeldayID,storeInfo.hier_lfd))) storesInfoToUpdate.+=(storeInfo)
       else storesInfoToInsert.+=(storeInfo)
     })
     
  /*getting udpate and insert Supp info*/
  if(!artEnty.flowType.equals("DSD")){   
   delEnty.suppsList.map(_._1).foreach(dcnum => {  
     val suppsList= delEnty.suppsList.get(dcnum).get
     
     suppsList.foreach(supplierInfo =>{
       if(savedSuppsMap.contains((supplierInfo.delDayId,supplierInfo.suppNO,supplierInfo.dcNum))) suppInfoToUpdate.+=(supplierInfo)
       else suppInfoToInsert.+=(supplierInfo)
       
     })
     
   })
    }
  })
    })
   insertStoreInfoRecord(storesInfoToInsert, userId, con)
   updatePreOrderStoreInfo(storesInfoToUpdate, userId, con)
   insertSupplierInfoRecord(suppInfoToInsert, userId, con)
   updatePreOrderSUppInfo(suppInfoToUpdate, userId, con)
    }
    catch {
      case sqlE: SQLException => {
        log.error("Pre order Supplier Assignment doSaveOrUpdate is failed:", sqlE)
        throw sqlE
      }
      case e: Exception => {
        log.error("Pre order Supplier Assignment doSaveOrUpdate is failed:", e)
        throw e
      }
    } finally {

      if (con != null) con.close()
    } //end of try
    
    
    
    
    
    result
  }

  def setRemainingStoresToDelDay(enty: PreOrderArticleInfo, artDcStrMd: List[ArtDCStoreTreeEntity],storeMD: scala.collection.immutable.HashMap[Int, StoreInfoEntity]) = {
    
    var listOfAllStores = List[Int]()
    
    val allStores = storeMD.values.groupBy(_.stHierLfd).keySet.toList

    val artMd = artDcStrMd.filter { ele => ele.avg == enty.avg }
    val storeMap = artMd.groupBy(_.hierLfd)
    listOfAllStores = storeMap.keySet.toList
    
    if (enty.flowType.equals("DSD")) {

      enty.deldateList.foreach(ele => {
        /* if no store capture is done for the del date .. all stores added */
        if (ele.storesInfoList.isEmpty) {
          storeMD.foreach { ele1 =>
            {
              val proc5suppliers = getProcu5Suppliers(enty.artNo, enty.varNo, enty.gebi, ele1._2.stHierLfd)

              if (!proc5suppliers.isEmpty) {
                val store = storeMD.get(ele1._1).get

                val newStrEnty = new PreOrderStoreInfo(ele.preOrderDelDayId, 111, ele1._1.toInt, 0.0f, 0, true)
                if (enty.preferrredSupplier != 0) {
                  val map1 = proc5suppliers.groupBy { ele => ele }
                  newStrEnty.dc = map1.get(enty.preferrredSupplier.toString()).get.head.toInt
                } else {

                  newStrEnty.dc = proc5suppliers.head.toInt
                }
                newStrEnty.storeID = ele1._2.stNr
                newStrEnty.storeEditable =true
                ele.storesInfoList.+=(newStrEnty)
                
              }

            }
          }
        } else {
          /* Remaining Stores which ae not captured are added */

          val diff = allStores.diff(ele.storesInfoList.map(_.hier_lfd))

          diff.foreach { ele1 =>
            {
              val proc5suppliers = getProcu5Suppliers(enty.artNo, enty.varNo, enty.gebi, ele1)

              if (!proc5suppliers.isEmpty) {
                val store = storeMD.get(ele1).get

                val newStrEnty = new PreOrderStoreInfo(ele.preOrderDelDayId, 111, ele1.toInt, 0.0f, 0, true)
                if (enty.preferrredSupplier != 0) {
                  val map1 = proc5suppliers.groupBy { ele => ele }
                  newStrEnty.dc = map1.get(enty.preferrredSupplier.toString()).get.head.toInt
                } else {

                  newStrEnty.dc = proc5suppliers.head.toInt
                }
                newStrEnty.storeID = store.stNr
                newStrEnty.storeEditable =true
                ele.storesInfoList.+=(newStrEnty)
              }

            }

          }
          ele.storesInfoList.foreach(ele => {
            if (ele.storeID == 0) {
              storeMD.get(ele.hier_lfd) match {
                case Some(store) =>
                  ele.storeID = store.stNr
                case None =>
                  // handle the case where storeMD.get returns None
                  log.debug("Store information not found for hier_lfd: "+ele.hier_lfd)
              }
            }
          })

        }
      })

    } else {
      enty.deldateList.foreach(ele => {
        /* if no store capture is done for the del date .. all stores added */
        if (ele.storesInfoList.isEmpty) {
          listOfAllStores.foreach { ele1 =>
            {
              val store = storeMD.get(ele1).get
              val str = storeMap.get(ele1).get.head

              val newStrEnty = new PreOrderStoreInfo(ele.preOrderDelDayId, 111, ele1.toInt, 0.0f, str.dcId, true)
              newStrEnty.storeID = store.stNr
              newStrEnty.storeEditable =true
              ele.storesInfoList.+=(newStrEnty)

            }
          }

        } else {
          /* Remaining Stores which ae not captured are added */
          val diff = listOfAllStores.diff(ele.storesInfoList.map(_.hier_lfd))

          diff.foreach { ele1 =>
            {
              val store = storeMD.get(ele1).get
              //val artMd = artDcStrMd.filter { ele => ele.avg == enty.avg }.head
              val str = storeMap.get(ele1).get.head
              val newStrEnty = new PreOrderStoreInfo(ele.preOrderDelDayId, 111, ele1.toInt, 0.0f, str.dcId, true)
              newStrEnty.storeID = store.stNr
              newStrEnty.storeEditable =true
              ele.storesInfoList.+=(newStrEnty)

            }

          }
          ele.storesInfoList.foreach(ele => {
            if (ele.storeID == 0) {
              storeMD.get(ele.hier_lfd) match {
                case Some(store) =>
                  ele.storeID = store.stNr
                case None =>
                  // handle the case where storeMD.get returns None
                  log.debug("Store information not found for hier_lfd: "+ele.hier_lfd)
              }
            }
          })
        }
      })

    }
  }
  
   def getProcu5Suppliers(art:Int, varNo:Int, gebi:Int, Str:Int):ListBuffer[String] ={
    var proc5SuppList =ListBuffer[String]()
    var con: Connection = null
    var pStmt: PreparedStatement = null
    var rs: ResultSet = null
    
    try{
       con = RootApp.datasource.getConnection
       pStmt = con.prepareStatement(getProc5SuppliersQuery)
       log.debug(" getProc5SuppliersQuery =>" + getProc5SuppliersQuery)
       //pStmt.setDate(1, DateUtil.toSqlDate(delDaySID))
     //  pStmt.setDate(2, DateUtil.toSqlDate(delDaySID))
       pStmt.setInt(1, Str)
       pStmt.setInt(2, art)
       pStmt.setInt(3, varNo)
       pStmt.setInt(4, gebi)
       rs = pStmt.executeQuery()
        while (rs.next()) {
          val supp = rs.getString("suppliers")
         proc5SuppList.+=(supp)
       }
    }
    catch {
      case sqlE: SQLException => {
        log.error(" PreorderGlue() => getProcu5Suppliers() is failed:" ,sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("PreorderGlue() => getProcu5Suppliers() is failed:" ,e)
        throw e
      }
    } finally {
      if (pStmt != null) pStmt.close()
      if (rs != null) rs.close()      
      if (con != null) con.close()
      
    } //end of try
    
    proc5SuppList
    
  }
  

  def addArtDelDaySuppliersInfo(enty: PreOrderArticleInfo, con: Connection) = {

    var prst: PreparedStatement = null

    var rs: ResultSet = null

    try {

      prst = con.prepareStatement(artDelDaySupplierInfoQuery)
      prst.setInt(1, enty.artNo)
      prst.setInt(2, enty.varNo)
      prst.setInt(3, enty.gebi)    

      rs = prst.executeQuery()
      while (rs.next()) {
        val artNr = rs.getInt("artNr")
        val varNr = rs.getInt("varNr")

        val gebi = rs.getInt("gebiNr")
        val suppNr = rs.getInt("suppNr")
        val artID = new ArtVarGeb(artNr, varNr, gebi)
        enty.suppliers.+:=(suppNr.toString())

      }
      enty.suppliers=enty.suppliers.distinct

    } catch {
      case sqlE: SQLException => {
        log.error(" pre order Supplier Assignment addArtDelDaySuppliersInfo is failed:", sqlE)
        throw sqlE
      }
      case e: Exception => {
        log.error("pre order Supplier Assignment addArtDelDaySuppliersInfo is failed:", e)
        throw e
      }
    } finally {

      if (prst != null) prst.close()
    } //end of try

  }
  
  def loadSavedStoresInfo(del_day_ids:String, con: Connection):ListBuffer[PreOrderStoreInfo] = {

    var prst: PreparedStatement = null

    var rs: ResultSet = null
    var savedStores =ListBuffer[PreOrderStoreInfo]()

    try {
          
      prst = con.prepareStatement(""" select preord_dd_id,preord_store_id,hier_lfd,lager_lief_nr,soll_menge from zb_pre_order_avg_dd_stores where preord_dd_id in (""" + del_day_ids + """) """)
      
      rs = prst.executeQuery()
      while (rs.next()) {
       
        val preord_store_id = rs.getInt("preord_store_id")
        val preord_Del_Day_id = rs.getInt("preord_dd_id")
        
        val lager_lief_nr = rs.getInt("lager_lief_nr")
        val hier_lfd = rs.getInt("hier_lfd")
        
        val ordQty = rs.getInt("soll_menge")
        val storeEnty = new PreOrderStoreInfo(preord_Del_Day_id, preord_store_id, hier_lfd, ordQty, lager_lief_nr)
        savedStores.+=(storeEnty)

      }
      savedStores

    } catch {
      case sqlE: SQLException => {
        log.error(" preordering loadSavedStoresInfo is failed:", sqlE)
        throw sqlE
      }
      case e: Exception => {
        log.error("preordering loadSavedStoresInfo is failed:", e)
        throw e
      }
    } finally {
      if (rs != null) rs.close()
      if (prst != null) prst.close()      
    } //end of try

  }
  
  
  def loadSavedSuppliersInfo(del_day_ids:String, con: Connection):ListBuffer[PreOrderSupplierInfo] = {

    var prst: PreparedStatement = null

    var rs: ResultSet = null
    var savedSupps =ListBuffer[PreOrderSupplierInfo]()          

    try {
      
      prst = con.prepareStatement("select preord_supp_qty_id,preord_dd_id,lief_nr,ordered_qty,lager_lief_nr,art_price from zb_pre_order_supp_qty where preord_dd_id in ("+ del_day_ids + ")")
       
      rs = prst.executeQuery()
      while (rs.next()) {
       
        val preord_Supp_id = rs.getInt("preord_supp_qty_id")
        val preord_Del_Day_id = rs.getInt("preord_dd_id")
        
        val dc_Nr = rs.getInt("lager_lief_nr")
        val supp_Nr = rs.getInt("lief_nr")
        
        val ordQty = rs.getFloat("ordered_qty")
        val art_price = rs.getFloat("art_price")
        
        val suppEnty = new PreOrderSupplierInfo(preord_Del_Day_id, preord_Supp_id, supp_Nr, dc_Nr, ordQty,art_price)
        savedSupps.+=(suppEnty)

      }
      savedSupps

    } catch {
      case sqlE: SQLException => {
        log.error("loadSavedSuppliersInfo is failed:", sqlE)
        throw sqlE
      }
      case e: Exception => {
        log.error("loadSavedSuppliersInfo is failed:", e)
        throw e
      }
    } finally {
      if (rs != null) rs.close()
      if (prst != null) prst.close()
      
    } //end of try

  }
  
  
  def insertStoreInfoRecord(storeEntyList: ListBuffer[PreOrderStoreInfo], userId: String, con: Connection): Int = {
    var result = 0
    var pstmt: PreparedStatement = null
    pstmt = con.prepareStatement(insertStoreInfoQuery)
    try {
      log.debug(" insertStoreInfoquery=> " + insertStoreInfoQuery)
   
      storeEntyList.foreach(storeEle => {
        /** updating price in zb_lief_bestellung */
          pstmt.setInt(1, getPreOrder_Store_Id(con))
          pstmt.setInt(2,  storeEle.preordDeldayID)
          pstmt.setInt(3, storeEle.hier_lfd ) 
          pstmt.setFloat(4, storeEle._storeQty) 
          pstmt.setFloat(5, storeEle.dc) 
          pstmt.setString(6, userId)
          pstmt.setDate(7, DateUtil.getCurrentDate())
          pstmt.setString(8, userId)
          pstmt.setDate(9, DateUtil.getCurrentDate())
          pstmt.setDate(9, DateUtil.getCurrentDate())
                  
         
       pstmt.addBatch()
      }) // end of supplier loop
      pstmt.executeBatch()

      log.debug(" insertStoreInfoRecord successfully done ")
    } catch {
      case sqlE: SQLException => {
        log.error("insertStoreInfoRecord() SQL operation is failed:", sqlE)
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("insertStoreInfoRecord() operation is failed:", e)
        result = -1
        throw e
      }
    } finally {
      /** do finally operations */
      if (pstmt != null) pstmt.close()
    } //end of try

    result
  } //end of insertStoreInfoRecord
  
  
   /*method to update Child Record in the multisuppliers detail table*/
  
  def updatePreOrderStoreInfo(storeEntyList: ListBuffer[PreOrderStoreInfo], userId: String, con: Connection): Int = {
    var result = 0
    var pstmt: PreparedStatement = null
    pstmt = con.prepareStatement(qryUpdateStoreInfoDetails)
       
    try {
      log.debug(" qryUpdateStoreInfoDetails => " + qryUpdateStoreInfoDetails)
      storeEntyList.foreach(storeEle => {
       
        /** updating Qty in zb_pre_order_avg_dd_stores table */
        pstmt.setFloat(1, storeEle._storeQty) 
        pstmt.setString(2, userId)
        
         pstmt.setInt(3, storeEle.preOrderStoreId ) 
          pstmt.setInt(4, storeEle.preordDeldayID ) 
        /** To set the auditing fields */
        //pstmt.setString(4, userId)
        
        pstmt.addBatch()
      }) // end of article loop
      pstmt.executeBatch()
      log.debug(" updatePreOrderStoreInfo successfully done ")
    } catch {
      case sqlE: SQLException => {
        log.error("updatePreOrderStoreInfo() SQL operation is failed:", sqlE)
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("updatePreOrderStoreInfo() operation is failed:", e)
        result = -1
        throw e
      }
    } finally {
      /** do finally operations */
      if (pstmt != null) pstmt.close()
    } //end of try

    result
  } //end of updateChildRecordSuppEnty
  
  
  /*method to update Child Record in the multisuppliers detail table*/
  
  def updatePreOrderSUppInfo(suppEntyList: ListBuffer[PreOrderSupplierInfo], userId: String, con: Connection): Int = {
    var result = 0
    var pstmt: PreparedStatement = null
    pstmt = con.prepareStatement(qryUpdateSupplierInfoDetails)
       
    try {
      log.debug(" qryUpdateSupplierInfoDetails => " + qryUpdateSupplierInfoDetails)
      suppEntyList.foreach(suppEle => {
       
        /** updating Qty in zb_pre_order_avg_dd_stores table */
        pstmt.setFloat(1, suppEle._qty) 
        pstmt.setString(2, userId)
        pstmt.setFloat(3, suppEle.price) 
        
         pstmt.setInt(4, suppEle.delDayId ) 
          pstmt.setInt(5, suppEle.suppId ) 
        /** To set the auditing fields */
        //pstmt.setString(4, userId)
        
        pstmt.addBatch()
      }) // end of article loop
      pstmt.executeBatch()
      log.debug(" updatePreOrderSUppInfo successfully done ")
    } catch {
      case sqlE: SQLException => {
        log.error("updatePreOrderSUppInfo() SQL operation is failed:", sqlE)
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("updatePreOrderSUppInfo() operation is failed:", e)
        result = -1
        throw e
      }
    } finally {
      /** do finally operations */
      if (pstmt != null) pstmt.close()
    } //end of try

    result
  } //end of updateChildRecordSuppEnty
  
  
   def insertSupplierInfoRecord(suppEntyList: ListBuffer[PreOrderSupplierInfo], userId: String, con: Connection): Int = {
    var result = 0
    var pstmt: PreparedStatement = null
    pstmt = con.prepareStatement(insertSupplierInfoQuery)
    try {
      log.debug(" insertSupplierInfoQuery=> " + insertSupplierInfoQuery)
   
      suppEntyList.foreach(suppEle => {
        /** updating price in zb_lief_bestellung */
          pstmt.setInt(1, getPreOrder_Supplier_Id(con))
          pstmt.setInt(2,  suppEle.delDayId)
          pstmt.setInt(3, suppEle.dcNum ) 
          pstmt.setInt(4, suppEle.suppNO) 
          pstmt.setFloat(5, suppEle._qty) 
          pstmt.setString(6, userId)
          pstmt.setDate(7, DateUtil.getCurrentDate())
          pstmt.setString(8, userId)
          pstmt.setDate(9, DateUtil.getCurrentDate())
          pstmt.setFloat(10, suppEle.price)
          
         
       pstmt.addBatch()
      }) // end of supplier loop
      pstmt.executeBatch()

      log.debug(" insertStoreInfoRecord successfully done ")
    } catch {
      case sqlE: SQLException => {
        log.error("insertStoreInfoRecord() SQL operation is failed:", sqlE)
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("insertStoreInfoRecord() operation is failed:", e)
        result = -1
        throw e
      }
    } finally {
      /** do finally operations */
      if (pstmt != null) pstmt.close()
    } //end of try

    result
  } //end of insertStoreInfoRecord
  
  /** set the article information like article desc from "In Memory Data" */
  def setArticleInfo(artList: ListBuffer[PreOrderArticleInfo], artMD: scala.collection.immutable.HashMap[ArtVarGeb, ArticleInfoEntity], con: Connection): Unit = {
    var prst: PreparedStatement = null
    var rs: java.sql.ResultSet = null
    val articleMd = artMD.values.toList
    val currentDate = new Date()
    artList.foreach(artEle => {
      val ele = articleMd.filter(_.avg == artEle.avg)
      if (!ele.isEmpty) {
        artEle.artDesc=(ele.head.articleDescription)
        artEle.subSysNr=(ele.head.subSysNr)
        artEle.sizeText=(ele.head.sizeText)
        artEle.sortText=(ele.head.sortText)
        artEle.sgNr=(ele.head.sgNr)       
        } else {
        try {
          prst = con.prepareStatement(artInfoQry.toString())
          prst.setDate(1, DateUtil.toSqlDate(currentDate))
          prst.setInt(2, RootApp.vl_HierLfd)
          prst.setInt(3, artEle.artNo)
          prst.setInt(4, artEle.varNo)
          prst.setInt(5, artEle.gebi)
          prst.setDate(6, DateUtil.toSqlDate(currentDate))
          prst.setDate(7, DateUtil.toSqlDate(currentDate))
          prst.setDate(8, DateUtil.toSqlDate(currentDate))
          rs = prst.executeQuery()
          while (rs.next()) {
            artEle.subSysNr=(rs.getString("subsys")).toInt
            artEle.buc=(rs.getString("content_bundle")).toFloat
            artEle.artDesc=(rs.getString("artDesc"))
            artEle.sgNr=(rs.getInt("sgNr"))
            artEle.sortText=(rs.getString("sorttext"))
            artEle.sizeText=(rs.getString("sizetext"))
          } // end of while loop

        } catch {
          case sqlE: SQLException => {
            log.error("setArticleInfo() failed:", sqlE)
            throw sqlE
          }
          case e: Exception => {
            log.error("setArticleInfo() failed:", e)
            throw e
          }
        } finally {
          if (prst != null) prst.close()
          if (rs != null) rs.close()
        } //end of try
      } // end of else 
    }) // end of dsd order list loop
  } // end  setArticleInfo

 
  
  
   /**
   * To get select filter details
   */
  def getDescriptionAndCapturingPeriod(preOrderFilterEnty: PreOrderSelFilterEntity, isFromPuar: Boolean = false): ListBuffer[PreOrderStoreCapturingEntity] = {
    val con = RootApp.datasource.getConnection()
    var pstmt: PreparedStatement = null
    var rs: ResultSet = null
    var listBuffer = new ListBuffer[PreOrderStoreCapturingEntity]()
    try {
      val query = isFromPuar match {
        case true  => capturingPeriodAndDescriptionQry
        case false => capturingPeriodAndDescriptionQry + preOrderFilterEnty.getWhereClause()
      }
      log.info("Select filter criteria query:" + query)
      pstmt = con.prepareStatement(query)
      pstmt.setInt(1, preOrderFilterEnty.eksg)
      rs = pstmt.executeQuery()
      while (rs.next()) {
       val defEnty= PreOrderStoreCapturingEntity(DateUtil.toUtilDate(rs.getDate("SalesFrom")),
          DateUtil.toUtilDate(rs.getDate("SalesTo")),
          DateUtil.toUtilDate(rs.getDate("SalesCapFrom")),
          DateUtil.toUtilDate(rs.getDate("SalesCapTo")),
          rs.getString("SalesDesc"), 
          rs.getString("cot"),
          rs.getLong("preord_id"))
          defEnty.setStatusAndEligibility()
          listBuffer.append(defEnty)
      }
      if((preOrderFilterEnty._status != null && !preOrderFilterEnty._status.equals("")))
      {
        listBuffer = listBuffer.filter { ele =>ele._status.equalsIgnoreCase(preOrderFilterEnty._status) }
      }
    } catch {
      case sqlE: SQLException => {
        log.error("exportProject() SQL operation is failed ")
        throw sqlE
      }
      case e: Throwable => {
        log.error("exportProject() operation is failed ")
        throw e
      }
    } finally {
      if (rs != null) rs.close()
      if (pstmt != null) pstmt.close()
      if (con != null) con.close()
    }
    listBuffer
  } // end of getDescriptionAndCapturingPeriod
  
  
  
  
  /**To get the moq and  factor   for that DC and article */
  def getSuppMOQAndFactor(avg: ArtVarGeb, suppNo: Int,con:Connection): (Float, Boolean) = {
    var rs: java.sql.ResultSet = null
    
    var pStmt:PreparedStatement=null
    var result: (Float, Boolean) = (1f, false)
    try {
      /* set the input values */
      pStmt = con.prepareStatement(artSuppMOQFactorQuery())
      pStmt.setInt(1, avg.artNo)
      pStmt.setInt(2, avg.varNo)
      pStmt.setInt(3, avg.gebNo)
      pStmt.setInt(4, suppNo)
      rs = pStmt.executeQuery()
      var moq = 1f; var suppFactor = false;
      if (rs.next()) {
        moq = rs.getFloat("moq")
        suppFactor = if (rs.getInt("isMultiple") == 0) false else true
      } //end of while  
      result = (moq, suppFactor)

    } catch {
      case sqlE: SQLException => {
        log.error(" SAUtilGlue() =>getSuppMOQAndFactor()  failed:" ,sqlE)
        throw sqlE
      }
      case e: Exception => {
        log.error(" SAUtilGlue() => getSuppMOQAndFactor()  failed:" ,e)
        throw e
      }
    } finally {
      if (rs != null) rs.close()
      if (pStmt != null) rs.close()
     
    } //end of finally
    result
  } //end of getSuppMOQAndFactor
  
  

  /**Get EksgId by using puar */
  def getEksgId(puar: Int): Int = {
    val con = RootApp.datasource.getConnection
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
      }
      case e: Exception => {
        log.error("getEksgId() operation is failed:", e)
      }
    } finally {
      if (pStmt != null) pStmt.close()
      if (rs != null) rs.close()
      if (con != null) con.close
    } //end of finally
    eksgId
  } //end of getEksgId
  
   def chkExpStatus(orderDay: java.util.Date, delDaySID: java.util.Date, cutoffTime: String, projId: Int, exportType:Int): Boolean = {
    val con = RootApp.datasource.getConnection()
    
    val pstmt = con.prepareStatement(checkExpStatusQry)
    
    var isExported: Boolean = false
    try {
      
      pstmt.setInt (1, exportType)  //12 -MDLS check 13- Store check
      pstmt.setInt (2, 0)  //Store check
      
      pstmt.setDate(3, DateUtil.toSqlDate(orderDay))
      pstmt.setDate(4, DateUtil.toSqlDate(delDaySID))
      pstmt.setInt (5, cutoffTime.toInt)
      pstmt.setInt (6, projId)
      pstmt.setInt (7, RootApp.vl_HierLfd)
      
        /* Execute the Query */
      val rs = pstmt.executeQuery()

      while (rs.next()) {
          val cnt = rs.getInt("cnt")
        if (cnt > 0) isExported = true
      } //end of while

    } catch {
      case e: Exception =>
        log.error("Error occured during export status check: " ,e)
    } finally {
      if (pstmt != null) pstmt.close()
      if (con != null) con.close()
    }

      isExported
  }// end of chkExpStatus
   
   /* To get the exported status for that order date and delivery date and project 
     * Based on the status, export button is either enabled or disabled.
     */
  def chkSTASProEligible4EXP(orderDay: java.util.Date, delDaySID: Date, cutoffTime: Int, projId: Int, preOrdID:Int): Boolean = {
    val con = RootApp.datasource.getConnection()
    val pstmt = con.prepareStatement(checkSTASProEligible4ExpQuery)

    var proCanExport: Boolean = false
    try {
      pstmt.setDate(1, DateUtil.toSqlDate(orderDay))
      pstmt.setDate(2, DateUtil.toSqlDate(delDaySID))
          
      //IM20718794 added validity check for project and project article
      pstmt.setDate(3, DateUtil.toSqlDate(orderDay))
      pstmt.setDate(4, DateUtil.toSqlDate(orderDay))
      pstmt.setInt(5, projId)
      
      
      /* Execute the Query */
      val rs = pstmt.executeQuery()
      while (rs.next()) {
        val cnt = rs.getInt("cnt")
        if (cnt > 0) proCanExport = true
      } //end of while

    } catch {
      case e: Exception =>
        log.error("Error occured during export status check: ", e)
    } finally {
      if (pstmt != null) pstmt.close()
      if (con != null) con.close()
    }
    proCanExport
  } // end of chkExpStatus
  
  
  def exportDsdOrderNum(storeHierNo:Int,eksg:Int,suppNum:Int,projId:Int,deliveryDate:Date, con:Connection) = {
    var stmt: CallableStatement = null
    try {
      stmt = con.prepareCall("{? = call ZB020K01.get_new_ordernumber (?,?,?,?,?,?,1,'DSD',null,?)}")
      log.debug(" expDsdOrd: procedure  { ? = call ZB020K01.get_new_ordernumber (?,?,?,?,?,?,1,'DSD',null,?)} ")
      log.debug("Export a DSD order with Order day : " + DateUtil.toSqlDate())
      //set out parameters
      stmt.registerOutParameter(1, java.sql.Types.INTEGER)
     // pi_bestell_dat,pi_hier_lfd_vl,pi_store,pi_eksg,pi_liefer_dat,l_lief_nr,1,'DSD', null, pi_projekt_xd_id
      //set Input parameters
      
      stmt.setDate(2, DateUtil.toSqlDate())
      stmt.setInt(3, RootApp.vl_HierLfd)
      
      stmt.setInt(4, storeHierNo)
      stmt.setInt(5, eksg)
      stmt.setDate(6, DateUtil.toSqlDate(deliveryDate))
      
      stmt.setInt(7, suppNum)
      stmt.setInt(8, projId)
      // Execute the procedure call 
      stmt.execute()
      val msg = stmt.getString(1).toLong
      msg
    } catch {
      case sqlE: SQLException => {
        log.error("exportDsdOrder() operation isfailed")
        throw sqlE
      }
      case e: Exception => {
        log.error("exportDsdOrder() operation is failed")
        throw e
      }
    } finally {
      if (stmt != null) stmt.close()
    } //end of finally
  } //end of exportDsdOrder
  
  
   /*Generate sequence ID  from the sequence  ZB_PRE_ORD_SUPP_QTY_SEQ  */
  def getPreOrder_Supplier_Id(con: Connection): Int = {
    var seq: Int = -1;
    var pstmt: PreparedStatement = null
    try {
      pstmt = con.prepareStatement(getPreOrderSupplierIDQuery)
      log.debug(" getPreOrderSupplierIDQuery =>" + getPreOrderSupplierIDQuery)
      if (con != null) {
        var rs = pstmt.executeQuery()
        if (rs.next()) seq = rs.getInt("pre_order_supp_id")
        if (rs != null) rs.close()
      }
    } catch {
      case sqlE: SQLException => {
        log.error(" PreorderGlue() => getPreOrder_Supplier_Id() is failed:" ,sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("PreorderGlue() => getPreOrder_Supplier_Id() is failed:" ,e)
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close()
    } //end of try
    seq
  } //end of getPreOrder_Supplier_Id 
  
  /*Generate sequence ID  from the sequence  ZB_PRE_ORDER_AVG_DD_STORE_SEQ  */
  def getPreOrder_Store_Id(con: Connection): Int = {
    var seq: Int = -1;
    var pstmt: PreparedStatement = null
    try {
      pstmt = con.prepareStatement(getPreOrderStoreIDQuery)
      log.debug(" getPreOrderStoreIDQuery =>" + getPreOrderStoreIDQuery)
      if (con != null) {
        var rs = pstmt.executeQuery()
        if (rs.next()) seq = rs.getInt("pre_order_Store_id")
        if (rs != null) rs.close()
      }
    } catch {
      case sqlE: SQLException => {
        log.error(" PreorderGlue() => getPreOrder_Store_Id() is failed:" ,sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("PreorderGlue() => getPreOrder_Store_Id() is failed:" ,e)
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close()
    } //end of try
    seq
  } //end of getPreOrder_Supplier_Id 

 def getBUBPPrice(avg: ArtVarGeb, suppNr: Int, ordDay: Date, delDay: Date, defBUBPDate: Date,con:Connection): Float = {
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
      case e: Exception => log.error("OMUtilityGlue() => getBUBPPrice()  failed:  ", e)
    } finally {
      if (rs != null) rs.close()
      if (pBUBPPriStmt != null) pBUBPPriStmt.close()
      
    }
    bubp
  } //end of getBUBPPrice 
 
 /*
 *//**
   * set the  buyingBdlQty ,salesBdl and buyingBdl
   */
  def setBdlInfo(artList: ListBuffer[PreOrderArticleInfo], con: Connection) = {
    val pStmt = con.prepareStatement(artBdlInfoQry.toString())
    try {
      log.debug(" artBdlInfoQry.toString():" + artBdlInfoQry.toString())

      artList.foreach(eleArt => {
        val bundleQty = getBdlInfo(eleArt.artNo, eleArt.gebi, con, pStmt)
        eleArt.buc=(bundleQty)
      }) // end of article
    } catch {
      case sqlE: SQLException => {
        log.error("setBdlInfo() failed:", sqlE)
        throw sqlE
      }
      case e: Exception => {
        log.error("setBdlInfo() failed:", e)
        throw e
      }
    } finally {
      if (pStmt != null) pStmt.close()
    } //end of finally
  } // end of setBdlInfo 
 
  
  /**
   * To get buyingBdlQty ,salesBdl and buyingBdl
   */
  def getBdlInfo(artNr: Int, gebiNr: Int, con: Connection, pStmt: PreparedStatement): Float = {
    var rs: java.sql.ResultSet = null
    var buyingBdlQty = 0f
    try {
      pStmt.setInt(1, artNr)
      pStmt.setInt(2, gebiNr)
      rs = pStmt.executeQuery()
      while (rs.next()) {
        buyingBdlQty = rs.getFloat("buyingBdlQty")
      } //end of while
    } catch {
      case e: Exception =>
        log.error(" getBdlInfo() falied ", e)
        throw e
    } finally {
      if (rs != null) rs.close()

    }
    buyingBdlQty
  } //end of getBdlInfo  

  /**
   * To set Package Type
   */
  def setPackageType(artList: ListBuffer[PreOrderArticleInfo], con: Connection): Unit = {
    val articlesMap = artList.groupBy(_.avg)
    var pStmt: PreparedStatement = null
    try {
      pStmt = con.prepareStatement(packageTypeQry)
      articlesMap.foreach(eleArt => {
        val pt = getPT(eleArt._1.artNo, eleArt._1.gebNo, con, pStmt)
        eleArt._2.head.pt=(pt)
      })
    } catch {
      case sqlE: SQLException => {
        log.error("setPackageType() failed:", sqlE)
        throw sqlE
      }
      case e: Exception => {
        log.error("setPackageType() failed:", e)
        throw e
      }
    } finally {
      if (pStmt != null) pStmt.close()
    }
  } // end of setPackageType
  
  /**
   * To get Package Type
   */
  def getPT(artNr: Int, gebiNr: Int, con: Connection, pStmt: PreparedStatement): String = {
    var pt = ""
    var rs: java.sql.ResultSet = null
    try {
      pStmt.setDate(1, DateUtil.getCurrentDate())
      pStmt.setInt(2, artNr)
      pStmt.setInt(3, gebiNr)
      rs = pStmt.executeQuery()
      while (rs.next()) {
        pt = rs.getString("pt")
      } //end of while
    } catch {
      case e: Exception =>
        log.error(" getPT() falied ", e)
        throw e
    } finally {
      if (rs != null) rs.close()

    }
    pt
  } //end of getPT
 
  def bubpPriceQuery(): String = {
    val bubpQry = """
          select   mvld.stgrp_eur  as bubpPrice   
          from  li_lts_bewertung_ek_preis ll                                            
                 ,  ma_var_lief_dat mvld   --zb_temp_calc_bubp  mvld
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
  
  
   def getScheduleListQry: String ={
     
     val scheduleListQry = """

select po.preord_id salespreordId, 
       po.store_sales_from SalesFrom,
       po.store_sales_to SalesTo,
       po.store_capture_from CapFrom,
       po.store_capture_to CapTo,
       po.cot Cot,
       po.curr_week CurrWeek,
       po.sales_desc Description      
       from zb_pre_order po
        where 1 = 1 
  and po.status = 'PUB'
   and po.eksg_xd_id = ?
   """
     scheduleListQry
}
  

  val capturingPeriodAndDescriptionQry = """
select distinct po.store_sales_from SalesFrom,
       po.store_sales_to SalesTo, 
       po.store_capture_from SalesCapFrom, 
       po.store_capture_to SalesCapTo, 
       
       po.sales_desc SalesDesc, 
       po.status Status,
       po.cot cot,
       po.preord_id preord_id
  from zb_pre_order po, 
       zb_pre_order_avg poa, 
       zb_pre_order_avg_deldays pod
where 1 = 1 
   and po.preord_id = poa.preord_id
   and poa.preord_avg_id = pod.preord_avg_id
   and po.status='PUB'   
   and po.eksg_xd_id = ?
   
  """

  val getStoresalesFromTO = """ select store_sales_from,store_sales_to from ZB_PRE_ORDER where eksg_xd_id=(select eksg_xd_id  from zb_eksg_xd where eksg=?)"""

  val QueryForArtDelStoreInfoList = """select po.preord_id salespreordId, 
       poa.preord_avg_id PreordAvgId,
       pod.preord_dd_id PreordDdId,
       pos.preord_store_id PreordStoreId,
       pod.sales_delday salesday,
       pod.store_delday storeday,
       pod.dc_delday dcdelday, 
       pos.lager_lief_nr dcNr,
       pos.hier_lfd hier_lfd,
       poa.projekt_xd_id projid, 
       poa.art_nr ArtNr,
       poa.projektartikel_xd_id proArtId, 
       poa.var Var,
       poa.ek_gebi_nr Gebi,
       pos.soll_menge ordQty,
       pod.store_delday SalesFrom, 
       pod.sales_delday SalesTo,
       poa.special_price specialpr, 
       poa.buying_price buyingpr, 
       poa.comments comments,
       poa.proj_typ proj_type,
       poa.preferred_lief_nr,
       poa.target_qty,
       poa.store_list,pod.is_exported   
  from zb_pre_order_avg_deldays pod,
       zb_pre_order_avg poa,
       zb_pre_order po,
       zb_pre_order_avg_dd_stores pos
where 1 = 1 
   and po.preord_id = poa.preord_id
   and poa.preord_avg_id = pod.preord_avg_id
   and pod.preord_dd_id = pos.preord_dd_id(+)
   and po.eksg_xd_id = ?
   and po.preord_id =? 
"""

  /* val artDelDaySupplierInfoQuery= """select 
         ma.art_nr
        ,ma.var 
        ,ma.gebi_nr 
        ,ma.lief_nr
        ,ma.sperr_stat
        ,ma.hier_lfd 
        ,ma.gueltig_ab
        ,ma.gueltig_bis
         from ma_hier_var_gebi_lief_dat ma
              ,zb_temp_artvargebi zta
        where   1               = 1  
          AND  ma.art_nr       = zta.art_nr 
        AND ma.var           = zta.var 
        AND ma.gebi_nr       = zta.gebi_nr 
            AND (  ma.hier_lfd =0 OR  ma.hier_lfd IN (SELECT zv.hier_lfd FROM zb_vl zv WHERE  zv.kz_aktiv =1  ) ) 
          AND ma.sperr_stat   =0
                AND  not exists  (SELECT zl.lief_nr from zb_laeger zl  where zl.lief_nr = ma.lief_nr)
                AND  not exists  (SELECT ats.wert_von  from am_t_steuerung ats  
                                  where to_number(wert_von) = ma.lief_nr
                                    and  upper(dg_name) like '%MDL%'
                                 )"""

}*/

  val artDelDaySupplierInfoQuery = """SELECT   distinct
      lief.art_nr             AS artNr
      ,lief.var               AS varNr 
      ,lief.gebi_nr           AS gebiNr
      ,li.lief_nr             AS suppNr 
      ,upper(li.match_name)   AS suppName
      FROM li_lieferant li,  
      li_allg liallg,  
      ma_var_gebi_lief lief,  
      ma_gebinde gebi,
      ma_hier_var_gebi_lief_dat ma    
      
      WHERE 1               = 1   
      AND   gebi.art_nr        = lief.art_nr 
      AND gebi.gebi_nr       = lief.gebi_nr 
      AND gebi.kz_ek         = 1 
      
      AND lief.lief_nr       = liallg.lief_nr 
      AND lief.lief_nr       = li.lief_nr 
      AND liallg.loesch_kz   = 0 
      
      AND lief.art_nr        = ma.art_nr 
      AND lief.var           = ma.var 
      AND lief.gebi_nr       = ma.gebi_nr 
      AND lief.lief_nr       = ma.lief_nr 
      and ma.art_nr=?
      and ma.var=?
      and ma.gebi_nr =?
  
      AND (  ma.hier_lfd =0 OR  ma.hier_lfd IN (SELECT zv.hier_lfd FROM zb_vl zv WHERE  zv.kz_aktiv =1  ) ) 
          AND ma.sperr_stat   <= 2
                AND  not exists  (SELECT zl.lief_nr from zb_laeger zl  where zl.lief_nr = ma.lief_nr)
                AND  not exists  (SELECT ats.wert_von  from am_t_steuerung ats  
                                  where to_number(wert_von) = ma.lief_nr
                                    and  upper(dg_name) like '%MDL%'
                                 )
        AND liallg.lief_art not in('I','L')
      
      AND not exists  (SELECT zl.lief_nr from zb_laeger zl  where zl.lief_nr = li.lief_nr)
      AND ma.sperr_stat   =0
      AND trunc(sysdate) BETWEEN trunc(liallg.gueltig_ab) AND trunc(liallg.gueltig_bis)
"""
 /* Query tO get MOQ and FACTOR for the  article and Supplier  */
  def artSuppMOQFactorQuery(): String = {
    val suppMoqQry = """
         select   nvl(mhve.miab_menge,1) AS moq
                 ,nvl( mhve.vielf_kz,1)  AS isMultiple 
         from ma_hier_var_ek_gebi_lief_dt mhve
        where 1               = 1      
            and trunc(sysdate) between trunc(mhve.gueltig_ab) and  trunc(mhve.gueltig_bis) 
            and   (   mhve.hier_lfd =0 OR  
                  mhve.hier_lfd IN (SELECT hier_lfd FROM zb_vl WHERE  kz_aktiv =1  ) 
                  ) 
          and  art_nr  = ?
          and  var     = ?
          and  gebi_nr = ?
          and  lief_nr =  ?
          ORDER BY mhve.hier_lfd DESC
      """
    suppMoqQry
  }
  
   
  
  val insertStoreInfoQuery = """insert into zb_pre_order_avg_dd_stores (preord_store_id,preord_dd_id,hier_lfd,soll_menge,lager_lief_nr,
      erst_pers_nr,erst_dat,aend_pers_nr,letz_aend_dat) values(?,?,?,?,?,?,?,?,?) """
  val insertSupplierInfoQuery = """insert into zb_pre_order_supp_qty (preord_supp_qty_id,preord_dd_id,lager_lief_nr,lief_nr,ordered_qty,
      erst_pers_nr,erst_dat,aend_pers_nr,letz_aend_dat,art_price) values(?,?,?,?,?,?,?,?,?,?)"""
  
  val getPreOrderSupplierIDQuery = """SELECT ZB_PRE_ORD_SUPP_QTY_SEQ.NEXTVAL as pre_order_supp_id FROM dual"""
  val getPreOrderStoreIDQuery = """SELECT ZB_PRE_ORDER_AVG_DD_STORE_SEQ.NEXTVAL as pre_order_Store_id FROM dual"""
  val qryUpdateStoreInfoDetails = """ update zb_pre_order_avg_dd_stores set soll_menge =?,erst_pers_nr=?  where preord_store_id=? and preord_dd_id=? """
  val qryUpdateSupplierInfoDetails ="""update zb_pre_order_supp_qty set ordered_qty=?,erst_pers_nr=?, art_price=? where preord_dd_id=? and preord_supp_qty_id=?"""
  val checkSTASProEligible4ExpQuery = """select 1 as cnt from dual where exists (
      select null from  ZB_BKZ_VERTEILUNG zbv, zb_bestellung zb,zb_projekte_xd zpx, zb_projektartikel_xd zpart
    where zb.tid = zbv.tid
    and zb.bestell_dat = trunc(?)
    and zb.liefer_dat = trunc(?)
    and zb.bestell_typ = 'PRED'
    and zpart.art_nr = zbv.art_nr
    and zpart.var    = zbv.var
    and zpart.gebi_nr = zbv.gebi_nr
    and zpart.PROJEKT_XD_ID = zpx.PROJEKT_XD_ID 
      and zpart.projektartikel_xd_id=zbv.projektartikel_xd_id
      and trunc(?) between zpart.gueltig_ab and zpart.gueltig_bis
      and trunc(?) between zpx.zeitr_von and zpx.zeitr_bis
    and zpx.projekt_xd_id = ?
    
     and (nvl(zbv.STATUS_EXPORT_STORE,'NEW') in ('NEW') or NVL(zbv.STATUS_EXPORT_MDLS,'NEW') in ('NEW'))
    and ((zbv.akt_menge_1 > 0 or zbv.akt_menge_2 > 0 or zbv.akt_menge_3 > 0 or zbv.akt_menge_4 > 0) or(zbv.soll_menge_1 > 0
    or zbv.soll_menge_2 > 0 or zbv.soll_menge_3 > 0 or zbv.soll_menge_4 > 0))
      )"""
   
    var checkExpStatusQry = """ 
    select 1 as cnt from dual where exists (
      select null from  zb_t_export_steuerung_xd
       where exp_typ in (?, ?) 
             and trunc(bestell_dat) = trunc( ? )
             and trunc(liefer_dat)  = trunc( ? )    
               and ERSTE_ZWEITE_LIEF_KZ  = ?
               and PROJECT_XD_ID = ?
               and vl_hier_lfd = ?   
      )  
    """ 
     /**
   * Missing article info from zb_artikel_view table
   */
  val artInfoQry = """
                        select 
            art.art_bez as artDesc,art.gebi content_bundle
              ,art.sg_nummer  sgNr
              ,art.gebi content_bundle 
              ,art.sorten_text sorttext
              ,art.groessen_text sizetext
              ,pa.werbe_info as promotion,ZB150K01.getSubsysNr(art.art_nr, art.var, art.gebi_nr, ?, ?)  subsys
            from zb_artikel_view  art , ZB_PROJEKTARTIKEL_XD pa
            where  1=1
            and rownum  = 1 
            and art.art_nr  = ?
            and art.var     = ?
            and art.gebi_nr = ?
              and pa.art_nr = art.art_nr   
                  and pa.var =art.var
                  and pa.gebi_nr=art.gebi_nr
              and trunc(?) BETWEEN art.maj_gueltig_ab AND art.maj_gueltig_bis
                  and trunc(?) BETWEEN art.mam_gueltig_ab AND art.mam_gueltig_bis
                  and trunc(?) BETWEEN art.max_gueltig_ab AND art.max_gueltig_bis
            """
  /*
  * Query to get the gebiQty,salesBdl and buyingBdl
  */
  val artBdlInfoQry = """
        select 
         gebi as buyingBdlQty
        from ma_gebinde
        where 1 =1 
        and  art_nr = ?
          and gebi_nr = ? 
          """
  /*
  * Query to get Packaging Type
  */
  val packageTypeQry = """
    select UC4_VERP_ART  as pt
       from  MA_GEBI_LOG_DAT
       where 1=1 
       and trunc( ?) between trunc( gueltig_ab) and trunc( gueltig_bis) 
       and art_nr = ?
       and gebi_nr = ?
   """

  val getProc5SuppliersQuery = """       SELECT distinct p.lief_nr suppliers
         FROM zb_ma_nww_aufl_dat ma,
                 ma_nww_hier_var_geb_lief_dt p
        WHERE 1=1
          AND TRUNC(sysdate) BETWEEN ma.gueltig_ab AND ma.gueltig_bis
          AND TRUNC(sysdate) BETWEEN p.gueltig_ab AND p.gueltig_bis
          AND ma.sperr_stat   = 0
          AND ma.aktiv_status = 0
          and ma.art_nr       = p.art_nr
          AND ma.var          = p.var
          AND ma.ek_gebi_nr   = p.gebi_nr
          and P.LIEF_NR       = MA.LIEF_NR
          AND p.hier_lfd    in   (ma.hier_lfd, (SELECT hier_lfd
                                     FROM ZB_VL
                                    WHERE 1              = 1
                                      AND sub_in_hier_lfd IS NULL
                                      and KZ_AKTIV         = 1
                                  ))
          and beschaf_kz    = 5
          and ma.hier_lfd   = ?
          and ma.art_nr = ?
          and ma.var = ? 
          and ma.ek_gebi_nr = ?
          and ma.lief_nr not in (select lief_nr from zb_laeger)
"""


 
}