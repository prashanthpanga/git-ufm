package net.metrosystems.ufm.ordermaintenance.entity
import scala.collection.mutable.ListBuffer
import java.sql.Connection
import java.sql.CallableStatement
import net.metrosystems.base.web.RootApp
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.ufm.common.calc.ArtVarGeb
import java.sql.SQLException
import java.util.Date
import net.metrosystems.base.util.DateUtil
import java.sql.PreparedStatement
import java.sql.ResultSet
import net.metrosystems.base.web.RootAppConstants.STATUS_ILAND
import net.metrosystems.ufm.project.entity.ProjectEntity
import net.metrosystems.base.web.RootAppConstants

class OMUtilGlue() {
     
  def projectMapping = (rs: ResultSet) => ProjectEntity(rs.getString("proName"),
    rs.getInt("puar"),
    rs.getDate("validUntil"),
    rs.getDate("validFrom"),
    rs.getString("status"),
    rs.getLong("proId"),
    rs.getLong("proVl"),
    rs.getBoolean("holiday"),
    rs.getInt("proType"),
    rs.getBoolean("isSplitAllowed"),
    rs.getBoolean("expAllow"),
     rs.getString("portTime1"),
    rs.getString("portTime2"),
    rs.getString("COT1"),
    rs.getString("COT2"),
    
    rs.getBoolean("isAutoExpAllowed"),
    rs.getBoolean("PUSH_THROUGH"),
    rs.getBoolean("WS_EXPORT"),
    rs.getFloat("moqPercentage"),
    rs.getInt("AUTOEXP_PORT1_STATUS"),
   rs.getInt("AUTOEXP_PORT2_STATUS"))

  /**To get the moq and  factor   for that DC and article */
  def getDCMOQAndFactor(avg: ArtVarGeb, dcNo: Int): (Float, Float) = {
    var result: (Float, Float) = (0f, 0f)
    var con: Connection = null
    var stmt: CallableStatement = null
    try {
      con = RootApp.datasource.getConnection()
      stmt = con.prepareCall("{call zb020k01.GET_MIAB_MENGE_VIELFACH(?,?,?,?,?,?,?,?)}")
      /* set the input values */
      stmt.setInt(1, avg.artNo)
      stmt.setInt(2, avg.varNo)
      stmt.setInt(3, avg.gebNo)
      stmt.setInt(4, RootApp.vl_HierLfd)
      stmt.setInt(5, dcNo)
      stmt.setDate(6, new java.sql.Date(new java.util.Date().getTime()));

      /* Register the output values */
      stmt.registerOutParameter(7, java.sql.Types.INTEGER)
      stmt.registerOutParameter(8, java.sql.Types.INTEGER)

      /* Execute the procedure call */
      stmt.execute();

      /* Fetch the result from the out parameters */
      result = (stmt.getFloat(7), stmt.getFloat(8))
    } catch {
      case e: Exception => log.error("OMUtilityGlue() =>  getDCMOQAndFactor() failed ", e)
    } finally {
      if (stmt != null) stmt.close()
      if (con != null) con.close()
    }

    result
  } //end of getMOQAndFactor

  /**To get the moq and  factor   for that DC and article */
  def getSuppMOQAndFactor(avg: ArtVarGeb, suppNo: Int): (Float, Boolean) = {
    var con: Connection = null
    var rs: java.sql.ResultSet = null
    var result: (Float, Boolean) = (1f, false)
    var pStmt: PreparedStatement = null
    try {
      con = RootApp.datasource.getConnection()
      pStmt = con.prepareStatement(artSuppMOQFactorQuery())
      /* set the input values */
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
        log.error(" OMUtilityGlue() =>getSuppMOQAndFactor()  failed:", sqlE)
        throw sqlE
      }
      case e: Exception => {
        log.error(" OMUtilityGlue() => getSuppMOQAndFactor()  failed:", e)
        throw e
      }
    } finally {
      if (rs != null) rs.close()
      if (pStmt != null) pStmt.close()
      if (con != null) con.close()
    } //end of finally
    result
  } //end of getSuppMOQAndFactor

  /* To get the bubp price value  */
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

  /*To get    the split information at store level  */
  def getIsSplitAllowed(storeHierLfd: Int): Int = {
    var rs: java.sql.ResultSet = null
    var kz_liefersplit = 0
    var con: Connection = null
    var pSplitStmt: PreparedStatement = null
    try {
      con = RootApp.datasource.getConnection()
      pSplitStmt = con.prepareStatement(isSplitAllowedQry())
      pSplitStmt.setInt(1, storeHierLfd)
      rs = pSplitStmt.executeQuery()
      while (rs.next()) {
        kz_liefersplit = rs.getInt("kz_liefersplit")
      } //end of while
    } catch {
      case e: Exception =>
        log.error(" OMUtilityGlue() =>  getisSplitAllowed() falied ", e)
        throw e
    } finally {
      if (rs != null) rs.close()
      if (pSplitStmt != null) pSplitStmt.close()
      if (con != null) con.close()
    }
    //liResult.append(1) --For testing
    kz_liefersplit
  } //end of getisSplitAllowed    

  /*get the maximu split aat article level*/
  def getMaxSplitAllowed(avg: ArtVarGeb): Int = {
    var maxSplit = 0
    var con: Connection = null
    var rs: java.sql.ResultSet = null
    var maxSplitPreStmt: PreparedStatement = null
    try {
      con = RootApp.datasource.getConnection()
      maxSplitPreStmt = con.prepareStatement(maxSplitAtArtLevelQry())
      maxSplitPreStmt.setInt(1, avg.artNo)
      maxSplitPreStmt.setInt(2, avg.varNo)
      rs = maxSplitPreStmt.executeQuery()
      while (rs.next()) {
        maxSplit = rs.getInt("maxSplit")
        if (rs.wasNull()) maxSplit = 0
      } //end of while
    } catch {
      case e: Exception =>
        log.error("OMUtilityGlue() =>  getMaxSplitAllowed() falied ", e)
        throw e
    } finally {
      if (rs != null) rs.close()
      if (maxSplitPreStmt != null) maxSplitPreStmt.close()
      if (con != null) con.close()
    }
    maxSplit
  } //end of getisSplitAllowed 

  /**To get the moq and  factor   for that DC and article */
  def getSuppName(suppNo: Int): String = {
    var con: Connection = null
    var pSuppNameStmt: PreparedStatement = null
    var rs: java.sql.ResultSet = null
    var suppName = ""
    try {
      con = RootApp.datasource.getConnection()
      pSuppNameStmt = con.prepareStatement(suppNameQry())
      /* set the input values */
      pSuppNameStmt.setInt(1, suppNo)
      rs = pSuppNameStmt.executeQuery()
      while (rs.next()) {
        suppName = rs.getString("suppName")
      } //end of while  

    } catch {
      case sqlE: SQLException => {
        log.error(" OMUtilityGlue() =>getSuppName()  failed:", sqlE)
        throw sqlE
      }
      case e: Exception => {
        log.error(" OMUtilityGlue() => getSuppName()  failed:", e)
        throw e
      }
    } finally {
      if (rs != null) rs.close()
      if (pSuppNameStmt != null) pSuppNameStmt.close()
      if (con != null) con.close()
    } //end of finally
    suppName
  } //end of getSuppMOQAndFactor 

  /**
   * To get all ILAND stores hier_lfd list
   */
  def getIslandStores(con: Connection): ListBuffer[(Int, Int)] = {
    var result: ListBuffer[(Int, Int)] = new ListBuffer()
    var pstmt: PreparedStatement = null
    var rs: ResultSet = null
    try {
      log.debug(" qry4StCatagory=> " + qry4StCatagory)
      pstmt = con.prepareStatement(qry4StCatagory)
      pstmt.setString(1, STATUS_ILAND)
      val rs = pstmt.executeQuery()
      while (rs.next()) {
        result.append((rs.getInt("grId"), rs.getInt("stHierLfd")))
      } //end of while
    } catch {
      case sqlE: SQLException => {
        log.error(" OMXDREADGlue() => getIslandStores () failed :", sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("OMXDREADGlue() =>  getIslandStores ()   failed :", e)
        throw e
      }
    } finally {
      if (rs != null) rs.close()
      if (pstmt != null) pstmt.close()

    } //end of try  
    result
  } // end of setStCatagory 

  /**
   * To get the list of stores
   */
  def getDisabledSts(stgOpt: Option[Int], con: Connection): ListBuffer[Int] = {
    var result: ListBuffer[Int] = new ListBuffer[Int]
    var pstmt: PreparedStatement = null
    var rs: ResultSet = null
    try {
      log.debug(" getQry4StDisable=> " + getQry4StDisable(stgOpt) + " stgOpt" + stgOpt)
      pstmt = con.prepareStatement(getQry4StDisable(stgOpt))
      val rs = pstmt.executeQuery()
      while (rs.next()) {
        result.append(rs.getInt("stHierLfd"))
      } //end of while
    } catch {
      case sqlE: SQLException => {
        log.error(" OMXDREADGlue() => getDisableSts () failed :", sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("OMXDREADGlue() =>  getDisableSts ()   failed :", e)
        throw e
      }
    } finally {
      if (rs != null) rs.close()
      if (pstmt != null) pstmt.close()
    } //end of try  
    result
  } // end of getDisableSts

  /**Get EksgId by using puar */
  def getEksgId(puar: Int): Int = {
    var con: Connection = null
    con = RootApp.datasource.getConnection()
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
        log.error("getEksgId() operation is  failed:", sqlE)
        throw sqlE
      }
      case e: Exception => {
        log.error("getEksgId() operation is failed:", e)
        throw e
      }
    } finally {
      if (pStmt != null) pStmt.close()
      if (rs != null) rs.close()
      if (con != null) con.close()
    } //end of finally
    eksgId
  } //end of getEksgId

  def getOmFiltList(filterEnty: OMFilterEntity): OMFilterEntity = {
    var con: Connection = null
    var pStmt: PreparedStatement = null
    var filtList: OMFilterEntity = null

    if (filterEnty.ordNos != null && !filterEnty.ordNos.toString().trim().equals("")) {
      var rs: java.sql.ResultSet = null
      try {
        var listQuery = getOmFiltListQuery

        con = RootApp.datasource.getConnection()
        pStmt = con.prepareStatement(listQuery)
        log.debug("getOmFiltList:" + listQuery)
        /* set the input values */
        pStmt.setInt(1, filterEnty.ordNos.toInt)
        rs = pStmt.executeQuery()
        while (rs.next()) {
           filtList = OMFilterEntity(rs.getInt("puar"), rs.getString("projName"), rs.getString("ordTyp"), rs.getString("dcNr"), DateUtil.toUtilDate(rs.getDate("orderDay")), DateUtil.toUtilDate(rs.getDate("delDay")), null, rs.getString("ordNo"), "", "", "", "", "", "", "", supNo = rs.getString("supNo"), supName = rs.getString("supName"))
           filtList.isNotifiedOrders=if((rs.getString("ordStatus").equalsIgnoreCase(RootAppConstants.STATUS_NOTIFIED)))true else false 
        }
      } catch {
        case sqlE: SQLException => {
          log.error("getOmFiltList()  failed:", sqlE)
          //throw sqlE
        }
        case e: Exception => {
          log.error("getOmFiltList()  failed:", e)
          //throw e
        }
      } finally {
        if (rs != null) rs.close()
        if (pStmt != null) pStmt.close()
        if (con != null) con.close()
      }
    }
    filtList
  } //end of getOmFiltList

  // UFM-322: As a buyer i need to have in OM BBxD rush new process the possibility to validate the planned delivery day against the order scheme to avoid costs for additional/exceptional deliveries   
  def getOsDelday(omFilterEntity: OMFilterEntity, projectID: Int): Date = {
    var stmt: CallableStatement = null
    var con: Connection = null
    var delDate: Date = null
    if (omFilterEntity.supNo != null && !omFilterEntity.supNo.toString().trim().equals("")) {
      try {
        con = RootApp.datasource.getConnection()
        stmt = con.prepareCall("{? = call zb020k01.GET_RUSH_LIEFDAT(?,?,?,?)}")
        //set out parameters
        stmt.registerOutParameter(1, java.sql.Types.DATE)
        //set Input parameters
        stmt.setDate(2, DateUtil.toSqlDate(omFilterEntity.delDayFrom))
        log.debug("omFilterEntity.delDayFrom:" + omFilterEntity.delDayFrom)
        log.debug("DateUtil.toSqlDate(omFilterEntity.delDayFrom):" + DateUtil.toSqlDate(omFilterEntity.delDayFrom))
        stmt.setInt(3, omFilterEntity.supNo.toInt)
        if (projectID != 0)
          stmt.setInt(4, projectID)
        else stmt.setString(4, null)
        if (omFilterEntity.isRushNew){
          stmt.setInt(5, 0)
        }else{
          stmt.setInt(5, omFilterEntity.dcNo.toInt)  
        }
        
        // Execute the Function call 
        stmt.execute()
        delDate = stmt.getDate(1)
      } catch {
        case sqlE: SQLException => {
          throw sqlE
        }
        case e: Exception => {
          throw e
        }
      } finally {
        if (stmt != null) stmt.close()
        if (con != null) con.close()
      } //end of finally
    }
    delDate
  } //end of getOsDelday 
     
  /*close all the statements which are open by this connection*/
  /*def closeStatements: Unit =  { 
   // (stmt != null) match {case true => stmt.close(); case _ => /* Nothing to do*/ } 
   // (pStmt != null) match {case true => pStmt.close(); case _ => /* Nothing to do*/ } 
   // (pBUBPPriStmt != null) match {case true => pBUBPPriStmt.close(); case _ => /* Nothing to do*/ } 
   // (maxSplitPreStmt != null) match {case true => maxSplitPreStmt.close(); case _ => /* Nothing to do*/ } 
    //(pSplitStmt != null) match {case true => pSplitStmt.close(); case _ => /* Nothing to do*/ } 
    //(pSuppNameStmt != null) match {case true => pSuppNameStmt.close(); case _ => /* Nothing to do*/ }
  }*/


  ////////  SQL Statements ////////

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
  
  /* TO get Filter List based on Order Number */
  def getOmFiltListQuery(): String = {
    val omFiltQry = """
      SELECT E.EKSG puar, P.PROJEKT_NAME projName, b.BESTELL_TYP ordTyp, b.LAGER_LIEF_NR dcNr, b.BESTELL_DAT orderDay, b.LIEFER_DAT delDay, B.BESTELL_NR ordNo,B.BESTELL_STATUS ordStatus, b.lief_nr supNo, li.match_name as supName
        FROM ZB_BESTELLUNG B, ZB_EKSG_XD E, ZB_PROJEKTE_XD P, li_lieferant li  
        WHERE B.BESTELL_NR = ?
        AND B.EKSG_XD_ID = E.EKSG_XD_ID
        AND B.LIEF_NR=li.lief_nr 
        AND B.PROJEKT_XD_ID = P.PROJEKT_XD_ID  
      """
    omFiltQry
  }
  
  /*
  * Query to get split allowed at store level
  */
  def isSplitAllowedQry(): String = {
    val splitQry = """   select rb.kz_liefersplit  as kz_liefersplit 
                from zb_rt_bkz2_view rb
                where 1=1
                and trunc(sysdate) between trunc(rb.gueltig_ab) and trunc(rb.gueltig_bis)
                and hier_lfd   = ?
        
    """
    splitQry
  }
  /*Query to get maximum splits at article level  */
  def maxSplitAtArtLevelQry(): String = {

    val maxSplitQry = """     select 
              nvl(anz_teil_lief,0) as maxSplit
              from ma_var_log_dat mv 
                  where 1=1
              and trunc(sysdate) between trunc(mv.gueltig_ab) and trunc(mv.gueltig_bis)
              and art_nr =   ?
              and var    =   ?
        
    """
    maxSplitQry
  } 
  
  
  /*Query to get maximum splits at article level  */
  def suppNameQry(): String = {

    val suppNameQry = """     
              select  li.match_name as suppName 
              from li_allg liallg , li_lieferant li 
              where 1=1 
              and trunc(sysdate) between trunc(liallg.gueltig_ab) and trunc(liallg.gueltig_bis)
              and li.lief_nr = liallg.lief_nr 
              and li.lief_nr = ?  
        
    """
    suppNameQry
  }   
  
  val qry4StCatagory = """
              select a.bkz_grp_xd_id as grId,  hier_lfd as  stHierLfd  from  
             zb_bkz_grp_xd a
             ,zb_bkz_grp_zuord_xd b 
             where 1=1 
             and a.bkz_grp_xd_id    = b.bkz_grp_xd_id     
             and bkz_grp_typ        = ?
  """
  
  val getQry4StDisable = (stgIdOpt: Option[Int]) => {  
    stgIdOpt.isDefined match {
      case true => {
        """ select  distinct(hier_lfd) as  stHierLfd  from  
             zb_bkz_grp_xd a
             ,zb_bkz_grp_zuord_xd b 
             where 1=1 
             and a.bkz_grp_xd_id    = b.bkz_grp_xd_id 
                         and a.bkz_grp_xd_id != """ + stgIdOpt.get 
      }
  
      case _   => {
        """ select  distinct(hier_lfd) as  stHierLfd  from  
             zb_bkz_grp_xd a
             ,zb_bkz_grp_zuord_xd b 
             where 1=1 
             and a.bkz_grp_xd_id    = b.bkz_grp_xd_id """
      }
    }//end of isDefined check.
  }//end of qry  
  
  /**
   * To get the list of stores
   */
  def getProjects(puar: Int, dt: Option[Date]): ListBuffer[ProjectEntity] = {
    var result = new ListBuffer[ProjectEntity]
    var con: Connection = null
    var pstmt: PreparedStatement = null
    var rs: ResultSet = null
    try {
      con = RootApp.datasource.getConnection()
      log.debug(" getProjectsQry=> " + getProjectsQry())
      pstmt = con.prepareStatement(getProjectsQry())

      pstmt.setInt(1, puar)
      dt.isDefined match {
        case true => pstmt.setDate(2, DateUtil.toSqlDate(dt.get))
        case _ => pstmt.setDate(2, DateUtil.toSqlDate())
      }

      val rs = pstmt.executeQuery()
      while (rs.next()) {
        result.append(projectMapping(rs))
      } //end of while
    } catch {
      case sqlE: SQLException => {
        log.error(" getProjects() => getProjects() failed :" ,sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("getProjects() =>  getProjects()   failed :" ,e)
        throw e
      }
    } finally {
      if (rs != null) rs.close()
      if (pstmt != null) pstmt.close()
      if(con != null)con.close()
    } //end of try  
    result
  } // end of getDisableSts
  
  val getProjectsQry = () => {
    """ SELECT 
        pro.projekt_name as proName,
        TRUNC(pro.zeitr_von) as validFrom,
        TRUNC(pro.zeitr_bis) as validUntil,
        pro.status as status,
        pro.kz_feiertag_pruefung as holiday,
          pro.is_split_allowed as isSplitAllowed,
        pro.kz_sortiment_typ as proType,
        eksg.eksg as puar,
        pro.projekt_xd_id as proId,
        proVl.projekt_vl_xd_id as proVl,
          eksg.HOLD_MDLS_EXP as expAllow,
            pro.PORT1 as portTime1,
                    pro.PORT2 as portTime2,
                    pro.COT1 as COT1,
                    pro.COT2 as COT2,
                    pro.is_auto_exp_allowed as isAutoExpAllowed,
                    pro.PUSH_THROUGH as PUSH_THROUGH,
                    pro.WS_EXPORT as WS_EXPORT,
                    pro.MOQPERCENTAGE as MOQPERCENTAGE ,
                    pro.AUTOEXP_PORT1_STATUS as AUTOEXP_PORT1_STATUS,
                    pro.AUTOEXP_PORT2_STATUS as AUTOEXP_PORT2_STATUS               
    FROM 
      zb_projekte_xd  pro ,
      zb_eksg_xd eksg,
      zb_projekte_vl_XD proVl
      where 1=1
      and eksg.eksg_xd_id=pro.eksg_xd_id
      and pro.projekt_xd_id=proVl.projekt_xd_id 
            and eksg.eksg = ?
            and trunc( ? ) between trunc(pro.zeitr_von) and trunc(pro.zeitr_bis) """                     
  }//getProjs
  
} // end of OMUtilGlue 