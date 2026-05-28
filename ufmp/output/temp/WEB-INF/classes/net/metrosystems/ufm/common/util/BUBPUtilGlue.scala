package net.metrosystems.ufm.common.util

import java.sql.CallableStatement
import java.sql.Connection
import java.sql.PreparedStatement
import java.sql.ResultSet
import scala.annotation.serializable
import java.sql.SQLException
import net.metrosystems.base.persistence.DBGlue
import net.metrosystems.base.util.DateUtil
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.RootApp
import net.metrosystems.base.util.DateUtil.toSqlDate
import java.math.BigDecimal
import java.util.Date

@serializable
class BUBPUtilGlue {
  /**
   * Performs terminate functionality: UFM-457
   */
  def terminateProcess(artNr: Int, varNr: Int, validFrom: Date,validTo: Date, supplierNo: Int, userID: String, bubp: Float): Int = {
    var stmt: CallableStatement = null
    var result = 0
    val con = RootApp.datasource.getConnection()
    try {
      log.debug("Start terminateProcess ...")
      con.setAutoCommit(false)
      val timestamp = String.format("%1$te.%1$tm.%1$tY %1$TH:%1$TM:%1$TS", new Date());
      val queryString = new StringBuffer();
      queryString.append("{call BD002K00.termin( ");
      queryString.append("?, "); // 01. po_fret            in out number,  
      queryString.append("?, "); // 02. pi_solve_conflict  in     number,  
      queryString.append("?, "); // 03. pi_visible         in     varchar2,  
      queryString.append("?, "); // 04. pi_gap             in     varchar2,
      queryString.append("?, "); // 05. pi_export          in     varchar2,
      queryString.append("?, "); // 06. pi_history         in     varchar2,
      queryString.append("?, "); // 07. pi_ident           in     varchar2,
      queryString.append("?, "); // 08. pi_art             in     number,       
      queryString.append("?, "); // 09. pi_rec_status      in     varchar2,
      queryString.append("?, "); // 10. pi_table           in     varchar2,
      queryString.append("?, "); // 11. pi_gueltig_ab      in     date,
      queryString.append("?, "); // 12. pi_gueltig_bis     in     date,
      queryString.append("?, "); // 13. pi_gueltig_ab_alt  in     date,
      queryString.append("?, "); // 14. pi_gueltig_bis_alt in     date,
      queryString.append("?, "); // 15. pi_timestamp       in     varchar2,
      queryString.append("?, "); // 16. pi_keycount        in     number,
      queryString.append("?, "); // 17. pi_key_name1       in     varchar2,
      queryString.append("?, "); // 18. pi_key_name2       in     varchar2,
      queryString.append("?, "); // 19. pi_key_name3       in     varchar2,
      queryString.append("?, "); // 20. pi_key_name4       in     varchar2,
      queryString.append("?, "); // 21. pi_key_name5       in     varchar2,
      queryString.append("?, "); // 22. pi_key_name6       in     varchar2,
      queryString.append("?, "); // 23. pi_key_name7       in     varchar2,
      queryString.append("?, "); // 24. pi_key_name8       in     varchar2,
      queryString.append("?, "); // 25. pi_key_name9       in     varchar2,
      queryString.append("?, "); // 26. pi_key_name10      in     varchar2,
      queryString.append("?, "); // 27. pi_key_value1      in     varchar2,
      queryString.append("?, "); // 28. pi_key_value2      in     varchar2,
      queryString.append("?, "); // 29. pi_key_value3      in     varchar2,
      queryString.append("?, "); //  30. pi_key_value4      in     varchar2,
      queryString.append("?, "); //  31. pi_key_value5      in     varchar2,
      queryString.append("?, "); //  32. pi_key_value6      in     varchar2,
      queryString.append("?, "); //  33. pi_key_value7      in     varchar2,
      queryString.append("?, "); //  34. pi_key_value8      in     varchar2,
      queryString.append("?, "); //  35. pi_key_value9      in     varchar2,
      queryString.append("?, "); //  36. pi_key_value10     in     varchar2,
      queryString.append("?  "); // 37. pi_filter_key      in     varchar2 default null);
      queryString.append(")} ");

      stmt = con.prepareCall(queryString.toString());

      stmt.registerOutParameter(1, java.sql.Types.DECIMAL); //  01. po_fret            in out number,
      stmt.setBigDecimal(2, new BigDecimal(2)); //  02. pi_solve_conflict  in     number,
      stmt.setString(3, "FALSE"); //  03. pi_visible         in     varchar2,
      stmt.setString(4, "TRUE"); // 04. pi_gap             in     varchar2,
      stmt.setString(5, "TRUE"); // 05. pi_export          in     varchar2,
      stmt.setString(6, "FALSE"); //  06. pi_history         in     varchar2,
      stmt.setString(7, "MA"); // 07. pi_ident           in     varchar2,
      stmt.setBigDecimal(8, new BigDecimal(2)); //  08. pi_art             in     number, -- pi_verarb
      stmt.setString(9, "BATCH"); //  09. pi_rec_status      in     varchar2,
      stmt.setString(10, "MA_VAR_LIEF_DAT"); // 10. pi_table           in     varchar2,
      stmt.setDate(11, toSqlDate(validFrom)); // 11. pi_gueltig_ab      in     date,

      stmt.setDate(12, toSqlDate(validTo)); // 12. pi_gueltig_bis     in     date,
      stmt.setDate(13, null); //  13. pi_gueltig_ab_alt  in     date,
      stmt.setDate(14, null); //  14. pi_gueltig_bis_alt in     date,
      stmt.setString(15, timestamp); // 15. pi_timestamp       in     varchar2,
      stmt.setBigDecimal(16, new BigDecimal(3)); // 16. pi_keycount        in     number,
      stmt.setString(17, "ART_NR"); //  17. pi_key_name1       in     varchar2,
      stmt.setString(18, "VAR"); // 18. pi_key_name2       in     varchar2,
      stmt.setString(19, "LIEF_NR"); // 19. pi_key_name3       in     varchar2,
      stmt.setString(20, null); //  20. pi_key_name4       in     varchar2,
      stmt.setString(21, null); //  21. pi_key_name5       in     varchar2,
      stmt.setString(22, null); //  22. pi_key_name6       in     varchar2,
      stmt.setString(23, null); //  23. pi_key_name7       in     varchar2,
      stmt.setString(24, null); //  24. pi_key_name8       in     varchar2,
      stmt.setString(25, null); //  25. pi_key_name9       in     varchar2,
      stmt.setString(26, null); //  26. pi_key_name10      in     varchar2,
      stmt.setString(27, artNr.toString()); // 27. pi_key_value1      in     varchar2,         
      stmt.setString(28, varNr.toString()); // 28. pi_key_value2      in     varchar2,         
      stmt.setString(29, supplierNo.toString()); // 29. pi_key_value3      in     varchar2,         
      stmt.setString(30, null); //  30. pi_key_value4      in     varchar2,
      stmt.setString(31, null); //  31. pi_key_value5      in     varchar2,
      stmt.setString(32, null); //  32. pi_key_value6      in     varchar2,
      stmt.setString(33, null); //  33. pi_key_value7      in     varchar2,
      stmt.setString(34, null); //  34. pi_key_value8      in     varchar2,
      stmt.setString(35, null); //  35. pi_key_value9      in     varchar2,
      stmt.setString(36, null); //  36. pi_key_value10     in     varchar2,
      stmt.setString(37, null); //  37. pi_filter_key      in     varchar2 default null);
      stmt.execute();
      val longResult = stmt.getBigDecimal(1).longValue();

      if (!(longResult == 0 || longResult == 1 || longResult == 99)) {
        val firstParam = artNr.toString();
      }
      if (insertModifiedBUBPPMInfo(artNr,varNr,supplierNo,validFrom,validTo, userID, bubp, timestamp,con)) result = 0
      con.commit()
    } catch {
      case sqlE: SQLException => {
        log.error("terminateProcess() operation isfailed")
        con.rollback()
        throw sqlE
      }
      case e: Exception => {
        log.error("terminateProcess() operation is failed")
        con.rollback()
        throw e
      }
    } finally {
      if (stmt != null) stmt.close()
      if (con != null) con.close()
    } //end of finally 
    result
  } //end of terminateProcess
  
   //calculates price in DM from Price in EURO
  def euroPrice(price: Float): BigDecimal = {
    if (price != 0f) new BigDecimal(new BigDecimal(price).doubleValue() * 1.95583).setScale(4, BigDecimal.ROUND_HALF_UP) else null
  }
  
   /**
   * To insert the records with given BUBP to DB
   */
  def insertModifiedBUBPPMInfo(artNr: Int, varNr: Int, supplierNo: Int, validFrom: Date,validTo: Date, userID: String, bubp: Float, date:String, con: Connection): Boolean = {
    var result = false
    var pStmt: PreparedStatement = null
    try {
      log.debug("insertModifiedPMInfo Query " + insertPiceMaintenanceQuery)
      pStmt = con.prepareStatement(insertPiceMaintenanceQuery)
      pStmt.setInt(1, artNr)
      pStmt.setInt(2, varNr)
      pStmt.setInt(3, supplierNo)
      pStmt.setDate(4, toSqlDate(validFrom))
      pStmt.setDate(5, toSqlDate(validTo))
      pStmt.setString(6, date)
      pStmt.setString(7, userID.substring(0, 11)) //aend_pers_nr
      pStmt.setBigDecimal(8, euroPrice(bubp))
      pStmt.setBigDecimal(9, new BigDecimal(bubp.toString()))
      pStmt.setInt(10, Integer.valueOf(2))
      pStmt.execute()
      result = true
    } catch {
      case sqlE: SQLException => {
        log.error("insertModifiedBUBPPMInfo def is failed")
        throw sqlE
      }
      case e: Throwable => {
        log.error("insertModifiedBUBPPMInfo def is failed")
        throw e
      }
    } finally {
      if (pStmt != null) pStmt.close()
    } //end of try
     result
  } //insertModifiedBUBPPMInfo

  /**
   * To update the given BUBP to DB
   */
  def updateModifiedBubpInfo(artNr: Int, varNr: Int, validFrom: Date, validTo: Date, supplierNo: Int, userID: String, bubp: Float): Int = {
    var result = 0
    var pStmt: PreparedStatement = null
    val con = RootApp.datasource.getConnection()
    try {
      log.debug(" updateModifiedPMInfo statement prepared" + updatePiceMaintenanceQuery)
      con.setAutoCommit(false)
      pStmt = con.prepareStatement(updatePiceMaintenanceQuery)
      /* To set the price maintenance fields */
      pStmt.setBigDecimal(1, euroPrice(bubp))
      pStmt.setBigDecimal(2, new BigDecimal(bubp.toString()))
      //pStmt.setDate(3, toSqlDate())
      pStmt.setString(3, userID.substring(0, 11)) //aend_pers_nr
      /* ** where Clause **  */
      pStmt.setInt(4, artNr)
      pStmt.setInt(5, varNr)
      pStmt.setInt(6, supplierNo)
      pStmt.setDate(7, toSqlDate(validFrom))
      pStmt.setDate(8, toSqlDate(validTo))
      pStmt.executeUpdate()
      con.commit()
    } catch {
      case sqlE: SQLException => {
        log.error("updateModifiedBubpInfo is failed")
        con.rollback()
        throw sqlE
      }
      case e: Throwable => {
        log.error("updateModifiedBubpInfo is failed")
        con.rollback()
        throw e
      }
    } finally {
      if (pStmt != null) pStmt.close()
      if (con != null) con.close()
    } //end of try

    result
  } //updateModifiedBubpInfo

/*SQL Queries*/
   val insertPiceMaintenanceQuery = """ 
                     insert into ma_var_lief_dat 
                                    (ART_NR,VAR,
                                     LIEF_NR,
                                     GUELTIG_AB,
                                     GUELTIG_BIS,
                                     LETZ_AEND_DAT,
                                     AEND_PERS_NR,
                                     STGRP,
                                     STGRP_EUR,
                                     STGRP_UKZ) 
                                      values 
                                      (?,?,?,?,?,TO_TIMESTAMP(?,'DD.MM.YYYY HH24:MI:SS'),?,?,?,?)
                    """
   
   //UpadtePiceMaintenanceQuery 
  val updatePiceMaintenanceQuery = """  
                        update ma_var_lief_dat set 
                                      STGRP = ? , 
                                      STGRP_EUR = ?, 
                                      LETZ_AEND_DAT=sysdate, 
                                      AEND_PERS_NR=? 
                                      where 1=1
                                      and art_nr = ? 
                                      and var = ? 
                                      and LIEF_NR=? 
                                      and GUELTIG_AB = ? 
                                      and GUELTIG_BIS = ? 
                    """
  
} //End of BUBPUtilGlue