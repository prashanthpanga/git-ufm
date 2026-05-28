package net.metrosystems.ufm.generalparameter.entity

import java.sql.{ ResultSet, SQLException, Types }

import scala.annotation.serializable
import scala.collection.mutable.{ HashMap, ListBuffer }

import net.metrosystems.base.persistence.DBGlue
import net.metrosystems.base.util.DateUtil
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.RootApp

@serializable
class InterfacesTabGlue extends DBGlue[InterfacesEntity] {
  
  def defaultMapping = (rs: ResultSet) => new InterfacesEntity(rs.getBoolean("MovieEnable"))

  /**
   * To load the existing Interfaces.
   */
  def loadInterfaces(): InterfacesEntity = {
    val con = RootApp.datasource.getConnection()
    var ifsEntity = new InterfacesEntity(false)

    try {
      val stmnt = con.prepareStatement("select NAME, N_VALUE, C_VALUE from c02_parameters where name = 'MOVIE_RESPONSE'")
      val rs = stmnt.executeQuery()
      val param = new HashMap[String, Any]

      if (rs.next()) {
        val nVal = rs.getObject("N_VALUE")
        val cVal = rs.getObject("C_VALUE")
        matchName( nVal, cVal, ifsEntity)
      } //end of while
    } catch {
      case sqlE: SQLException => {
        log.error("Load Interfaces failed:", sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("Load Interfaces failed:", e)
        throw e
      }
    } finally {
      if (con != null) con.close()
    } //end of try
    ifsEntity
    ifsEntity
  } //end of loadInterfaces


  /**
   * To save the given Interfaces to the DB
   */
  def save(entity: InterfacesEntity, changedAttrLi: String): Boolean = {
    val con = RootApp.datasource.getConnection()
    var isSaveSuccess = false

    try {
      var updateStmt = "update c02_parameters set N_VALUE = ? , C_VALUE = ? where name = ? "
      val pstmt = con.prepareStatement(updateStmt)
      var noOfUpdatedRec = 0
      
      if (entity.MovieEnable) {
        pstmt.setNull(1, Types.INTEGER);
        pstmt.setString(2, "J")
        pstmt.setString(3, "MOVIE_RESPONSE")
      } else {
        pstmt.setNull(1, Types.INTEGER);
        pstmt.setString(2, "N")
        pstmt.setString(3, "MOVIE_RESPONSE")
      }
      noOfUpdatedRec = pstmt.executeUpdate()

      isSaveSuccess = true

    } catch {
      case sqlE: SQLException => {
        log.error("Save Interfaces failed:", sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("Save Interfaces failed:", e)
        throw e
      }
    } finally {
      log.info("Save Interfaces  status:" + isSaveSuccess)
      if (con != null) con.close()
    } //end of try

    isSaveSuccess
  } //end of save

  def loadAll() = List(loadInterfaces)
  def load(id: Int) = loadInterfaces

  /* 
    To get CValue from c02_Parameters table and Enable/Disable the Check-box in accordance to it
   */
  def matchName(nValue: Any, cValue: Any, entity: InterfacesEntity) =  { 
  cValue match{
    case "J" => entity.MovieEnable_=(true)
    case _ =>  entity.MovieEnable_=(false)
  }
  } //end of matchName

/**
   * To get the status of a given parameter
   * which will check in c02_parameters table.
   */
  def getValue(paramName: String, isCharVal: Boolean = false): Boolean = {
    var isExists = false
    if (paramName != null && paramName.trim().nonEmpty) {
      val con = RootApp.datasource.getConnection()
      var ifsEntity = new InterfacesEntity(false)

      try {
        val query = "select NAME, N_VALUE, C_VALUE from c02_parameters where name in ('" + paramName.trim() + "')"
        val stmnt = con.prepareStatement(query)
        log.debug("Query in getValue:" + query)

        val rs = stmnt.executeQuery()
        val param = new HashMap[String, Any]

        var nVal: Object = null
        var cVal: Object = null
        while (rs.next()) {
          nVal = rs.getObject("N_VALUE")
          cVal = rs.getObject("C_VALUE")
        } //end of while

        paramName match {
          case "MOVIE_RESPONSE"     => if (cVal != null && (cVal == "J")) isExists = true
          case _                      => isExists = false
        }

        isExists
      } catch {
        case sqlE: SQLException => {
          log.error("getValue is failed:", sqlE)
          throw sqlE
        }
        case e: Throwable => {
          log.error("getValue is failed:", e)
          throw e
        }
      } finally {
        if (con != null) con.close()
      } //end of try
    }
    isExists
  } //end of getValue
} //end of InterfacesTabGlue