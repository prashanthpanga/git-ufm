package net.metrosystems.ufm.generalparameter.entity

import java.sql.Connection
import java.sql.ResultSet
import java.sql.SQLException
import java.sql.Timestamp
import java.util.Date
import net.metrosystems.base.persistence.DBGlue
import net.metrosystems.base.util.StateChangeType
import net.metrosystems.base.web.RootApp
import net.metrosystems.ufm.generalparameter.service.DCSupplierInUseException
import org.springframework.stereotype.Repository
import net.metrosystems.ufm.generalparameter.domain.DCSupplier

object DCSupplierTabGlue {

  val SELECT_QUERY = """select laeger.LAGER_ID, laeger.LAGER_NAME, laeger.LIEF_NR,laeger.LAGER_SID,laeger.aggrigate_exp,laeger.stasbc0eqlbc2 from ZB_LAEGER laeger where 1 = 1 """

  //TODO change sequence
  val INSERT_QUERY = """insert into ZB_LAEGER(LAGER_ID,LAGER_NAME,LIEF_NR, erst_pers_nr,  aend_pers_nr,erst_dat, letz_aend_dat,LAGER_ID_NR,LAGER_SID,aggrigate_exp)
		values ( HAG_SEQ01.Nextval ,?,?,?,?,?,?,HAG_SEQ01.currval,?,?)"""

  val UPDATE_QUERY = """update zb_laeger set lager_name = ?, aend_pers_nr = ?, letz_aend_dat = ?,LAGER_SID=?,aggrigate_exp=? where lager_id = ? """

  val DELETE_QUERY = """delete from zb_laeger where lager_id = ? """

  val COUNT_USED_DC_QUERY = """select count(1) from zb_bestellung where LAGER_LIEF_NR = ?"""
  val COUNT_USED_DC_BY_SUPPLIER = """select count(1) from ZB_LAEGER zbl where zbl.LIEF_NR = ?"""
  val GET_SUPPLIER_NAME = """select MATCH_NAME from
								li_lieferant lieferant
								join li_allg  allg
								on  allg.lief_nr=lieferant.lief_nr
								where   lieferant.lief_nr = ?
								and  ? between  allg.gueltig_ab and allg.gueltig_bis"""
}

@Repository
class DCSupplierTabGlue extends DBGlue[DCSupplier] with Serializable {

  val defaultMapping = (rs: ResultSet) => DCSupplier(Option(rs.getLong("lager_id")),

    Option(rs.getString("lager_name")), Option(rs.getLong("lief_nr")),Option(rs.getLong("lager_SID"))
    ,rs.getBoolean("aggrigate_exp"),rs.getBoolean("stasbc0eqlbc2"),rs.getBoolean("close_on_sat"),
                                                                   rs.getBoolean("close_on_sun"),
                                                                   rs.getBoolean("close_on_hol"))

  def load(id: Int) = loadAll().head //TODO throw exc

  def save(entity: DCSupplier) = {}

  def loadAll(): List[DCSupplier] = {
    try {
      _load(DCSupplierTabGlue.SELECT_QUERY, List())
    } catch {
      case sqlE: SQLException => {
        //log.error("Load DC SUPPLIERS failed: ", sqlE)
        throw sqlE
      }
      case e: Throwable => {
        //log.error("Load DC SUPPLIERS failed: ", e)
        throw e
      }
    }
  }

  def doSync(entityList: List[DCSupplier], userId: String, conn: Connection = RootApp.datasource.getConnection()): Unit = {

    val dcListToSave = entityList.filter(_.changeType == StateChangeType.ADD)
    val dcListToUpdate = entityList.filter(_.changeType == StateChangeType.UPDATE)
    val dcListToDelete = entityList.filter(_.changeType == StateChangeType.DELETE)

    if ((!dcListToSave.isEmpty) || (!dcListToUpdate.isEmpty) || (!dcListToDelete.isEmpty)) {
      try {
        conn.setAutoCommit(false)
        if (!dcListToSave.isEmpty)
          insertAndStayOpen(dcListToSave, userId, conn)
        if (!dcListToUpdate.isEmpty)
          updateAndStayOpen(dcListToUpdate, userId, conn)
        if (!dcListToDelete.isEmpty)
          deleteAndStayOpen(dcListToDelete, conn)
          
        conn.commit()

      } finally {
        conn.close()
      }
    }
  }

  def insertAndStayOpen(entityList: List[DCSupplier], userId: String, conn: java.sql.Connection) = {
    print("'" + userId + "'")
    entityList.foreach(entity => {
      try {
        _saveAndStayOpen(DCSupplierTabGlue.INSERT_QUERY, List(entity.supplierName, "", userId, userId, new Timestamp(new Date().getTime()), new Timestamp(new Date().getTime),entity.storeNumber,if(entity.aggregateStas==true)1 else 0), conn)

      } catch {
        case sqlE: Exception => {
          //log.error("Save DC Supplier has failed: for supplier[" + entity.supplierNumber  + "]", sqlE)
          throw sqlE
        }
        case e: Exception => {
          //log.error("Save DC Supplier has failed: for supplier[" + entity.supplierNumber  + "]", e)
          throw e
        }
      }
    })
  }

  def updateAndStayOpen(entityList: List[DCSupplier], userId: String, con: java.sql.Connection) = {
    entityList.foreach(entity => {
      try {
         val aggrigate_exp=if(entity.aggregateStas==true)1 else 0
        _saveAndStayOpen(DCSupplierTabGlue.UPDATE_QUERY, List("", userId, new Timestamp(new Date().getTime()),entity.storeNumber,aggrigate_exp, entity._dcSupplierId.get), con)

      } catch {
        case sqlE: Exception => {
          //log.error("Update DC Supplier has failed: for supplier[" + entity.supplierNumber + "]", sqlE)
          throw sqlE
        }
        case e: Exception => {
          //log.error("Update DC Supplier has failed: for supplier[" + entity.supplierNumber  + "]", e)
          throw e
        }
      }
    })
  }
  
  def deleteAndStayOpen(entityList: List[DCSupplier], con: java.sql.Connection) = {
    entityList.foreach(entity => {
      try {
        if(isDCSupplierNotUsed(entity)) {
          executeAndStayOpen(() => con, DCSupplierTabGlue.DELETE_QUERY, List(entity._dcSupplierId.get))
        } else {
          throw new DCSupplierInUseException("Unable to delete. The DC supplier " + entity._supplierNumber + " is in use.")
        }
      } catch {
        case sqlE: Exception => {
          throw sqlE
        }
        case e: Exception => {
          throw e
        }
      }
    })
  }

  /**
   * This method verifies if the order is used in the order table
   * @param entity - the  dc supplier being checked
   * @return <code>true</code> if supplier is not being used , <code>false</code> otherwise
   */
  def isDCSupplierNotUsed(entity: DCSupplier): Boolean = {
    try {
      val count = _loadUntyped(DCSupplierTabGlue.COUNT_USED_DC_QUERY, List(entity.supplierNumber), (rs => rs.getLong(1)))
        .head.asInstanceOf[Long]
      count == 0
    } catch {
      case sqlE: Exception => {
        //log.error("Delete DC Supplier has failed: for supplier[" + entity.supplierNumber  + "]", sqlE)
        throw sqlE
      }
      case e: Exception => {
        //log.error("Delete DC Supplier has failed: for supplier[" + entity.supplierNumber  + "]", e)
        throw e
      }
    }
  }

  /**
   * This method verifies if there is already a DC with the same supplierNumber
   * @param supplierNumber
   * @return
   */
  def isSupplierReferredByExistingDC(supplierNumber: Long): Boolean = {
    try {
      val count = _loadUntyped(DCSupplierTabGlue.COUNT_USED_DC_BY_SUPPLIER, List(supplierNumber), (rs => rs.getLong(1)))
        .head.asInstanceOf[Long]
      count > 0	
    } catch {
      case sqlE: Exception => {
        //log.error("Can not count existing DCs for supplier [" + supplierId  + "]", sqlE)
        throw sqlE
      }
      case e: Exception => {
        //log.error("Can not count existing DCs for supplier [" + supplierId  + "]", e)
        throw e
      }
    }	
  }

  /**
   * This method  finds the name of the supplier based on the number
   * @param supplierNumber  - the supplier number
   * @return - the supplier <code>Some(name)</code>  for a given supplier or <code>None</code> if there isn't any valid one
   */
  def getSupplierName(supplierNumber: Long): Option[String] = {
    try {

      val resultList = _loadUntyped(DCSupplierTabGlue.GET_SUPPLIER_NAME, List(supplierNumber, new Date()), (rs => rs.getString(1)))
      var ret: Option[String] = if (!resultList.isEmpty) Option(resultList.head.asInstanceOf[String]) else None
      ret
    } catch {
      case sqlE: Exception => {
        throw sqlE
      }
      case e: Exception => {
        throw e
      }
    }

  }
}

