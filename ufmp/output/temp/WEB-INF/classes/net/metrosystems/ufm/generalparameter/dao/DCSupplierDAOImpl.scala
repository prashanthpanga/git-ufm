package net.metrosystems.ufm.generalparameter.dao

import scala.collection.JavaConverters.asScalaBufferConverter
import org.springframework.scala.jdbc.core.JdbcTemplate
import scala.collection.mutable.ArrayBuffer
import java.sql.Connection
import java.sql.ResultSet
import java.sql.SQLException
import java.sql.Timestamp
import java.util.Date
import net.metrosystems.ufm.generalparameter.domain.DCSupplier
import net.metrosystems.ufm.generalparameter.service.DCSupplierInUseException
import net.metrosystems.base.persistence.DBGlue
import net.metrosystems.base.web.RootApp
import org.springframework.stereotype.Repository
import net.metrosystems.ufm.generalparameter.domain.DCSupplier
import net.metrosystems.base.persistence.DBGlue
import net.metrosystems.ufm.generalparameter.service.DCSupplierInUseException
import net.metrosystems.base.web.RootApp

import net.metrosystems.base.util.StateChangeType
import org.springframework.beans.factory.annotation.Autowired
import javax.sql.DataSource
import java.lang.{Boolean => JBoolean}


trait DCSupplierDAO {
  /**
   * Insert a list of DC Suppliers in te DB
   * @param entityList
   */
  def insertList(entityList: List[DCSupplier], userId: String):Unit
  def updateList(entityList: List[DCSupplier], userId: String)
  def deleteList(entityList: List[DCSupplier])
  
  def loadAll(): List[DCSupplier]
 
  /**
   * This method verifies if there is already a DC with the same supplierNumber
   * @param supplierNumber
   * @return
   */
  def isSupplierReferredByExistingDC(supplierNumber: Long): Boolean

  /**
   * This method  finds the name of the supplier based on the number
   * @param supplierNumber  - the supplier number
   * @return - the supplier <code>Some(name)</code>  for a given supplier or <code>None</code> if there isn't any valid one
   */
  def getSupplierName(supplierNumber: Long): Option[String]

}

object DCSupplierDAOImpl {


  val SELECT_QUERY = """select laeger.LAGER_ID, laeger.LAGER_NAME, laeger.LIEF_NR,laeger.LAGER_SID,laeger.aggrigate_exp,laeger.stasbc0eqlbc2, laeger.close_on_sat, laeger.close_on_sun, laeger.close_on_hol from ZB_LAEGER laeger where 1 = 1 """


  //TODO change sequence

  val INSERT_QUERY = """insert into ZB_LAEGER(LAGER_ID,LAGER_NAME,LIEF_NR, erst_pers_nr,  aend_pers_nr,erst_dat, letz_aend_dat,LAGER_ID_NR,LAGER_SID,aggrigate_exp,stasbc0eqlbc2,close_on_sat,close_on_sun,close_on_hol)
		values ( HAG_SEQ01.Nextval ,?,?,?,?,?,?,HAG_SEQ01.currval,?,?,?,?,?,?)"""

  val UPDATE_QUERY = """update zb_laeger set lager_name = ?, aend_pers_nr = ?, letz_aend_dat = ? ,lager_sid=? , aggrigate_exp=?, stasbc0eqlbc2=?,close_on_sat=?,close_on_sun=?, close_on_hol=? where lager_id = ? """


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
class DCSupplierDAOImpl extends DCSupplierDAO {

  var jdbcTemplate: JdbcTemplate = _

  @Autowired
  def setDataSource(dataSource: DataSource) {
    DCSupplierDAOImpl.this.jdbcTemplate = new JdbcTemplate(dataSource);
  }

  val mapping = (rs: ResultSet, i: Int) => DCSupplier(Option(rs.getLong("lager_id")),
		  													Option(rs.getString("lager_name")), 
		  													Option(rs.getLong("lief_nr")), 
                            	 Option(rs.getLong("LAGER_SID")),
                                 rs.getBoolean("aggrigate_exp"),
                                 rs.getBoolean("stasbc0eqlbc2"),
                                     rs.getBoolean("close_on_sat"),
                                     rs.getBoolean("close_on_sun"),
                                     rs.getBoolean("close_on_hol"))


  def loadAll(): List[DCSupplier] = {
    jdbcTemplate.queryAndMap(DCSupplierDAOImpl.SELECT_QUERY)(mapping).toList
  }
 
  def insertList(entityList: List[DCSupplier], userId: String):Unit = {
    print("'" + userId + "'")
    entityList.foreach(entity => {

      jdbcTemplate.update(DCSupplierDAOImpl.INSERT_QUERY, entity.supplierName, entity.supplierNumber, userId, userId, new Timestamp(new Date().getTime()), new Timestamp(new Date().getTime),entity.storeNumber,if(entity.aggregateStas==true)1 else 0,if(entity._stasBc==true)1 else 0,entity._dcSatday,entity._dcSunday,entity._dcHoliday)

    })
  }

  def updateList(entityList: List[DCSupplier], userId: String) = {
    entityList.foreach(entity => {
      
      jdbcTemplate.update(DCSupplierDAOImpl.UPDATE_QUERY, entity.supplierName, userId, new Timestamp(new Date().getTime()), entity.storeNumber,if(entity.aggregateStas==true)1 else 0,if(entity._stasBc==true)1 else 0,if(entity._dcSatday) 1 else 0,if(entity._dcSunday) 1 else 0,if(entity._dcHoliday) 1 else 0,entity._dcSupplierId.get)

    }) 
  }

  def deleteList(entityList: List[DCSupplier]) = {
    entityList.foreach(entity => {
       
        jdbcTemplate.update(DCSupplierDAOImpl.DELETE_QUERY, entity._dcSupplierId.get)
     

    })
  }

  

  /**
   * This method verifies if there is already a DC with the same supplierNumber
   * @param supplierNumber
   * @return
   */
  def isSupplierReferredByExistingDC(supplierNumber: Long): Boolean = {
    val count_mapping = (rs: ResultSet, i: Int) => rs.getLong(1)
    val count = jdbcTemplate.queryAndMap(DCSupplierDAOImpl.COUNT_USED_DC_BY_SUPPLIER, supplierNumber)(count_mapping).head.asInstanceOf[Long]
    count > 0
  }

  /**
   * This method  finds the name of the supplier based on the number
   * @param supplierNumber  - the supplier number
   * @return - the supplier <code>Some(name)</code>  for a given supplier or <code>None</code> if there isn't any valid one
   */
  def getSupplierName(supplierNumber: Long): Option[String] = {
    val resultList = jdbcTemplate.queryAndMap(DCSupplierDAOImpl.GET_SUPPLIER_NAME, supplierNumber, new Date())((rs: ResultSet, i: Int) => rs.getString(1))
    var ret: Option[String] = if (!resultList.isEmpty) Option(resultList.head.asInstanceOf[String]) else None
    ret
  }
}