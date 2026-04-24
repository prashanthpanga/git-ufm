package net.metrosystems.ufm.order.dao

import java.sql.ResultSet
import java.sql.Types
import java.util.Date
import scala.collection.mutable.ListBuffer
import org.springframework.beans.factory.annotation.Autowired
import org.springframework.jdbc.core.namedparam.NamedParameterJdbcTemplate
import org.springframework.scala.jdbc.core.JdbcTemplate
import org.springframework.stereotype.Repository
import javax.sql.DataSource
import net.metrosystems.base.web.RootApp
import net.metrosystems.ufm.generalparameter.dao.DCSupplierDAOImpl
import net.metrosystems.ufm.generalparameter.dao.DCSupplierDAOImpl
import net.metrosystems.ufm.generalparameter.dao.DCSupplierDAOImpl
import net.metrosystems.ufm.generalparameter.dao.DCSupplierDAOImpl
import net.metrosystems.ufm.generalparameter.domain.DCSupplier
import net.metrosystems.ufm.generalparameter.domain.DCSupplier
import net.metrosystems.ufm.generalparameter.domain.DCSupplier
import net.metrosystems.ufm.generalparameter.domain.DCSupplier
import net.metrosystems.ufm.order.selfservicestock.domain.SelfServiceStockOrderArticleEntity
import net.metrosystems.ufm.order.selfservicestock.domain.SelfServiceStockOrderArticleEntity
import net.metrosystems.ufm.order.selfservicestock.domain.SelfServiceStockOrderFilter
import net.metrosystems.ufm.order.selfservicestock.domain.SelfServiceStockOrderFilter
import net.metrosystems.ufm.order.selfservicestock.domain.SelfServiceStockOrderFilter
import net.metrosystems.ufm.order.selfservicestock.domain.SelfServiceStockOrderFilter
import net.metrosystems.ufm.order.selfservicestock.domain.SelfServiceStockOrderFilter
import net.metrosystems.ufm.stockassignment.entity.StockAssignStockDetailsEntity
import net.metrosystems.ufm.stockassignment.entity.StockAssignStockDetailsEntity
import net.metrosystems.ufm.stockassignment.entity.StockAssignStockDetailsEntity
import net.metrosystems.ufm.stockassignment.entity.StockAssignStockDetailsEntity
import net.metrosystems.ufm.order.selfservicestock.domain.SelfServiceStockOrderArticleEntity
import java.util.Calendar
trait OrderDAO {
  /**
   * This method verifies if the order is used in the order table
   * @param entity - the  dc supplier being checked
   * @return <code>true</code> if supplier is not being used , <code>false</code> otherwise
   */
  def isDCSupplierNotUsed(entity: DCSupplier): Boolean

  /**
   * Get the stock orders based on a search criteria
   * @param searchCriteria - list of parameters to pass.
   */
  def getStockOrderDetails(searchCriteria: List[Any], puar: Int): List[StockAssignStockDetailsEntity]

  def loadSelfServiceOrders(selfServiceStockCriteria: SelfServiceStockOrderFilter, userId: String): List[SelfServiceStockOrderArticleEntity]
  def  loadReportData(selfServiceStockCriteria: SelfServiceStockOrderFilter, userId: String): List[SelfServiceStockOrderArticleEntity]

  def exportSelfServiceOrders(selfServiceStockCriteria: SelfServiceStockOrderFilter, selfServiceStockOrdersList: ListBuffer[SelfServiceStockOrderArticleEntity], userID: String): Int

  def calculateLeadTimeForSSSO(selfServiceStockCriteria: SelfServiceStockOrderFilter): Int
}
object OrderDAOImpl {
  //TODO replace with real query
  val QUERY_FOR_SELF_SERVICE_STOCK_ORDER = """select  1 as sort_group,
        2 as article_number,
        3 as bundle, 
        4 as subsystem_number,
        5 as variant,
        'six' as description,
        'seven' as sort_text,
        'eight' as size_text,
        'nine' as cbb,
        10 as moq,
        11 as available_stock_quantity,
        12 as order_quantity,
        sysdate as delivery_day
        from dual  """

  /* Query to get the stock details of a DC */
  def QUERY_FOR_STOCK_DETAILS(puar: Int) = """
select
zlb.art_nr as artNr
,zlb.var as varNr
,zlb.gebi_nr as gebiNr
,zb.lager_lief_nr as dcNr
--,zkd.hier_lfd as vlHLfd   //QC19351: removed NNBP fetching from stock details screen   
,zlb.vorbest_art_xd_id vorblestArtId  
,zb.tid          as "TID"
,zb.BESTELL_NR       as "OrderNo"
,zb.LIEFER_DAT       as "DeliveryDay"
,ll.MATCH_NAME       as "SuppName"
,zb.LIEF_NR          as "SuppNo" 
,zlb.BESTELL_MENGE   as "OrdQty"
,zlb.EK_PREIS_EUR    as "UFMPrice"
,zlb.LIEFER_MENGE    as "PhyQty"
--,decode (zlb.LIEFER_MENGE , null, zlb.BESTELL_MENGE , 0, zlb.BESTELL_MENGE, null) as "OpenQty"
,zlb.VERTEILTE_MENGE as "distQty"
--,decode(zlb.LIEFER_MENGE, NULL, (nvl(zlb.BESTELL_MENGE, 0) - nvl(zlb.VERTEILTE_MENGE, 0)), (nvl(zlb.LIEFER_MENGE, 0) - nvl(zlb.VERTEILTE_MENGE, 0))) as "RemQty"
--, zkd.nnek_eur       as "nnek_eur" //QC19351: removed NNBP fetching from stock details screen
, zlb.VORBEST_ART_XD_ID ordArtId  
from  zb_bestellung           zb 
     ,zb_lief_bestellung      zlb 
     ,li_lieferant            ll
     ,zb_projektartikel_xd    zpax
  	 ,zb_projekt_art_vl_xd     zpavx
--     ,ZB_MA_NWW_HIER_KALK_DAT zkd //QC19351: removed NNBP fetching from stock details screen
where zlb.projektartikel_xd_id = zpax.projektartikel_xd_id
  and zpax.projektartikel_xd_id=zpavx.projektartikel_xd_id
  and zb.projekt_vl_xd_id=zpavx.projekt_vl_xd_id
  and trunc(?) between zpax.gueltig_ab and zpax.gueltig_bis
  and trunc(?) between zpavx.gueltig_ab and zpavx.gueltig_bis
  and zpax.projekt_xd_id = ?
  and zpax.art_nr = zlb.art_NR
  and zpax.var = zlb.var
  and zpax.gebi_nr = zlb.gebi_nr
  and zb.tid            =  zlb.tid

    -- (ST DelDate which is fetched from view is passing here)
  and zb.liefer_dat     <= trunc(?)
  and zb.lief_nr        =  ll.lief_nr
--QC19351: removed NNBP fetching from stock details screen
--  and zkd.art_nr        =  zlb.art_NR
--  and zkd.var           =  zlb.var
--  and zkd.hier_lfd      =  ?        -- VL Hier Lfd
--  and zkd.ek_gebi_nr    =  zlb.gebi_nr
--  and zkd.lief_nr       =  zb.lager_lief_nr
--  and zb.liefer_dat between zkd.gueltig_ab and zkd.gueltig_bis
  and zlb.art_NR        = ?
  and zlb.var           = ?
  and zlb.gebi_nr       = ?
  and zb.lager_lief_nr  = ?
  and zb.BESTELL_TYP    =  ?
  and zb.bestell_status =  ?""" +
  (if(RootApp.considerOnlyGRE(puar)) "and zlb.artikel_status = 'GRE'" else "and (zlb.artikel_status is null or zlb.artikel_status != 'CLO')")+
   """ order by zb.LIEFER_DAT, zb.BESTELL_NR """
}

@Repository
class OrderDAOImpl extends OrderDAO {

  var jdbcTemplate: JdbcTemplate = _
  var namedParameterJdbcTemplate: NamedParameterJdbcTemplate = _

  @Autowired
  def setDataSource(dataSource: DataSource) {
    this.jdbcTemplate = new JdbcTemplate(dataSource);
    this.namedParameterJdbcTemplate = new NamedParameterJdbcTemplate(dataSource)
  }
  /**
   * This method verifies if the order is used in the order table
   * @param entity - the  dc supplier being checked
   * @return <code>true</code> if supplier is not being used , <code>false</code> otherwise
   */
  def isDCSupplierNotUsed(entity: DCSupplier): Boolean = {
    val countUsedDCMapping = (rs: ResultSet, i: Int) => rs.getLong(1)
    val count = jdbcTemplate.queryAndMap(DCSupplierDAOImpl.COUNT_USED_DC_QUERY, entity.supplierNumber)(countUsedDCMapping).head.asInstanceOf[Long]
    count == 0
  }

  def getStockOrderDetails(searchCriteria: List[Any], puar: Int): List[StockAssignStockDetailsEntity] = {
    val stockOrderStockDetailsMapping = (rs: ResultSet, i: Int) => {
      var phyQty: Option[Float] = Option(rs.getFloat("PhyQty"))
      if (rs.wasNull()) { phyQty = None }

      new StockAssignStockDetailsEntity(rs.getInt("artNr"),
        rs.getInt("varNr"),
        rs.getInt("gebiNr"),
        rs.getInt("dcNr"),
        //rs.getInt("vlHLfd"), //QC19351: removed NNBP fetching from stock details screen
        rs.getInt("vorblestArtId"),
        (Option(rs.getInt("TID")).getOrElse(0)),
        (Option(rs.getInt("OrderNo")).getOrElse(0)),
        (Option(rs.getDate("DeliveryDay")).getOrElse(new Date("11/11/1999"))),
        (Option(rs.getString("SuppName")).getOrElse("")),
        (Option(rs.getInt("SuppNo")).getOrElse(0)),
        (Option(rs.getFloat("OrdQty")).getOrElse(0)),
        (Option(rs.getFloat("UFMPrice")).getOrElse(0)),
        phyQty,
        0f,
        (Option(rs.getFloat("distQty")).getOrElse(0)),
        0f,
        //(Option(rs.getFloat("nnek_eur")).getOrElse(0)), //QC19351: removed NNBP fetching from stock details screen
        rs.getInt("ordArtId"),
        true)
    }
    val argTypes: ListBuffer[Int] = new ListBuffer[Int]
    searchCriteria.foreach {
      case (value: java.sql.Timestamp) => { argTypes.append(Types.TIMESTAMP) }
      case (value: java.sql.Date) => { argTypes.append(Types.DATE) }

      case (value: java.util.Date) => { argTypes.append(Types.DATE) }

      case (value: Long) => { argTypes.append(Types.BIGINT) }
      case (value: Double) => { argTypes.append(Types.DOUBLE) }
      case (value: java.math.BigDecimal) => { argTypes.append(Types.DECIMAL) }
      case (value: Int) => { argTypes.append(Types.INTEGER) }
      case (value: Float) => { argTypes.append(Types.FLOAT) }
      case (value: String) => { argTypes.append(Types.VARCHAR) }
      case (value) => {}

    }

    //val namedParameters = new MapSqlParameterSource("first_name", firstName);
    jdbcTemplate.queryAndMap(OrderDAOImpl.QUERY_FOR_STOCK_DETAILS(puar) , searchCriteria.toSeq, argTypes)(stockOrderStockDetailsMapping).toList

  }
  @Autowired
  var selfServiceStockOrderDAO: SelfServiceStockOrderDaoImpl = _

  def loadSelfServiceOrders(selfServiceStockCriteria: SelfServiceStockOrderFilter, userId: String): List[SelfServiceStockOrderArticleEntity] = {
       selfServiceStockCriteria.merchGrp_=(selfServiceStockCriteria.merchGrp)
    selfServiceStockCriteria.loggedInUserID =if (userId.size>0) userId.substring(0,11) else ""

    val selfServiceStockOrderArticleEntities: List[SelfServiceStockOrderArticleEntity] = selfServiceStockOrderDAO.getSelfServiceStockOrders(selfServiceStockCriteria)
    selfServiceStockOrderArticleEntities
  }
  def loadReportData(selfServiceStockCriteria: SelfServiceStockOrderFilter, userId: String): List[SelfServiceStockOrderArticleEntity] = {
    
    selfServiceStockCriteria.loggedInUserID =if (userId.size>0) userId.substring(0,11) else ""

    val selfServiceStockOrderArticleEntities: List[SelfServiceStockOrderArticleEntity] = selfServiceStockOrderDAO.loadReportData(selfServiceStockCriteria)
    selfServiceStockOrderArticleEntities
  }

  def exportSelfServiceOrders(selfServiceStockFilter: SelfServiceStockOrderFilter, selfServiceStockOrdersList: ListBuffer[SelfServiceStockOrderArticleEntity], userID: String = ""): Int = {
	  selfServiceStockOrderDAO.export(selfServiceStockOrdersList, Option(selfServiceStockFilter),RootApp.datasource.getConnection)
  }
  
  def calculateLeadTimeForSSSO(selfServiceStockCriteria: SelfServiceStockOrderFilter): Int = {
    selfServiceStockOrderDAO.getLeadTime(selfServiceStockCriteria)
  }
}