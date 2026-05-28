package net.metrosystems.ufm.mms.dao

import java.sql.ResultSet
import java.util.Date
import org.springframework.beans.factory.annotation.Autowired
import org.springframework.scala.jdbc.core.JdbcTemplate
import org.springframework.stereotype.Repository
import javax.sql.DataSource
import net.metrosystems.ufm.mms.domain.MMSStore
import scala.collection.mutable.ListBuffer

object MMSStoreDAO {
  val FIND_VALID_STORE_BY_ID: String =
    "SELECT rt2.hier_lfd hierarchy_id, bkz store_number, bname store_name, rt2.vl store_sales_line, rt2.GUELTIG_AB valid_from, rt2.GUELTIG_BIS valid_to " +
      " FROM zb_rt_bkz2_view rt2, zb_vl zv, rt_vl2 rv      WHERE TRUNC( ? ) BETWEEN rt2.GUELTIG_AB AND rt2.GUELTIG_BIS" +
      " AND bkz=?" +
      " AND rt2.KZ_WWS != 899 " +
      " AND rt2.BKZ != c02k01.C02P02_GET_PAR_N('ZB', 'SIEBEL_STORE',555 ) " +
      " AND NVL(rt2.kz_schliessung,0) = 0" +
      " AND NVL(rt2.kz_bkz_art,0) = 0" +
      " AND rt2.vl = rv.vl" +
      " AND rv.hier_lfd = zv.hier_lfd" +
      " AND zv.kz_aktiv = 1" +
      " AND TRUNC( ? ) BETWEEN rv.GUELTIG_AB AND rv.GUELTIG_BIS"

  val STORE_STOCKS_FOR_ARTICLE = """
		SELECT SUM(storeStock) AS storeStock ,storeHierLfd
    FROM
   ( SELECT 
      NVL(naba.menge_stk, 0) AS storeStock ,
      naba.hier_lfd AS storeHierLfd
    FROM 
      NW_ART_BESTAND_AKT naba ,
      ma_nww_aufl_dat mnad
    WHERE 1 = 1
      AND naba.bkz_grp = (
        SELECT bkz_grp
          FROM nw_t_hier_gruppe
        WHERE 1    =1
          AND whoami = (
            SELECT inhalt_number 
            FROM nw_t_param_wert 
            WHERE name = 'WHOAMI' AND id = 1
          )
          AND hier_lfd = naba.hier_lfd
          AND TRUNC(sysdate) BETWEEN TRUNC(gueltig_ab) AND TRUNC(gueltig_bis)
          AND rownum =1
        )
      AND naba.bestand_art_sl =1
      AND naba.art_nr         = mnad.art_nr
      AND naba.var            = mnad.var
      AND naba.ek_gebi_nr     = mnad.ek_gebi_nr
      AND naba.hier_lfd       = mnad.hier_lfd
      AND naba.vk_gebi_nr     = mnad.vk_gebi_nr
      AND mnad.sperr_stat     <= 2
      AND TRUNC(sysdate) BETWEEN TRUNC(mnad.gueltig_ab) AND TRUNC(mnad.gueltig_bis)
      AND naba.art_nr     = ?
      AND naba.var        = ?
      AND naba.ek_gebi_nr = ?)
      GROUP BY storeHierLfd  """

}

trait MMSStoreDAO {

  def findStoreById(storeId: Long): Option[MMSStore]

  def getStoreStocksForArticle(artNr: Int, varNr: Int, gebiNr: Int):  Map[Float, Float]
}
@Repository
class MMSStoreDAOImpl extends MMSStoreDAO {
  var jdbcTemplate: JdbcTemplate = _
  @Autowired
  def setDataSource(dataSource: DataSource): Unit = {
    this.jdbcTemplate = new JdbcTemplate(dataSource);
  }

  val mapping = (rs: ResultSet, i: Int) => MMSStore(
    Option(rs.getLong("HIERARCHY_ID")),
    Option(rs.getLong("STORE_NUMBER")),
    Option(rs.getString("STORE_NAME")),
    Option(rs.getInt("STORE_SALES_LINE")),
    Option(rs.getDate("VALID_FROM")),
    Option(rs.getDate("VALID_TO")));

  def findStoreById(storeId: Long): Option[MMSStore] = {
    try{
    val storeList = jdbcTemplate.queryAndMap(MMSStoreDAO.FIND_VALID_STORE_BY_ID, new Date(), storeId, new Date())(mapping)
    if (storeList.isEmpty) None else Option(storeList.head)
    }catch{
      case e : Throwable => {
        //do nothing
        None
      }
    }
  }

  def getStoreStocksForArticle(artNr: Int, varNr: Int, gebiNr: Int):  Map[Float, Float] = {

    var resultMap: Map[Float, Float] = Map()
    val mapping = (rs: ResultSet, i: Int) => ( rs.getFloat("storeHierLfd"), rs.getFloat("storeStock"))
    var resultBuffer = Seq[Tuple2[Float, Float]]()
    resultBuffer = jdbcTemplate.queryAndMap(MMSStoreDAO.STORE_STOCKS_FOR_ARTICLE, artNr, varNr, gebiNr)(mapping)
    resultMap=resultBuffer.toMap
    resultMap
  }

}