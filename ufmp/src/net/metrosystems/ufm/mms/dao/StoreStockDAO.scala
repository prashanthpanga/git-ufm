package net.metrosystems.ufm.mms.dao

import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.RootApp
import java.sql.PreparedStatement
import java.sql.SQLException

object StoreStockDAO {
  
  val storeStocksForArticleQry   = """
		SELECT SUM(storeStock),storeHierLfd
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
      GROUP BY storeHierLfd
      """  
  
}

trait StoreStockDAO {
  
  def getStoreStocksForArticle(artNr:Int, varNr:Int, gebiNr:Int) : Map[Float, Float]
  
}

@serializable
class StoreStockDAOImpl extends StoreStockDAO {
  
  def getStoreStocksForArticle(artNr:Int, varNr:Int, gebiNr:Int) : Map[Float, Float] = {
    var prst: PreparedStatement = null
    val con = RootApp.datasource.getConnection()
    var resultMap : Map[Float, Float] = Map()
    try {

      prst = con.prepareStatement(StoreStockDAO.storeStocksForArticleQry)
      prst.setInt(1, artNr)
      prst.setInt(2, varNr)
      prst.setInt(3, gebiNr)
      
      val rs = prst.executeQuery()
      while (rs.next()) {
        resultMap += (rs.getFloat("storeHierLfd")->rs.getFloat("storeStock")) 
      }		 
      
      if (rs != null) rs.close()
    } catch {
      case sqlE: SQLException => {
        log.error("setStoreStocksForArticle() failed:" ,sqlE)
        throw sqlE
      }
      case e: Exception => {
        log.error("setStoreStocksForArticle() failed:" ,e)
        throw e
      }
    } finally {
      if (prst != null) prst.close()
      if (con != null) con.close()
    }
    resultMap
  } 

}