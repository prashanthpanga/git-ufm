package net.metrosystems.ufm.palfactor.dao

import net.metrosystems.ufm.palfactor.entity.PalFactorEntity
import java.sql.ResultSet
import org.springframework.beans.factory.annotation.Autowired
import javax.sql.DataSource
import org.springframework.scala.jdbc.core.JdbcTemplate
import net.metrosystems.ufm.generalparameter.dao.DCSupplierDAOImpl
import net.metrosystems.ufm.palfactor.entity.PalFactorSelFilterEntity
import net.metrosystems.ufm.common.util.UFMUtils
import org.springframework.stereotype.Repository
import net.metrosystems.ufm.palfactor.entity.PalFactorSelFilterEntity
import java.sql.Connection
import java.sql.PreparedStatement
import net.metrosystems.base.util.UFMLogger.log
import java.sql.SQLException
import scala.collection.mutable.ListBuffer
import net.metrosystems.ufm.common.calc.ArtVarGeb
import java.sql.Timestamp
import java.util.Date
import com.sun.org.apache.xml.internal.serializer.ToStream
import org.apache.wicket.util.diff.ToString
import net.metrosystems.ufm.common.masterdata.ArticleInfoEntity
import net.metrosystems.base.web.RootApp

trait PalFactorDAO {
  def loadAll(filterEntity: PalFactorSelFilterEntity): List[PalFactorEntity]
  def updateRows(rows: ListBuffer[PalFactorEntity], userId: String)
  def deleteRows(rows: ListBuffer[PalFactorEntity])
  def addRows(rows: ListBuffer[PalFactorEntity], userId: String)
  def getPalFactor(avg: ArtVarGeb, supNo: String): String
}

object PalFactorDAOImpl {

  val SELECT_QUERY = """
  SELECT   maj.mdm_sort_grupp_nr "sgNr",
           part.art_nr "artNR",
           maj.art_bez "artDesc",
           part.var "varNr",
           part.gebi_nr "gebiNr",
           0 "subSysNr",
           ass.projekt_name "assortName",
           mvd.sorten_text "sortText",
           mvd.groessen_text "sizeText",
           art_lief.lief_nr "suppNo",
           lief.match_name "suppName"
    FROM   zb_projektartikel_xd part,
           zb_projekte_xd ass,
         --  ma_subsys_zuord msz,
           ma_ww_dat maj,
           ma_var_dat mvd,
           ma_var_gebi_lief art_lief,
           li_allg lia,
           (SELECT   art_nr,
                     var,
                     gebi_nr,
                     lief_nr,
                     hier_lfd,
                     NVL (sperr_stat_vl, sperr_stat_vl0) sperr_stat
              FROM   (SELECT   ma.art_nr,
                               ma.var,
                               ma.gebi_nr,
                               ma.lief_nr,
                               ma.hier_lfd,
                               ma.sperr_stat sperr_stat_vl0,
                               LEAD (
                                   ma.sperr_stat,
                                   1)
                                   OVER (PARTITION BY ma.art_nr, ma.var, ma.gebi_nr, ma.lief_nr
                                         ORDER BY ma.hier_lfd, ma.gueltig_ab)
                                   sperr_stat_vl,
                               LAG (
                                   ma.hier_lfd,
                                   1)
                                   OVER (PARTITION BY ma.art_nr, ma.var, ma.gebi_nr, ma.lief_nr
                                         ORDER BY ma.hier_lfd, ma.gueltig_ab)
                                   previous_vl,
                               LEAD (
                                   ma.hier_lfd,
                                   1)
                                   OVER (PARTITION BY ma.art_nr, ma.var, ma.gebi_nr, ma.lief_nr
                                         ORDER BY ma.hier_lfd, ma.gueltig_ab)
                                   next_vl
                        FROM   ma_hier_var_gebi_lief_dat ma
                       WHERE   hier_lfd IN (0, NVL (c02k01.c02p02_get_par_n ('GLOBAL', 'HIER_LFD_VL', 0), 0))
                               AND TRUNC (SYSDATE) BETWEEN ma.gueltig_ab AND ma.gueltig_bis)
             WHERE   hier_lfd IN (0, NVL (c02k01.c02p02_get_par_n ('GLOBAL', 'HIER_LFD_VL', 0), 0))
                     AND previous_vl IS NULL) sperr,
           li_lieferant lief
   WHERE       1 = 1
           AND TRUNC (SYSDATE) BETWEEN part.gueltig_ab AND part.gueltig_bis
           AND ass.projekt_xd_id = part.projekt_xd_id
           AND TRUNC (SYSDATE) BETWEEN ass.zeitr_von AND ass.zeitr_bis
         --  AND msz.art_nr = part.art_nr
        --   AND msz.var = part.var
         --  AND msz.gebi_nr = part.gebi_nr
           AND maj.art_nr = part.art_nr
           AND TRUNC (SYSDATE) BETWEEN maj.gueltig_ab AND maj.gueltig_bis
           AND mvd.art_nr = part.art_nr
           AND mvd.var = part.var
           AND TRUNC (SYSDATE) BETWEEN mvd.gueltig_ab AND mvd.gueltig_bis
           AND art_lief.art_nr = part.art_nr
           AND art_lief.var = part.var
           AND art_lief.gebi_nr = part.gebi_nr
           AND NOT EXISTS (SELECT   zl.lief_nr
                             FROM   zb_laeger zl
                            WHERE   zl.lief_nr = art_lief.lief_nr)
           AND NOT EXISTS (SELECT   ats.wert_von
                             FROM   am_t_steuerung ats
                            WHERE   wert_von = TO_CHAR (art_lief.lief_nr) AND dg_name = 'Lagerlieferant_MDL')
           AND lia.lief_nr = art_lief.lief_nr
           AND lia.loesch_kz = 0
           AND lia.lief_art <> zb020k01.get_lief_kz
           AND TRUNC (SYSDATE) BETWEEN lia.gueltig_ab AND lia.gueltig_bis
           AND sperr.art_nr = part.art_nr
           AND sperr.var = part.var
           AND sperr.gebi_nr = part.gebi_nr
           AND sperr.lief_nr = art_lief.lief_nr
           AND lief.lief_nr = art_lief.lief_nr
    """

  val PAL_FAKT_QUERY = "select pal_faktor from zb_palfaktor where art_nr = ? and var = ? and gebi_nr = ? and lief_nr = ?"
  val PAL_FAKT_ART_QUERY = "select pal_faktor from zb_palfaktor where art_nr = ? and var = ? and gebi_nr = ? and lief_nr is null"
  val MMS_PAL_FAKT_QUERY = "  select * from ma_gebi_ww_dat where art_nr = ? and gebi_nr = ?"

  def buildWhereClause(filterEnty: PalFactorSelFilterEntity): String = {
    var clause = new StringBuffer()
    clause.append(" and maj.urb_eksg = ").append(filterEnty.puar)
    //    if (filterEnty.get.variant != null && !filterEnty.get.variant.equals("")) clause += " and var"
    val artNos = checkSpecialCahracters(filterEnty.artNos)
    if (artNos == null || artNos.trim.equals("")) {
      clause.append(" ")
    } else if (artNos.contains("=") || artNos.contains("<") || artNos.contains(">")) {
      clause.append(" AND part.art_nr  " + artNos.trim())
    } else if (artNos.contains("%")) {
      clause.append(" AND part.art_nr LIKE '" + artNos);
      clause.append("'");
    } else {
      clause.append(" AND part.art_nr IN( " + UFMUtils.doSplit(artNos) + ")")
    }

    val variant = checkSpecialCahracters(filterEnty.variant)
    if (variant == null || variant.trim.equals("")) {
      clause.append(" ")
    } else if (variant.contains("=") || variant.contains("<") || variant.contains(">")) {
      clause.append(" AND part.var " + variant.trim())
    } else if (variant.contains("%")) {
      clause.append(" AND part.var LIKE '" + variant);
      clause.append("'");
    } else {
      clause.append(" AND part.var IN( " + UFMUtils.doSplit(variant) + ")")
    }

    val bundle = checkSpecialCahracters(filterEnty.bundle)
    if (bundle == null || bundle.trim.equals("")) {
      clause.append(" ")
    } else if (bundle.contains("=") || bundle.contains("<") || bundle.contains(">")) {
      clause.append(" AND part.gebi_nr  " + bundle.trim())
    } else if (bundle.contains("%")) {
      clause.append(" AND part.gebi_nr LIKE '" + bundle);
      clause.append("'");
    } else {
      clause.append(" AND part.gebi_nr IN( " + UFMUtils.doSplit(bundle) + ")")
    }

    val supplier = checkSpecialCahracters(filterEnty.supNos)
    if (supplier == null || supplier.trim.equals("")) {
      clause.append(" ")
    } else if (supplier.contains("=") || supplier.contains("<") || supplier.contains(">")) {
      clause.append(" AND lief.lief_nr  " + supplier.trim())
    } else if (supplier.contains("%")) {
      clause.append(" AND lief.lief_nr LIKE '" + bundle);
      clause.append("'");
    } else {
      clause.append(" AND lief.lief_nr IN( " + UFMUtils.doSplit(supplier) + ")")
    }
    
    val assortment = filterEnty.assortment
    if (assortment!=null && !assortment.trim().isEmpty()) {
      clause.append(" and ass.PROJEKT_NAME = '"+assortment+"'")
    }

    val blockingCode = filterEnty.blockingCode
    if (blockingCode!=null && !blockingCode.trim().isEmpty()) {
      blockingCode match{
        case "0" =>  clause.append(" and sperr.sperr_stat = 0 ")
        case "2" =>  clause.append(" and sperr.sperr_stat = 2 ")
        case "0 + 2" =>  clause.append(" and (sperr.sperr_stat = 0 or sperr.sperr_stat = 2) ")
        case "3 + 4" =>  clause.append(" and (sperr.sperr_stat = 3 or sperr.sperr_stat = 4) ")
        case "5" =>  clause.append(" and sperr.sperr_stat = 5 ")
      }
    }
    
    clause.append("ORDER BY \"artNR\", \"varNr\", \"gebiNr\", \"suppNo\"")

    clause.toString

  }

  def checkSpecialCahracters(artNrs: String) = {
    var result = artNrs
    if (artNrs != null && (artNrs.contains(";") || artNrs.contains(",") || artNrs.contains(" "))) {
      result = artNrs.replaceAll("[<>=%]", "");
    }
    result
  } //end of checkSpecialCahracters
  val INSERT_QUERY = """insert into zb_palfaktor(art_nr,var,gebi_nr, lief_nr, pal_faktor, erst_pers_nr,  aend_pers_nr,erst_dat, letz_aend_dat)
		values ( ? ,?,?,?,?,?,?,?,?)"""

  val UPDATE_QUERY = """update zb_palfaktor set pal_faktor = ?, aend_pers_nr = ?, letz_aend_dat = ? where art_nr = ? and var = ? and gebi_nr = ? and lief_nr = ? """

  val DELETE_QUERY = """delete from zb_palfaktor where art_nr = ? and var = ? and gebi_nr = ? and lief_nr = ? """
  val UPDATE_ART_QUERY = """update zb_palfaktor set pal_faktor = ?, aend_pers_nr = ?, letz_aend_dat = ? where art_nr = ? and var = ? and gebi_nr = ? and lief_nr is null """

  val DELETE_ART_QUERY = """delete from zb_palfaktor where art_nr = ? and var = ? and gebi_nr = ? and lief_nr is null """

}

@Repository
class PalFactorDAOImpl extends PalFactorDAO {

  var jdbcTemplate: JdbcTemplate = _

  var dataS: DataSource = null

  @Autowired
  def setDataSource(dataSource: DataSource) {
    PalFactorDAOImpl.this.jdbcTemplate = new JdbcTemplate(dataSource);
    dataS = dataSource
  }

  val mapping = (rs: ResultSet, i: Int) => PalFactorEntity(rs.getInt("artNr").toString,
    rs.getString("artDesc"),
    rs.getInt("varNr").toString,
    rs.getInt("gebiNr").toString,
    rs.getString("sgNr"),
    rs.getString("sortText"),
    rs.getString("sizeText"),
    rs.getString("assortName"),
    rs.getInt("suppNo").toString,
    rs.getString("suppName"),
    rs.getInt("subSysNr"))

  def loadAll(filterEntity: PalFactorSelFilterEntity): List[PalFactorEntity] = {
    //println(PalFactorDAOImpl.SELECT_QUERY + PalFactorDAOImpl.buildWhereClause(filterEntity));
    var finalEntries = new ListBuffer[PalFactorEntity]() 
    var entries = jdbcTemplate.queryAndMap(PalFactorDAOImpl.SELECT_QUERY + PalFactorDAOImpl.buildWhereClause(filterEntity))(mapping).toList
    var conn:Connection=null
    var rs:ResultSet=null
    finalEntries ++= entries
    var prst: PreparedStatement = null
    var groups = entries.groupBy( element => element.avg) 
   groups.values.foreach(value => {
    		finalEntries += PalFactorEntity(value.head.artNr,value.head.artDesc,value.head.varNr,value.head.gebiNr,value.head.sgNr,value.head.sorten_text,value.head.sizeText,value.head.assortment, "", "",value.head.subSys)
    })
    try {
      conn = dataS.getConnection;
    finalEntries.foreach(palEntity => {

      try {
        if (palEntity.suppNo!="") {
        	prst = conn.prepareStatement(PalFactorDAOImpl.PAL_FAKT_QUERY)
            prst.setInt(4, palEntity.suppNo.toInt)
        } else {
         	prst = conn.prepareStatement(PalFactorDAOImpl.PAL_FAKT_ART_QUERY)
        }

        prst.setInt(1, palEntity.artNr.toInt)
        prst.setInt(2, palEntity.varNr.toInt)
        prst.setInt(3, palEntity.gebiNr.toInt)
        // println(prst.toString());
         rs = prst.executeQuery()
        if (rs.next()) {
          val factor = rs.getInt("pal_faktor")
          palEntity.setPalFactor(factor.toString)
          palEntity.isUFMValue = true
        } else {

          prst = conn.prepareStatement(PalFactorDAOImpl.MMS_PAL_FAKT_QUERY)

          prst.setInt(1, palEntity.artNr.toInt)
          prst.setInt(2, palEntity.gebiNr.toInt)
          // println(prst.toString());
          val rs = prst.executeQuery()
          while (rs.next()) {
            val factor = rs.getInt("inh_vk_pal")
            palEntity.setPalFactor(if (factor != 0) factor.toString else "")
            palEntity.isUFMValue = false
          }
        }
      
      } catch {
        case sqlE: SQLException => {
          log.error("load pal factor  failed:" ,sqlE)
          throw sqlE
        }
        case e: Throwable => {
          log.error("load pal factor  failed:" ,e)
          throw e
        }
      } finally {
          if (rs != null) rs.close()
        if (prst != null) prst.close()
      } //end of try

    })
   
  } catch {
      case e: Exception => log.debug("load pal factor  failed:" ,e)

    }
  finally {
        if (conn != null) conn.close()
      } //end of try
  
    var articleMD = new scala.collection.immutable.HashMap[ArtVarGeb, ArticleInfoEntity]
    try {
      articleMD = RootApp.proxyMD.getArticleInfoMap()
      finalEntries.foreach(palEntity => {if (articleMD.contains(palEntity.avg)) {palEntity.cbb = articleMD.get(palEntity.avg).get.cntBundle; palEntity.subSys = articleMD.get(palEntity.avg).get.subSysNr }})
    } catch {
      case e: Exception => {
        log.error(e.getMessage(), e)
        throw new Exception("  In memory data not loaded.Please contact Administrator...")
      }
    }


    finalEntries.toList
  }

  def updateRows(rows: ListBuffer[PalFactorEntity], userId: String) = {
    rows.foreach(entity => {
      if (entity.suppNo !=null && !entity.suppNo.isEmpty()) {
    	  jdbcTemplate.update(PalFactorDAOImpl.UPDATE_QUERY, entity.palFactor, userId, new Timestamp(new Date().getTime()), entity.artNr, entity.varNr, entity.gebiNr, entity.suppNo)
      } else {
    	  jdbcTemplate.update(PalFactorDAOImpl.UPDATE_ART_QUERY, entity.palFactor, userId, new Timestamp(new Date().getTime()), entity.artNr, entity.varNr, entity.gebiNr)
      }
    })
  }
  def deleteRows(rows: ListBuffer[PalFactorEntity]) = {
    rows.foreach(entity => {
      if (entity.suppNo !=null && !entity.suppNo.isEmpty()) {
    	  jdbcTemplate.update(PalFactorDAOImpl.DELETE_QUERY, entity.artNr, entity.varNr, entity.gebiNr, entity.suppNo)
      } else {
    	  jdbcTemplate.update(PalFactorDAOImpl.DELETE_ART_QUERY, entity.artNr, entity.varNr, entity.gebiNr)
      }
    })

  }
  def addRows(rows: ListBuffer[PalFactorEntity], userId: String) = {
    print("'" + userId + "'")
    rows.foreach(entity => {
      jdbcTemplate.update(PalFactorDAOImpl.INSERT_QUERY, entity.artNr, entity.varNr, entity.gebiNr, entity.suppNo, entity.palFactor, userId, userId, new Timestamp(new Date().getTime), new Timestamp(new Date().getTime))
    })
  }
  def getPalFactor(avg: ArtVarGeb, suppNo: String) = {
    var conn:Connection=null
    var prst: PreparedStatement = null
    var result = ""
    var rs:ResultSet=null
    try {
      conn = dataS.getConnection;
      prst = conn.prepareStatement(PalFactorDAOImpl.PAL_FAKT_QUERY)

      prst.setInt(1, avg.artNo.toInt)
      prst.setInt(2, avg.varNo.toInt)
      prst.setInt(3, avg.gebNo.toInt)
      prst.setInt(4, suppNo.toInt)
      // println(prst.toString());
       rs = prst.executeQuery()
      if (rs.next()) {
        result = rs.getInt("pal_faktor").toString
      } else {

        prst = conn.prepareStatement(PalFactorDAOImpl.PAL_FAKT_ART_QUERY)

        prst.setInt(1, avg.artNo.toInt)
        prst.setInt(2, avg.varNo.toInt)
        prst.setInt(3, avg.gebNo.toInt)       
        // println(prst.toString());
        val rs = prst.executeQuery()
        if (rs.next()) {
          result = rs.getInt("pal_faktor").toString
        } else {
          prst = conn.prepareStatement(PalFactorDAOImpl.MMS_PAL_FAKT_QUERY)
          prst.setInt(1, avg.artNo.toInt)
          prst.setInt(2, avg.gebNo.toInt)
          val rs = prst.executeQuery()
          while (rs.next()) {
            result = rs.getInt("inh_vk_pal").toString
          }
        }
       }
     
    } catch {
      case sqlE: SQLException => {
        log.error("load pal factor  failed:" ,sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("load pal factor  failed:" ,e)
        throw e
      }
    } finally {
       if (rs != null) rs.close()
      if (prst != null) prst.close()
      if(conn !=null)conn.close()
    } //end of try

    result
  }

}