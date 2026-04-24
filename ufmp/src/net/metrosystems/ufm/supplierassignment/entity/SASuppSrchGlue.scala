package net.metrosystems.ufm.supplierassignment.entity

import java.sql.ResultSet
import net.metrosystems.base.persistence.DBGlue
import net.metrosystems.base.util.UFMLogger.log
import scala.collection.mutable.ListBuffer
import java.sql.PreparedStatement
import java.sql.SQLException
import net.metrosystems.base.web.RootApp
import net.metrosystems.base.util.DateUtil
import java.util.Date
import net.metrosystems.base.web.RootAppConstants
import java.sql.Connection
import net.metrosystems.ufm.common.masterdata.ArticleInfoEntity

//constructor parameter needs to be changed
@serializable
class SASuppSrchGlue(selArtEnty: SAArticleEntity) extends DBGlue[SASuppSrchRsltEntity] {
  log.debug("call SA Suplr Srch Glue")

  def defaultMapping = (rs: ResultSet) => SASuppSrchRsltEntity(rs.getInt("artNo"),
    rs.getString("art_bez"), rs.getBoolean(""))

  def load(id: Int) = _load("", List(id)).head
  def save(entitiy: SASuppSrchRsltEntity) = {}
  def update(entity: SASuppSrchRsltEntity) = {}
  def loadAll = _load("", Nil)
  
  var utilGlue:Option[SAUtilGlue] = None

  /**
   * To get supplier entities satisfying given search criteria
   */
  def getSuplrList(ordDate: Date, delDate: Date, projId: Long, ordCycle: Int, ordType: String, enty: SASuppSrchFilterEntity,saDCEnty:SADCEntity) = {

    var con:Connection=null 
    val supList = ListBuffer[SASuppSrchRsltEntity]() 
    var pStmtSuplrSrch: PreparedStatement = null
    var rs: ResultSet = null
    log.debug("Supplier Assignment Supplier Search Query:" + getSuplrSrchQry(enty))
    try {
      con = RootApp.datasource.getConnection()
      utilGlue = Some(new SAUtilGlue(con))
      if (selArtEnty != null) {
        pStmtSuplrSrch = con.prepareStatement(getSuplrSrchQry(enty))
        pStmtSuplrSrch.setDate(1, DateUtil.toSqlDate(DateUtil.getNextDayDate(new Date()))) //next day
        pStmtSuplrSrch.setDate(2, DateUtil.toSqlDate(DateUtil.getNextDayDate(new Date()))) //next day
        pStmtSuplrSrch.setInt(3, selArtEnty.artNr) //art no
        pStmtSuplrSrch.setInt(4, selArtEnty.varNr) //var no
        pStmtSuplrSrch.setInt(5, selArtEnty.gebiNr) //bndl no
        pStmtSuplrSrch.setInt(6, RootApp.vl) //sl no
        pStmtSuplrSrch.setInt(7, selArtEnty.artNr) //art no
        pStmtSuplrSrch.setInt(8, selArtEnty.varNr) //var no
        pStmtSuplrSrch.setInt(9, selArtEnty.gebiNr) //bndl no
        pStmtSuplrSrch.setString(10, "I") //del type
        pStmtSuplrSrch.setDate(11, DateUtil.toSqlDate(calculateSelectionDate(con, ordDate, delDate, false, 0, ordType))) //request date
        pStmtSuplrSrch.setDate(12, DateUtil.toSqlDate(ordDate)) //ord date
        pStmtSuplrSrch.setDate(13, DateUtil.toSqlDate(delDate)) //del date
        pStmtSuplrSrch.setInt(14, ordCycle) //ord cycle (cutoff time)
        pStmtSuplrSrch.setLong(15, projId) //project id
        pStmtSuplrSrch.setString(16, ordType) //order type
        
      } else {
    	  //pStmtSuplrSrch = con.prepareStatement(getSuplrSrchQry(enty))
        //another call may arrive over here...
        //as of now we dint find any jumping into that code
      }
      rs = pStmtSuplrSrch.executeQuery()
      while (rs.next()) {
        val supEnty = SASuppSrchRsltEntity(rs.getInt(4), rs.getString(2))
        supEnty.artNo_=(rs.getLong(1))
        supEnty.artVar_=(rs.getInt(3))
        supList.+=(supEnty)
      }
      if(supList.size > 0) utilGlue.get.setBubpForSuplrs(selArtEnty.artNr,selArtEnty.varNr,supList,if(getDefaultValForBubp(con) == 1) delDate else ordDate)
    } catch {
      case sqlE: SQLException => {
        log.error("getSuplrList for a given filter criteria is failed:" ,sqlE)
        con.rollback()
        throw sqlE
      }
      case e: Throwable => {
        log.error("getSuplrList for a given filter criteria is failed:" ,e)
        throw e
      }
    } finally {
      /* do finally operations */
      if(utilGlue!=None){
      utilGlue.get.closeStatements; utilGlue = None
      }
      if (rs != null) rs.close()
      if (pStmtSuplrSrch != null) pStmtSuplrSrch.close()
      if (con != null) con.close()
    } //end of try
    supList
  } //end of getSuplrList
  
  /**get article list from In memory */
  def getMDArticleList(delDay:Date) = {
    /** Get the In Memory Article Information */
    var mdArtList = ListBuffer[ArticleInfoEntity]()
    try {
      
      mdArtList = ListBuffer().++=(DateUtil.isPastDate(delDay) match  {
        /*incase of history date it no need to pass del day as parameter , else  pass del day as parameter */
         case true => (RootApp.proxyMD.getArticleInfoMap().values.toList).filter(_.eksg == 0)
         case _    => (RootApp.proxyMD.getArticleInfoMap(delDay).values.toList).filter(_.eksg == 0)
       })
      
      /*log.debug("Start setStoreHierLfd ...")
      setStoreHierLfd()
      log.debug("After setStoreHierLfd ...")*/
    } catch {
      case e: Exception => {
        log.debug(" In Memory Article  Failed:" , e)
        throw new Exception("  In memory data not loaded.Please contact Administrator...")
      }
    }
    log.debug(" In Memory Article  size:" + mdArtList.size)
    mdArtList
  } //end of getMDArticleList

  def calculateSelectionDate(con: Connection, ordDate: Date, delDate: Date, flag: Boolean, suplrNo: Int, ordType: String) = {
    val bewBubp = getSuplrBewBubp(con, suplrNo, delDate)
    (bewBubp != 0) match {
      case true => {
        bewBubp.intValue match {
          case 1 => ordType match {
            case RootAppConstants.ORDER_TYPE_BBXD_ORDER_STRING | RootAppConstants.ORDER_TYPE_RUSH_ORDER_STRING => {
              val selDate = DateUtil.calLeadtimeCorrDelDate(RootApp.isSunLeadTimeCorr, Option(RootApp.bbxdLeadTime.toInt), delDate)
              (selDate.before(ordDate)) match {
                case true => ordDate
                case false => selDate
              }
            }
            case _ => delDate
          }
          case _ => ordDate
        }
      }
      case false => null
    }
  }

  def getSuplrBewBubp(con: Connection, suplrNo: Int, selDate: Date) = {
    (suplrNo != 0) match {
      case true => {
        val pStmt = con.prepareStatement(getSuplrBewBubpQry)
        try {
          pStmt.setInt(1, suplrNo)
          pStmt.setDate(2, DateUtil.toSqlDate(selDate))
          val rs = pStmt.executeQuery()
          if (rs.next()) rs.getBigDecimal(1) else null
        } catch {
          case e: Exception =>
            log.error("getSuplrBewBubp failed: " ,e)
            null
        } finally {
          if (pStmt != null) pStmt.close()
        }
      }
      case false => getDefaultValForBubp(con)
    }
  }

  def getDefaultValForBubp(con: Connection) = {
    val pStmt = con.prepareStatement(getDefaultValForBubpQry)
    try {
      val rs = pStmt.executeQuery()
      if (rs.next()) rs.getBigDecimal(1) else null
    } catch {
      case e: Exception =>
        log.error("getSuplrBewBubp failed: " ,e)
        null
    } finally {
      if (pStmt != null) pStmt.close()
    }
  }

  val getDefaultValForBubpQry =
    """
    select text
		  from li_text
		 where module  = 'LM501F11'
		   and arg1    = 'DEFAULT_BUBP'
		   and lang_id = 'GER'
    """

  val getSuplrBewBubpQry =
    """
    SELECT bew_bubp
			  FROM li_lts_bewertung_ek_preis
			 WHERE lief_nr = :liefNr
			   AND trunc( :selectionDate ) between gueltig_ab and gueltig_bis
    """

  def getSuplrSrchQry(enty: SASuppSrchFilterEntity) =
    """
    SELECT DISTINCT lief.art_nr AS articleNumber, 
		 li.match_name 			AS supplierMatchName,
		 lief.var               AS variant, 
    	 li.lief_nr          	AS supplierNumber  
    	 FROM li_lieferant li, 
    		 li_allg liallg, 
    		ma_var_gebi_lief lief 
    	 , (SELECT art_nr, var, gebi_nr, lief_nr, sperr2.hier_lfd, 
		         NVL (sperr_stat_vl, sperr_stat_vl0) sperr_stat 
		    FROM (SELECT ma.art_nr, ma.var, ma.gebi_nr, ma.lief_nr, ma.hier_lfd, 
		                 ma.sperr_stat sperr_stat_vl0, 
		                 LEAD ( ma.sperr_stat, 1) OVER (PARTITION BY ma.art_nr, ma.var, ma.gebi_nr, ma.lief_nr ORDER BY ma.hier_lfd, 
		                  ma.gueltig_ab) sperr_stat_vl, 
		                 LAG ( ma.hier_lfd, 1) OVER (PARTITION BY ma.art_nr, ma.var, ma.gebi_nr, ma.lief_nr ORDER BY ma.hier_lfd, 
		                  ma.gueltig_ab) previous_vl, 
                         LEAD ( ma.hier_lfd, 1) OVER (PARTITION BY ma.art_nr, ma.var, ma.gebi_nr, ma.lief_nr ORDER BY ma.hier_lfd, 
                          ma.gueltig_ab) next_vl 
                   	FROM ma_hier_var_gebi_lief_dat ma,
    				rt_vl2 vl 
         			WHERE ma.hier_lfd IN (0, vl.hier_lfd) 
         			AND trunc(?) BETWEEN  ma.gueltig_ab AND  ma.gueltig_bis 
         			AND trunc(?) BETWEEN  vl.gueltig_ab AND  vl.gueltig_bis 
         			AND ? 		= ma.art_nr 
         			AND ? 	= ma.var 
         			AND ? 	= ma.gebi_nr 
         			AND ? 		= vl.vl 
		    
		             AND  not exists  (SELECT ats.wert_von  from am_t_steuerung ats  
		                  where to_number(wert_von) = to_number(ma.lief_nr)
		                    and  upper(dg_name) like '%MDL%'
		                 )
    
         			) sperr2, rt_vl2 vl2  
         	WHERE (sperr2.hier_lfd = 0 OR sperr2.hier_lfd = vl2.hier_lfd) 
         	AND previous_vl IS NULL 
         ) sperr 
    	 WHERE 
    	 lief.art_nr 			= ? 
    	 AND lief.var 			= ? 
    	 AND lief.gebi_nr 		= ? 
    	 AND lief.lief_nr 		= liallg.lief_nr 
    	 AND lief.lief_nr 		= li.lief_nr 
    	 AND lief.lief_nr 		= sperr.lief_nr 
    	 AND sperr.sperr_stat = 0 
    	 AND liallg.loesch_kz 	= 0 
    	 AND liallg.lief_art 	!= ?
    	 AND trunc(?) BETWEEN liallg.gueltig_ab AND liallg.gueltig_bis 
    	 AND li.lief_nr NOT IN (SELECT zb.lief_nr
                FROM
                zb_bestellung zb,
                zb_bkz_verteilung zbkz
                WHERE
                zb.tid=zbkz.tid_lief
                 AND zb.bestell_dat = ? 
                 AND zb.liefer_dat = ? 
                 AND zb.erste_zweite_lief_kz = ? 
                 AND zb.PROJEKT_XD_ID = ?
                 AND zb.status IN ('ORDERED' , 'EXP' , 'EXP_MDLS' , 'EXP_TD')
                 AND zb.bestell_typ = ? 
		 )""".concat(if (enty.supNo != null && !enty.supNo.trim().equals("")) "AND li.lief_nr IN(" + enty.supNo + ")" else "").concat(if (enty.supName != null && !enty.supName.toString.trim().equals("")) "AND li.match_name like '" + enty.supName + "'" else "").concat(" ORDER BY li.lief_nr")
}