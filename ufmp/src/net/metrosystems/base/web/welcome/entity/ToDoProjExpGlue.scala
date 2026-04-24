package net.metrosystems.base.web.welcome.entity

import net.metrosystems.base.web.RootApp
import scala.collection.mutable.ListBuffer
import net.metrosystems.base.persistence.DBGlue
import net.metrosystems.base.util.UFMLogger._
import java.sql.{ Connection, PreparedStatement, ResultSet, SQLException }

@serializable
class ToDoProjExpGlue() extends DBGlue[ToDoProjExpEntity] {

  def defaultMapping = (rs: ResultSet) => new ToDoProjExpEntity(rs.getString("assortment"),
    rs.getLong("projekt_xd_id"),
    rs.getInt("puar"),
    rs.getString("flow"),
    rs.getString("DC"),
    rs.getString("cot"),
    rs.getString("Cut_Of_Time"),
    rs.getString("port"),
    rs.getDate(("delDay")),
    rs.getInt("positions"),
	rs.getBoolean("isAutoExpAllowed"),
    rs.getString("expStatus"))

  def load(id: Int) = _load("", List(id)).head
  def loadAll = _load("", Nil)

  /*To get all UnExported projects*/
  def getUnExportedAssortmnets(): ListBuffer[ToDoProjExpEntity] = {
    val unExportAssortmentList = ListBuffer[ToDoProjExpEntity]()
    try {
      log.debug("To get unexported assortments query is: " + qryForUnExportedAssortments)
      log.info("To get unexported assortments query start:" + System.currentTimeMillis())
      unExportAssortmentList ++= _load(qryForUnExportedAssortments, List.empty)
      log.info("To get unexported assortments query end:" + System.currentTimeMillis())
    } catch {
      case sqlE: SQLException => log.error("getUnExportedAssortmnets() failed due to: ", sqlE)
      case e: Throwable       => log.error("getUnExportedAssortmnets() failed due to: ", e)
    }
    unExportAssortmentList
  } //end of getUnExportedAssortmnets

  /*To get all exported projects*/

  def getExportedAssortments(): ListBuffer[ToDoProjExpEntity] = {
    val exportAssortmentList = ListBuffer[ToDoProjExpEntity]()
    try {
      log.debug("To get an exported assortments query is: " + qryForExportedAssortments)
      log.info("To get an exported assortments query start:" + System.currentTimeMillis())
      exportAssortmentList ++= _load(qryForExportedAssortments, List.empty)
      log.info("To get an exported assortments query end:" + System.currentTimeMillis())
    } catch {
      case sqlE: SQLException => log.error("getExportedAssortments() failed due to: ", sqlE)
      case e: Throwable       => log.error("getExportedAssortments() failed due to: ", e)
    }
    exportAssortmentList
  } // end of getExportedAssortments

  /*********************************************************SQL Queries********************************************************************/

  /**
   * Query to get UnExported Projects
   */
  val qryForUnExportedAssortments = """
      
    SELECT assortment,
projekt_xd_id,
  puar,
  flow,
  DC,
  Cut_Of_Time,
  cot,
  port,
  delday,
  positions,
  isAutoExpAllowed,
  (
  CASE
     WHEN TO_CHAR(sysdate,'HH24:MI') > cot
    THEN '1'
    ELSE '2'
  END) expStatus
FROM
  (SELECT DISTINCT proj.projekt_name assortment,
    proj.projekt_xd_id projekt_xd_id,
    eksg.eksg puar,
    DECODE (proj.kz_sortiment_typ, 2, 'CS','BBxD' ) flow,
    DECODE(proj.kz_sortiment_typ,2,b.log_lief_nr,null) DC,
    A.BEST_ENDE_ZEIT Cut_Of_Time,
    DECODE (A.BEST_ENDE_ZEIT, 1, NVL (proj.cot1, eksg_cot.best_ende_zeit1), 2, NVL (proj.cot2, eksg_cot.best_ende_zeit2) ) cot,
    DECODE (A.BEST_ENDE_ZEIT, 1, NVL(proj.port1,eksg_cot.port1), 2, NVL( proj.port2,eksg_cot.port2 ) ) port,
    b.liefer_dat delday,
    COUNT (b.subsys_art_nr) positions, proj.is_auto_exp_allowed as isAutoExpAllowed
  FROM zb_t_markt_best_temp_xd a,
    zb_t_markt_best_temp_art_xd b,
    zb_projekte_xd proj,
    zb_eksg_xd eksg,
    zb_eksg_best_ende_xd eksg_cot
  WHERE 1                    =1
  AND A.MARKT_BEST_TEMP_XD_ID=B.MARKT_BEST_TEMP_XD_ID
  AND TRUNC(A.BESTELL_DAT)   =trunc(sysdate)
  AND a.projekt_xd_id        =proj.projekt_xd_id
  AND eksg.eksg                =a.eksg
  AND proj.status           <> 'CLO'
  AND TRUNC (SYSDATE) BETWEEN proj.zeitr_von AND proj.zeitr_bis
  AND eksg.eksg_xd_id          = eksg_cot.eksg_xd_id
  AND eksg_cot.hier_lfd_markt IS NULL
  AND (b.SOLL_MENGE>0 or b.SOLL_MENGE_2>0 or b.SOLL_MENGE_3>0 or b.SOLL_MENGE_4>0)
  AND NOT EXISTS
    (SELECT 1
    FROM zb_t_export_steuerung_xd EXP
    WHERE exp.project_xd_id   =a.projekt_xd_id
    AND TRUNC(exp.bestell_dat)=TRUNC(sysdate)
    AND exp.liefer_dat        =b.liefer_dat
    AND exp.erste_zweite_lief_kz=a.BEST_ENDE_ZEIT
    and (exp.LAGER_LIEF_NR=b.log_lief_nr or exp.LAGER_LIEF_NR=0)
    AND EXP.EXP_TYP IN (4,12,20)
    )
  GROUP BY proj.projekt_name,
  proj.projekt_xd_id,
    eksg.eksg,
    DECODE (proj.kz_sortiment_typ, 2, 'CS','BBxD' ),
     DECODE(proj.kz_sortiment_typ,2,b.log_lief_nr,null),
     A.BEST_ENDE_ZEIT ,
    DECODE (A.BEST_ENDE_ZEIT, 1, NVL (proj.cot1, eksg_cot.best_ende_zeit1), 2, NVL (proj.cot2, eksg_cot.best_ende_zeit2) ) ,
    DECODE (A.BEST_ENDE_ZEIT, 1,NVL(proj.port1,eksg_cot.port1), 2, NVL( proj.port2,eksg_cot.port2 ) ),
    b.liefer_dat,
    proj.is_auto_exp_allowed
  )
ORDER BY expStatus asc,PUAR asc,
  COT,
  PORT ,
  ASSORTMENT,
  DC,
  DELDAY 
  
  """

  /**
   * Query to get Exported Projects
   */

  val qryForExportedAssortments = """ 
     
SELECT assortment,
projekt_xd_id,
  puar,
  flow,
  DC,
 Cut_Of_Time,
  cot,
  port,
  delday,
  positions,
  isAutoExpAllowed,
  '3' expStatus
FROM
  (SELECT DISTINCT proj.projekt_name assortment,
  proj.projekt_xd_id projekt_xd_id,
    eksg.eksg puar,
     DECODE (proj.kz_sortiment_typ, 2, 'CS','BBxD' ) flow,
    DECODE(proj.kz_sortiment_typ,2,b.log_lief_nr,NULL) DC,
    A.BEST_ENDE_ZEIT Cut_Of_Time,
    DECODE (A.BEST_ENDE_ZEIT, 1, NVL (proj.cot1, eksg_cot.best_ende_zeit1), 2, NVL (proj.cot2, eksg_cot.best_ende_zeit2) ) cot,
    DECODE (A.BEST_ENDE_ZEIT, 1, NVL(proj.port1,eksg_cot.port1), 2, NVL( proj.port2,eksg_cot.port2 )) port,
    b.liefer_dat delday,
    COUNT (b.subsys_art_nr) positions, proj.is_auto_exp_allowed as isAutoExpAllowed
  FROM zb_t_markt_best_temp_xd a,
    zb_t_markt_best_temp_art_xd b,
    zb_projekte_xd proj,
    zb_eksg_xd eksg,
    zb_eksg_best_ende_xd eksg_cot
    WHERE 1                    =1
  AND A.MARKT_BEST_TEMP_XD_ID=B.MARKT_BEST_TEMP_XD_ID
  AND TRUNC(A.BESTELL_DAT)   =trunc(sysdate)
  AND a.projekt_xd_id        =proj.projekt_xd_id
  AND proj.status           <> 'CLO'
  AND TRUNC (SYSDATE) BETWEEN proj.zeitr_von AND proj.zeitr_bis
  AND eksg.eksg                =a.eksg
  AND eksg.eksg_xd_id          = eksg_cot.eksg_xd_id
  AND (b.SOLL_MENGE>0 or b.SOLL_MENGE_2>0 or b.SOLL_MENGE_3>0 or b.SOLL_MENGE_4>0)
  AND eksg_cot.hier_lfd_markt IS NULL
   AND EXISTS
    (SELECT 1
    FROM zb_t_export_steuerung_xd EXP
    WHERE exp.project_xd_id   =a.projekt_xd_id
    AND TRUNC(exp.bestell_dat)=TRUNC(sysdate)
    AND exp.liefer_dat        =b.liefer_dat
    AND exp.erste_zweite_lief_kz=a.BEST_ENDE_ZEIT
    and (exp.LAGER_LIEF_NR=b.log_lief_nr or exp.LAGER_LIEF_NR=0)
    AND EXP.EXP_TYP IN (4,12,20)
    )
  GROUP BY proj.projekt_name,
  proj.projekt_xd_id,
    eksg.eksg,
     DECODE (proj.kz_sortiment_typ, 2, 'CS','BBxD' ),
    DECODE (A.BEST_ENDE_ZEIT, 1, NVL (proj.cot1, eksg_cot.best_ende_zeit1), 2, NVL (proj.cot2, eksg_cot.best_ende_zeit2) ) ,
    DECODE(proj.kz_sortiment_typ,2,b.log_lief_nr,NULL),
    A.BEST_ENDE_ZEIT ,
    DECODE (A.BEST_ENDE_ZEIT, 1, NVL(proj.port1,eksg_cot.port1), 2, NVL( proj.port2,eksg_cot.port2 ) ),
    b.liefer_dat,
    proj.is_auto_exp_allowed
  )
ORDER BY PUAR,
  COT DESC,
  PORT,
  ASSORTMENT,
  DC,
  DELDAY DESC
   
"""

}