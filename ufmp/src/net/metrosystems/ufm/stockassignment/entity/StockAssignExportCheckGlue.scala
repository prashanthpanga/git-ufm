package net.metrosystems.ufm.stockassignment.entity

import java.sql.ResultSet
import java.util.Date
import scala.annotation.serializable
import net.metrosystems.base.persistence.DBGlue
import net.metrosystems.base.util.DateUtil
import net.metrosystems.base.web.RootApp
import net.metrosystems.ufm.common.calc.ArtVarGeb
import scala.collection.mutable.ListBuffer
import org.apache.wicket.model.ResourceModel
import java.sql.SQLException
//import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.util.UFMLogger
import StockAssignExportCheckGlue.log 

object StockAssignExportCheckGlue {
	val log = UFMLogger.namedLog(classOf[StockAssignExportCheckGlue].getCanonicalName())	
}

@serializable 
class StockAssignExportCheckGlue() extends DBGlue[ExportPreCheckEntity] {

def defaultMapping = (rs: ResultSet) => new ExportPreCheckEntity(rs.getInt("dc")
		  															, rs.getInt("art")
		  															, rs.getInt("var")
		  															, rs.getInt("gebi")
		  															, rs.getInt("ord_nr")
		  															, rs.getFloat("ord_qty")
		  															, rs.getFloat("phy_qty")
		  															, rs.getFloat("toatal_assign_qty")
		  															, rs.getFloat("assign_qty")
  																	 )
  def loadAll() = _load("",Nil)
  def load(id: Int) = _load("", List(id)).head  
  def save() = {}
  def save(entitiy: ExportPreCheckEntity) = {}
  def update(entity: ExportPreCheckEntity) = {}	
  
  
  /**
   * To get the export precheck list
   */
  def doExportPreChecks(projectId: Int, ordDate: Date, delDate: Date, cutOff: Int, selDC: String): ListBuffer[ExportPreCheck] = {
    var message = new StringBuffer("")
    val con  = getConnection()
    //val pstmt = con.prepareStatement(exportPreCheckQry)
    
    val pstmt = (selDC != null && selDC.nonEmpty) match { case true => con.prepareStatement(exportPreCheckQry_head + exportPreCheckQry_dcfilter + exportPreCheckQry_tail)      
                                                          case _    => con.prepareStatement(exportPreCheckQry_head + exportPreCheckQry_tail) }
    
    var lstExpPreChk = ListBuffer[ExportPreCheck]()
    try {
      pstmt.setDate(1, DateUtil.toSqlDate(ordDate))
      pstmt.setDate(2, DateUtil.toSqlDate(delDate))
      pstmt.setInt(3, projectId)
      pstmt.setInt(4, cutOff)
      //IM20774603 added validity check for project article
    //  pstmt.setDate(5, DateUtil.toSqlDate(ordDate))
      
      /* Set the specific parameter for DC */
      (selDC != null && selDC.nonEmpty) match { case true => pstmt.setString(5, selDC); case _ => /* Do nothing */ }
      
      /* Execute the Query */
      val rsExpPreChk = pstmt.executeQuery()
      while(rsExpPreChk.next()) {
        val dc = rsExpPreChk.getInt("dc")
        val artNr = rsExpPreChk.getInt("art")
        val varNr = rsExpPreChk.getInt("var")
        val gebiNr = rsExpPreChk.getInt("gebi")
        val orderNr = rsExpPreChk.getInt("ord_nr")
        val ordQty = rsExpPreChk.getFloat("ord_qty")
        val phyQty = rsExpPreChk.getFloat("phy_qty")
        val taotalAssignQty = rsExpPreChk.getFloat("total_assign_qty")
        val assignQty = Option(rsExpPreChk.getFloat("assign_qty")).getOrElse(0f)
        val moq = rsExpPreChk.getFloat("moq")
        if((taotalAssignQty - phyQty) > moq )lstExpPreChk.append(ExportPreCheck(ArtVarGeb(artNr, varNr, gebiNr), dc, orderNr, ordQty, phyQty, taotalAssignQty, assignQty))
      }
      if (rsExpPreChk != null) rsExpPreChk.close()
      
//      //Message:-Distribution is > physical stock for the below articles. Save not possible. Please correct!!
//      val artLst = lstExpPreChk.groupBy(_.avg)//.filter(art => art.phyQty - art.totalAssignQty < 0)
//      if(artLst.size > 0) {
//        message.append(getI18n("ExportPreCheckMessage"))
//        //construct the message for export pre-check
//        // Article, Var, Bundle, DC, OrderNo, OrderQty, PhyQty, TotalDist, CurrDist, PhyQty - TotalDist 
//        artLst.foreach(art => {
//          message.append(art._1.toString()+";")
//          val artDCOrd = art._2
//          artDCOrd.foreach(ord => {
//            val diff = ord.phyQty - ord.totalAssignQty
////            message.append(ord.dc+"\t"+ord.orderNr+"\t"+ord.ordQty+"\t"+ord.phyQty+"\t"+ord.totalAssignQty+"\t"+ord.assignQty+"\t"+diff+"\n")
//            })
//        })
//      }
    } catch {
      case sqlE: SQLException => {
        log.error("Export Pre-Check Failed. Message" + lstExpPreChk.toString() ,sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("Export Pre-Check Failed. Message" + lstExpPreChk.toString() ,e)
        throw e
      }
    } finally {
      if (con != null) con.close()
    } //end of try    
//    message
    lstExpPreChk
  }
  
//   
//  def doExportPreChecks_Original(projectId: Int, ordDate: Date, delDate: Date, cutOff: Int): StringBuffer = {
//    var message = new StringBuffer("")
//    val con  = getConnection()
//    val pstmt = con.prepareStatement(exportPreCheckQry)
//    var lstExpPreChk = ListBuffer[ExportPreCheck]()
//    try {
//      pstmt.setDate(1, DateUtil.toSqlDate(ordDate))
//      pstmt.setDate(2, DateUtil.toSqlDate(delDate))
//      pstmt.setInt(3, projectId)
//      pstmt.setInt(4, cutOff)
//      /* Execute the Query */
//      val rsExpPreChk = pstmt.executeQuery()
//      while(rsExpPreChk.next()) {
//        val dc = rsExpPreChk.getInt("dc")
//        val artNr = rsExpPreChk.getInt("art")
//        val varNr = rsExpPreChk.getInt("var")
//        val gebiNr = rsExpPreChk.getInt("gebi")
//        val orderNr = rsExpPreChk.getInt("ord_nr")
//        val ordQty = rsExpPreChk.getFloat("ord_qty")
//        val phyQty = rsExpPreChk.getFloat("phy_qty")
//        val taotalAssignQty = rsExpPreChk.getFloat("total_assign_qty")
//        val assignQty = Option(rsExpPreChk.getFloat("assign_qty")).getOrElse(0f)
//        lstExpPreChk.append(ExportPreCheck(ArtVarGeb(artNr, varNr, gebiNr), dc, orderNr, ordQty, phyQty, taotalAssignQty, assignQty))
//      }
//      //Message:-Distribution is > physical stock for the below articles. Save not possible. Please correct!!
//      val artLst = lstExpPreChk.groupBy(_.avg)//.filter(art => art.phyQty - art.totalAssignQty < 0)
//      if(artLst.size > 0) {
//        message.append(getI18n("ExportPreCheckMessage"))
//        //construct the message for export pre-check
//        // Article, Var, Bundle, DC, OrderNo, OrderQty, PhyQty, TotalDist, CurrDist, PhyQty - TotalDist 
//        artLst.foreach(art => {
//          message.append(art._1.toString()+";")
//          val artDCOrd = art._2
//          artDCOrd.foreach(ord => {
//            val diff = ord.phyQty - ord.totalAssignQty
////            message.append(ord.dc+"\t"+ord.orderNr+"\t"+ord.ordQty+"\t"+ord.phyQty+"\t"+ord.totalAssignQty+"\t"+ord.assignQty+"\t"+diff+"\n")
//            })
//        })
//      }
//    }
//    message
//  }
  
  private def getConnection() = {
    RootApp.datasource.getConnection()
  }
  	//IM20774603 added validity check for project article
    val exportPreCheckQry_head = """
       select zb_pred.lager_lief_nr dc,
zbv.art_nr art,
zbv.var as var,
zbv.gebi_nr gebi,
zb_stock.bestell_nr ord_nr,
zlb.bestell_menge ord_qty,
nvl(zlb.liefer_menge,0) phy_qty,
nvl(zlb.verteilte_menge,0) total_assign_qty,
sum(nvl(zbv.akt_menge_1, 0)+
nvl(zbv.akt_menge_2, 0)+
nvl(zbv.akt_menge_3, 0)+
nvl(zbv.akt_menge_4, 0)) as assign_qty,
zbv.miab_menge moq
from
--zb_projektartikel_xd zpax,
zb_bestellung zb_pred, --PRED
zb_bestellung zb_stock, --STOCK
zb_bkz_verteilung zbv,
zb_lief_bestellung zlb
where 1=1
-- zpax.art_nr = zbv.art_nr
-- and zpax.var = zbv.var
-- and zpax.gebi_nr = zbv.gebi_nr
and zlb.art_nr = zbv.art_nr
and zlb.var = zbv.var
and zlb.gebi_nr = zbv.gebi_nr
and zb_pred.tid = zbv.tid
and zlb.tid = zbv.tid_lief
and zb_stock.tid(+) = zbv.tid_lief
and zb_pred.bestell_typ = 'STAS'
and nvl(zlb.liefer_menge,0) >= 0
and nvl(zlb.verteilte_menge,0) > 0
and (zlb.liefer_menge is not null and (zlb.liefer_menge - nvl(zlb.verteilte_menge,0) < 0))
and zb_pred.bestell_dat = trunc(?)
and zb_pred.liefer_dat = trunc(?)
and zb_pred.projekt_xd_id = ?
and zb_pred.erste_zweite_lief_kz = ?
-- and trunc(?) between gueltig_ab and gueltig_bis
   """
      
   val exportPreCheckQry_dcfilter = """ and zb_pred.lager_lief_nr = ? """
     
   val exportPreCheckQry_tail = """ 
           group by zb_pred.lager_lief_nr, zbv.art_nr, zbv.var, zbv.gebi_nr, zb_stock.bestell_nr, zlb.bestell_menge, 
                    nvl(zlb.liefer_menge,0), nvl(zlb.verteilte_menge,0),zbv.miab_menge
           having sum(nvl(zbv.akt_menge_1, 0)+nvl(zbv.akt_menge_2, 0)+nvl(zbv.akt_menge_3, 0)+nvl(zbv.akt_menge_4, 0)) > 0   
   """
      
  // This method is used to return the i18n value from properties files. 
  def getI18n(key: String): String = {
    (new ResourceModel(key).getObject()).trim()
  }    
      
}//end of class StockAssignExportGlue

@serializable
case class ExportPreCheckEntity (
            var dc: Int
            , var artNr: Int
            , var varNr: Int
            , var gebiNr: Int
            , var orderNr: Int
            , var ordQty: Float
            , var PhyQty: Float
            , var totalAssignQty : Float
            , var assignQty : Float
            ) //end of class
            
@serializable
case class ExportPreCheck (
            var avg: ArtVarGeb
            , var dc: Int
            , var orderNr: Int
            , var ordQty: Float
            , var phyQty: Float
            , var totalAssignQty : Float
            , var assignQty : Float
            ) //end of class
            

