package net.metrosystems.ufm.ordermaintenance.xdock.entity

import java.math.BigInteger
import java.sql.Connection
import java.sql.PreparedStatement
import java.sql.ResultSet
import java.sql.SQLException
import java.sql.Statement
import java.text.SimpleDateFormat
import java.util.Date
import scala.annotation.serializable
import net.metrosystems.base.persistence.DBGlue
//import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.util.DateUtil
import net.metrosystems.base.util.StateChangeType
import net.metrosystems.base.web.RootAppConstants.FAX_STATUS
import net.metrosystems.base.web.RootAppConstants.PRED_TYP
import net.metrosystems.base.web.RootAppConstants.RUST_TYP
import net.metrosystems.base.web.RootAppConstants.RUSU_TYP
import net.metrosystems.base.web.RootAppConstants.STATUS_ADD
import net.metrosystems.base.web.RootAppConstants.STATUS_CLO
import net.metrosystems.base.web.RootAppConstants.STATUS_EPR
import net.metrosystems.base.web.RootAppConstants.STATUS_EXP
import net.metrosystems.base.web.RootAppConstants.STATUS_INITIAL
import net.metrosystems.base.web.RootAppConstants.STATUS_NEW
import net.metrosystems.base.web.RootAppConstants.STATUS_NOTIFIED
import net.metrosystems.base.web.RootAppConstants.STATUS_PRE_DEL
import net.metrosystems.base.web.RootAppConstants.STATUS_QU_UPD
import net.metrosystems.base.web.RootAppConstants.STATUS_PR_UPD
import net.metrosystems.base.web.RootAppConstants.BBST_TYP
import net.metrosystems.base.web.RootAppConstants.STATUS_DEL
import net.metrosystems.base.web.RootAppConstants.STATUS_ORDERED
import net.metrosystems.base.web.RootAppConstants.STATUS_UPD
import net.metrosystems.base.web.RootAppConstants.STATUS_PR_QU_UPD
import net.metrosystems.base.web.RootApp
import net.metrosystems.ufm.ordermaintenance.entity.OMFilterEntity
import scala.collection.mutable.ListBuffer
import net.metrosystems.base.web.RootAppConstants
import net.metrosystems.base.web.RootAppConstants.BBSU_TYP
import scala.collection.mutable.HashMap
import net.metrosystems.ufm.supplierassignment.entity.SAUtilGlue
import net.metrosystems.ufm.common.util.MRPUtils
import net.metrosystems.base.util.UFMLogger
import OMXDCUDGlue.log

object OMXDCUDGlue {
  val log = UFMLogger.namedLog(classOf[OMXDCUDGlue].getCanonicalName()) 
}
@serializable
class OMXDCUDGlue extends DBGlue[OMXDArticleEntity] {
  def defaultMapping = (rs: ResultSet) => {
    OMXDArticleEntity(
      rs.getInt("sgNo"), rs.getInt("artNo"), rs.getInt("varNo"), rs.getInt("gebiNo"),
      rs.getFloat("ufmPrice"), rs.getInt("ordNo"), rs.getFloat("dcMoq"), rs.getBoolean("dcOrdFactor"),
      rs.getFloat("suppMoq"), rs.getBoolean("suppOrdFactor"),
      rs.getString("ordStatus"), rs.getString("distOrdStatus"),
      rs.getDate("stocDelDay"), rs.getDate("stocOrdDay"),
      rs.getDate("distDelDay"), rs.getDate("distOrdDay"), rs.getInt("suppNo"), rs.getString("suppName"), rs.getInt("projArtId"), rs.getLong("tid"), rs.getFloat("ufmPrice"))

  } // end of  defaultMapping()

  def loadAll() = _load("", Nil)
  def load(id: Int) = _load("", List(id)).head

  def save() = {}
  def save(entitiy: OMXDArticleEntity) = {}
  def update(entity: OMXDArticleEntity) = {}

  /**
   * This method will insert distribution record into zb_bestellung , zb_lief_bestellun and  zb_bkz_verteilung tables
   */
 
  
  def doSave(artEnt: OMXDArticleEntity, filter: Option[OMFilterEntity], con: Connection, ispriceQtyUpd: Boolean = false): Int = {
	log.info(s"${RootAppConstants.TRANS_BEGIN} doSave OMXD process started.")
    var result = 0
    var pstmtHead: PreparedStatement = null
    var pstmtRUSTChild: PreparedStatement = null
    var pstmtRUSUChild: PreparedStatement = null
    var pstmtUpdDist: PreparedStatement = null
    var pstmtDELtoADD: PreparedStatement = null
    var pstmtPRUpd: PreparedStatement = null
    try {
       artEnt.dcEntities.foreach(dcEnty => {
      val addList = dcEnty.stEntities.filter(stEnty => ((stEnty.distQty > 0 || stEnty.distUpdStatus.equalsIgnoreCase(STATUS_ADD)) && stEnty.getChangeType == StateChangeType.ADD))
     val projVLID = getProjectVlXdId(artEnt.projId, con)
     val ordTyp: String = if (filter.get.isRushType) RUST_TYP else BBST_TYP
     var tidLief = dcEnty._tid
     /* UFM-545 Add article functionality it fails when condier MRP*/
     if (RootApp.considerMRP) {
        var artEntity = new ListBuffer[OMXDArticleEntity]()
        artEntity += artEnt
        /* to set MRP, VAT & GST for INDIA*/
        new MRPUtils().setRUSHORDMRPBUBPVATGST4ArtList(artEntity, artEnt.suppNo.toInt, dcEnty.dcno, artEnt.distOrdDay, true, con)
      }
      var isExcuteHeadIns = false
          var isExcuteDistIns = false
          var isExcuteDistUpd = false
          var isExcuteDELtoADD = false
          var utilGlue: Option[SAUtilGlue] = None
          utilGlue = Some(new SAUtilGlue(con))
          val paxdSupList = utilGlue.get.getPaxdSupplierList()
          paxdSupList.contains(artEnt.suppNo) match {
          case true =>{
                   
               addList.foreach(stEnty => { /*changed*/
      addList.isEmpty match {
        case true => log.debug("")
        case false => {
          tidLief = stEnty.tid_lief  /*For PAXD supplier we assign store tid_lef instead of aritcle tid*/      
          pstmtHead = con.prepareStatement(query4DistHeaderIns)
          /*check the RUSU or BUSU record in the zb_bestellung table ,if not exists then insert the record */
          if (tidLief == -1) {
            val ordTyp: String = if (filter.get.isRushType) RUSU_TYP else BBSU_TYP
            tidLief = getExistingTIDPAXD(ordTyp, filter, artEnt.projId, projVLID,artEnt.suppNo, stEnty.hier_lfd, DateUtil.toSqlDate(artEnt.distOrdDay), DateUtil.toSqlDate(artEnt.distDelDay), con)
          }
          tidLief match {
            case -1 => {
              tidLief = getTID(con)
              
              val ordNbr = genRUSHOrderNumber(con)
              pstmtHead.setLong(1, tidLief)
              pstmtHead.setLong(2, ordNbr)
              pstmtHead.setString(3, RUSU_TYP)
              pstmtHead.setDate(4, DateUtil.toSqlDate(artEnt.distOrdDay))
              pstmtHead.setDate(5, DateUtil.toSqlDate(artEnt.distDelDay))
              pstmtHead.setInt(6, filter.get.supNo.toInt)
              pstmtHead.setInt(7, dcEnty.dcno.toInt)
              pstmtHead.setObject(8, null)
              pstmtHead.setString(9, STATUS_NEW)
              pstmtHead.setString(10, null)
              pstmtHead.setLong(11, artEnt.projId)
              pstmtHead.setObject(12, null)
              pstmtHead.setObject(13, stEnty.hier_lfd) /*changed*/
              pstmtHead.setObject(14, RootApp.vl_HierLfd) /*changed*/
              pstmtHead.setString(15, FAX_STATUS)
              pstmtHead.setString(16, filter.get.loggedInUserID)
              pstmtHead.setTimestamp(17, DateUtil.utilDateToSqlTimestamp(new Date()))
              pstmtHead.setString(18, filter.get.loggedInUserID)
              pstmtHead.setTimestamp(19, DateUtil.utilDateToSqlTimestamp(new Date()))
              pstmtHead.setInt(20, filter.get.puarId)
              pstmtHead.execute()
            }
            
            case _ => /*nothing */
          } // end of match 
              stEnty.tid_lief = tidLief
          /* insert record into child table zb_lief_bestellung for price information */
              isArticleExistInLiefBestellung(tidLief, artEnt.projArtId, con) match {
            /*If record not existing in zb_lief_bestellung table then insert record with price info */
            case -1 => {
              pstmtRUSUChild = con.prepareStatement(query4RUSUChildTab)
              pstmtRUSUChild.setLong(1, tidLief)
              pstmtRUSUChild.setLong(2, artEnt.art)
              pstmtRUSUChild.setLong(3, artEnt.variant)
              pstmtRUSUChild.setLong(4, artEnt.gebi)
              pstmtRUSUChild.setLong(5, artEnt.subSysNo)

              if (artEnt.ufmOrdPrice == 0f) pstmtRUSUChild.setObject(6, null)
              else pstmtRUSUChild.setFloat(6, artEnt.ufmOrdPrice)

              pstmtRUSUChild.setString(7, filter.get.loggedInUserID)
              pstmtRUSUChild.setTimestamp(8, DateUtil.utilDateToSqlTimestamp(new Date()))
              pstmtRUSUChild.setString(9, filter.get.loggedInUserID)
              pstmtRUSUChild.setTimestamp(10, DateUtil.utilDateToSqlTimestamp(new Date()))
              pstmtRUSUChild.setInt(11, artEnt.projArtId)
              pstmtRUSUChild.setFloat(12, artEnt.mrp)
              pstmtRUSUChild.setFloat(13, artEnt.vat)
              pstmtRUSUChild.setInt(14, artEnt.EK_MWST)
              pstmtRUSUChild.setString(15, artEnt.hsn)
              pstmtRUSUChild.setFloat(16, artEnt.cGST)
              pstmtRUSUChild.setFloat(17, artEnt.sGST)
              pstmtRUSUChild.setFloat(18, artEnt.iGST)
              pstmtRUSUChild.setFloat(19, artEnt.cess)
              pstmtRUSUChild.execute()
                      }
            /*If record  existing in zb_lief_bestellung table and Re-added the deleted article  then Update  price info */
            case _ => {
              (artEnt.isAddedArticle || artEnt.is1StAddArtcile) match {
                case true => {
                  pstmtPRUpd = con.prepareStatement(priceUpdQry(false))
                  log.debug(" doSave()=> priceUpdQry:" + priceUpdQry(false))

                  if (artEnt.ufmOrdPrice == 0f) pstmtPRUpd.setObject(1, null) // zb_lief_bestellung.ek_preis_eur
                  else pstmtPRUpd.setFloat(1, artEnt.ufmOrdPrice)
                  pstmtPRUpd.setObject(2, null) // zb_lief_bestellung.ek_preis_eur_letzt
                  /* To set the auditing fields */
                  pstmtPRUpd.setString(3, filter.get.loggedInUserID)
                  pstmtPRUpd.setTimestamp(4, DateUtil.utilDateToSqlTimestamp(new Date()))
                  pstmtPRUpd.setLong(5, tidLief) // zb_lief_bestellung.tid
                  pstmtPRUpd.setInt(6, artEnt.projArtId) // zb_lief_bestellung.projektartikel_xd_id
                  pstmtPRUpd.execute()
                }
                case _ => /*nothing to do */
              } // end of  match 
            }
          } // end of recored check match 
    
         } // end of outer case 
        }
       })
      }
        
      case false =>{
      val addList = dcEnty.stEntities.filter(stEnty => ((stEnty.distQty > 0 || stEnty.distUpdStatus.equalsIgnoreCase(STATUS_ADD)) && stEnty.getChangeType == StateChangeType.ADD))
      addList.isEmpty match {
        case true => log.debug("")
        case false => {
          val ordTyp: String = if (filter.get.isRushType) RUST_TYP else BBST_TYP
          //val ordTyp: String = if (filter.get.isRushType) RUSU_TYP else BBST_TYP
          /*insert into header table zb_bestellung*/
          val projVLID = getProjectVlXdId(artEnt.projId, con)
          // val projektXdId = artEnt.projId
          var isExcuteHeadIns = false
          var isExcuteDistIns = false
          var isExcuteDistUpd = false
          var isExcuteDELtoADD = false

          tidLief = dcEnty._tid
          pstmtHead = con.prepareStatement(query4DistHeaderIns)
          /*check the RUSU record in the zb_bestellung table ,if not exists then insert the record */
          if (tidLief == -1) {
            tidLief = getExistingTID(RUSU_TYP, filter, artEnt.projId, projVLID, 0, DateUtil.toSqlDate(artEnt.distOrdDay), DateUtil.toSqlDate(artEnt.distDelDay), con)
          }
          tidLief match {
            case -1 => {
              tidLief = getTID(con)
              val ordNbr = genRUSHOrderNumber(con)
              pstmtHead.setLong(1, tidLief)
              pstmtHead.setLong(2, ordNbr)
              pstmtHead.setString(3, RUSU_TYP)
              pstmtHead.setDate(4, DateUtil.toSqlDate(artEnt.distOrdDay))
              pstmtHead.setDate(5, DateUtil.toSqlDate(artEnt.distDelDay))
              pstmtHead.setInt(6, filter.get.supNo.toInt)
              pstmtHead.setInt(7, dcEnty.dcno.toInt)
              pstmtHead.setObject(8, null)
              pstmtHead.setString(9, STATUS_NEW)
              pstmtHead.setString(10, null)
              pstmtHead.setLong(11, artEnt.projId)
              pstmtHead.setObject(12, null)
              pstmtHead.setObject(13, null)
              pstmtHead.setObject(14, RootApp.vl_HierLfd)
              pstmtHead.setString(15, FAX_STATUS)
              pstmtHead.setString(16, filter.get.loggedInUserID)
              pstmtHead.setTimestamp(17, DateUtil.utilDateToSqlTimestamp(new Date()))
              pstmtHead.setString(18, filter.get.loggedInUserID)
              pstmtHead.setTimestamp(19, DateUtil.utilDateToSqlTimestamp(new Date()))
              pstmtHead.setInt(20, filter.get.puarId)
              pstmtHead.execute()
            }
            case _ => /*nothing */
          } // end of match 

          /* insert record into child table zb_lief_bestellung for price information */
          isArticleExistInLiefBestellung(tidLief, artEnt.projArtId, con) match {
            /*If record not existing in zb_lief_bestellung table then insert record with price info */
            case -1 => {
              pstmtRUSUChild = con.prepareStatement(query4RUSUChildTab)
              pstmtRUSUChild.setLong(1, tidLief)
              pstmtRUSUChild.setLong(2, artEnt.art)
              pstmtRUSUChild.setLong(3, artEnt.variant)
              pstmtRUSUChild.setLong(4, artEnt.gebi)
              pstmtRUSUChild.setLong(5, artEnt.subSysNo)

              if (artEnt.ufmOrdPrice == 0f) pstmtRUSUChild.setObject(6, null)
              else pstmtRUSUChild.setFloat(6, artEnt.ufmOrdPrice)

              pstmtRUSUChild.setString(7, filter.get.loggedInUserID)
              pstmtRUSUChild.setTimestamp(8, DateUtil.utilDateToSqlTimestamp(new Date()))
              pstmtRUSUChild.setString(9, filter.get.loggedInUserID)
              pstmtRUSUChild.setTimestamp(10, DateUtil.utilDateToSqlTimestamp(new Date()))
              pstmtRUSUChild.setInt(11, artEnt.projArtId)
              pstmtRUSUChild.setFloat(12, artEnt.mrp)
              pstmtRUSUChild.setFloat(13, artEnt.vat)
              pstmtRUSUChild.setInt(14, artEnt.EK_MWST)
              pstmtRUSUChild.setString(15, artEnt.hsn)
              pstmtRUSUChild.setFloat(16, artEnt.cGST)
              pstmtRUSUChild.setFloat(17, artEnt.sGST)
              pstmtRUSUChild.setFloat(18, artEnt.iGST)
              pstmtRUSUChild.setFloat(19, artEnt.cess)
              pstmtRUSUChild.execute()
            }
            /*If record  existing in zb_lief_bestellung table and Re-added the deleted article  then Update  price info */
            case _ => {
              (artEnt.isAddedArticle || artEnt.is1StAddArtcile) match {
                case true => {
                  pstmtPRUpd = con.prepareStatement(priceUpdQry(false))
                  log.debug(" doSave()=> priceUpdQry:" + priceUpdQry(false))

                  if (artEnt.ufmOrdPrice == 0f) pstmtPRUpd.setObject(1, null) // zb_lief_bestellung.ek_preis_eur
                  else pstmtPRUpd.setFloat(1, artEnt.ufmOrdPrice)
                  pstmtPRUpd.setObject(2, null) // zb_lief_bestellung.ek_preis_eur_letzt
                  /* To set the auditing fields */
                  pstmtPRUpd.setString(3, filter.get.loggedInUserID)
                  pstmtPRUpd.setTimestamp(4, DateUtil.utilDateToSqlTimestamp(new Date()))
                  pstmtPRUpd.setLong(5, tidLief) // zb_lief_bestellung.tid
                  pstmtPRUpd.setInt(6, artEnt.projArtId) // zb_lief_bestellung.projektartikel_xd_id
                  pstmtPRUpd.execute()
                }
                case _ => /*nothing to do */
              } // end of  match 
            }
          } // end of recored check match 

          
        } // end of outer case 
      }
        }// end of ouer match 
      
      }
          if (pstmtHead != null) pstmtHead.clearParameters()
      
          /*insert into child  table zb_bkz_verteilung*/
          pstmtRUSTChild = con.prepareStatement(query4RUSTChildTab)
          pstmtUpdDist = con.prepareStatement(qry4DistUpd)
          pstmtDELtoADD = con.prepareStatement(qry4DELtoADDAtArtLevel)
          log.debug(" query4DistHeaderIns=> " + query4DistHeaderIns)
          log.debug(" ================================== ")
          log.debug(" query4RUSTChildTab=> " + query4RUSTChildTab)
          log.debug(" ================================== ")
          log.debug(" qry4DistUpd=> " + qry4DistUpd)
          addList.foreach(stEle => {
           if(paxdSupList.contains(artEnt.suppNo))
           {
             tidLief=stEle.tid_lief
           }
            var tid = getExistingTID(ordTyp, filter, 0, projVLID, stEle.hier_lfd.toInt, DateUtil.toSqlDate(artEnt.distOrdDay), DateUtil.toSqlDate(artEnt.distDelDay), con, dc=stEle.dc)
            var soNr = 0l
            filter.get.isNewDist match {
              /*get the existing sales order number for the store (store hier_lfd ) and for the same delday*/
              case false => soNr = getExistingSoNr(stEle.hier_lfd, projVLID, stEle.dc.toInt, DateUtil.toSqlDate(artEnt.distDelDay), DateUtil.toSqlDate(artEnt.distOrdDay), ordTyp, con)
              case _ => /*Nothing to do */
            } // end of match 

            tid match {
              case -1 => {
                tid = getTID(con);
                pstmtHead.setLong(1, tid)
                pstmtHead.setObject(2, null)
                pstmtHead.setString(3, ordTyp)
                pstmtHead.setDate(4, DateUtil.toSqlDate(artEnt.distOrdDay))
                pstmtHead.setDate(5, DateUtil.toSqlDate(artEnt.distDelDay))
                pstmtHead.setObject(6, null)
                pstmtHead.setInt(7, stEle.dc.toInt)
                pstmtHead.setString(8, STATUS_INITIAL)
                pstmtHead.setObject(9, null)
                pstmtHead.setObject(10, null)
                pstmtHead.setObject(11, null)
                pstmtHead.setInt(12, projVLID)
                pstmtHead.setInt(13, stEle.hier_lfd)
                pstmtHead.setObject(14, RootApp.vl_HierLfd)
                pstmtHead.setObject(15, FAX_STATUS) 
                pstmtHead.setString(16, filter.get.loggedInUserID)
                pstmtHead.setTimestamp(17, DateUtil.utilDateToSqlTimestamp(new Date()))
                pstmtHead.setString(18, filter.get.loggedInUserID)
                pstmtHead.setTimestamp(19, DateUtil.utilDateToSqlTimestamp(new Date()))
                pstmtHead.setInt(20, filter.get.puarId)
                pstmtHead.addBatch()
                isExcuteHeadIns = true
              }
              case _ => /*nothing */
            } // end of match 

            /*check the distribution record already exists */
            val isStRecExist = isStoreRecExistInDist(tid, tidLief, artEnt.projArtId, con)
            isStRecExist match {
              /* if record exist then update record in zb_bkz_verteilung table */
              case true => {
                (artEnt.isAddedArticle || artEnt.is1StAddArtcile) match {
                  /* if added article is already exists with article status "DEL" ,then update the recored from DEL state to ADD state and also update the qty */
                  case true => {
                    pstmtUpdDist.setString(1, STATUS_ADD) //status
                    pstmtUpdDist.setString(2, STATUS_EPR) //status_export_mdls
                    pstmtUpdDist.setString(3, STATUS_EXP) //status_export_store
                    if (stEle.distQty>0f  ) pstmtUpdDist.setLong(8, soNr) // markt_bestell_nr_1
                    else pstmtUpdDist.setLong(8, 0) // markt_bestell_nr_1

                    /**
                     * In case of  Re-adding the deleted article , user has come with
                     * store level filter criteria then others store has to be set to "ADD" status
                     */
                    /*To set the auditing fields  */
                    pstmtDELtoADD.setString(1, filter.get.loggedInUserID)
                    pstmtDELtoADD.setTimestamp(2, DateUtil.utilDateToSqlTimestamp(new Date()))

                    /*where clauss*/
                    pstmtDELtoADD.setLong(3, tidLief) // tid_lief
                    pstmtDELtoADD.setInt(4, artEnt.projArtId) // projektartikel_xd_id
                    isExcuteDELtoADD = true
                  }
                  case _ => {
                    pstmtUpdDist.setString(1, STATUS_QU_UPD) //status 
                    pstmtUpdDist.setString(2, STATUS_EXP) //status_export_mdls
                    pstmtUpdDist.setString(3, STATUS_EXP) //status_export_store
                    pstmtUpdDist.setLong(8, soNr) // markt_bestell_nr_1
                  }
                } // end of  match 

                /* Updating the order qty  */
                pstmtUpdDist.setFloat(4, stEle.distQty1) // akt_menge_1
                pstmtUpdDist.setFloat(5, stEle.distQty2) // akt_menge_2
                pstmtUpdDist.setFloat(6, stEle.distQty3) // akt_menge_3
                pstmtUpdDist.setFloat(7, stEle.distQty4) // akt_menge_4

                /* To set the auditing fields */
                pstmtUpdDist.setString(9, filter.get.loggedInUserID)
                pstmtUpdDist.setTimestamp(10, DateUtil.utilDateToSqlTimestamp(new Date()))

                /*where clauss*/
                pstmtUpdDist.setLong(11, tid) // tid
                pstmtUpdDist.setLong(12, tidLief) // tid_lief
                pstmtUpdDist.setInt(13, artEnt.projArtId) // projektartikel_xd_id

                pstmtUpdDist.addBatch()
                isExcuteDistUpd = true
              }

              /*  insert distribution into zb_bkz_verteilung table */
              case _ => {
                pstmtRUSTChild.setLong(1, tid)
                pstmtRUSTChild.setLong(2, tidLief)
                pstmtRUSTChild.setInt(3, artEnt.art)
                pstmtRUSTChild.setInt(4, artEnt.variant)
                pstmtRUSTChild.setInt(5, artEnt.gebi)
                pstmtRUSTChild.setInt(6, artEnt.subSysNo)
                pstmtRUSTChild.setFloat(7, stEle.distQty1)
                pstmtRUSTChild.setFloat(8, stEle.distQty2)
                pstmtRUSTChild.setFloat(9, stEle.distQty3)
                pstmtRUSTChild.setFloat(10, stEle.distQty4)

                if (stEle.distQty > 0f) pstmtRUSTChild.setLong(11, soNr) // MARKT_BESTELL_NR_1
                else pstmtRUSTChild.setLong(11, 0) // MARKT_BESTELL_NR_1
                pstmtRUSTChild.setLong(12, 0) // MARKT_BESTELL_NR_2
                pstmtRUSTChild.setLong(13, 0) // MARKT_BESTELL_NR_3
                pstmtRUSTChild.setLong(14, 0) // MARKT_BESTELL_NR_4

                pstmtRUSTChild.setFloat(15, artEnt.suppMoq)
                log.debug("suppMoq:" +artEnt.suppMoq)
                pstmtRUSTChild.setInt(16, if (artEnt.dcOrdFactor) 1 else 0)

                filter.get.isNewDist match {
                  case true => {
                    pstmtRUSTChild.setObject(17, null) // zb_bkz_verteilung.status
                    pstmtRUSTChild.setString(18, STATUS_NEW) // zb_bkz_verteilung.STATUS_EXPORT_STORE
                    pstmtRUSTChild.setString(19, STATUS_NEW) //zb_bkz_verteilung.STATUS_EXPORT_MDLS

                  } // end of case true
                  case _ => {
                    (artEnt.isAddedArticle || artEnt.is1StAddArtcile) match {
                      case true => {
                        /*in case of ADD Article  and RE-Add deleted article */
                        pstmtRUSTChild.setString(17, STATUS_ADD) // zb_bkz_verteilung.status
                        pstmtRUSTChild.setString(18, STATUS_EXP) // zb_bkz_verteilung.STATUS_EXPORT_STORE
                        pstmtRUSTChild.setString(19, STATUS_EPR) //zb_bkz_verteilung.STATUS_EXPORT_MDLS

                      }
                      case _ => {
                        /*i ncase of  EXP */
                        if (ispriceQtyUpd) pstmtRUSTChild.setString(17, STATUS_PR_QU_UPD)
                        else 			   pstmtRUSTChild.setString(17, STATUS_QU_UPD) 
                        pstmtRUSTChild.setString(18, STATUS_EXP) // zb_bkz_verteilung.STATUS_EXPORT_STORE
                        pstmtRUSTChild.setString(19, dcEnty.distOrdStatus) //zb_bkz_verteilung.STATUS_EXPORT_MDLS

                      }
                    } // end of  artEnt.isAddedArticle match  
                  } // end of case _

                } // end of 	 filter.get.isNewDist match 	

                pstmtRUSTChild.setString(20, filter.get.loggedInUserID)
                pstmtRUSTChild.setTimestamp(21, DateUtil.utilDateToSqlTimestamp(new Date()))
                pstmtRUSTChild.setString(22, filter.get.loggedInUserID)
                pstmtRUSTChild.setTimestamp(23, DateUtil.utilDateToSqlTimestamp(new Date()))
                pstmtRUSTChild.setInt(24, artEnt.projArtId)
                pstmtRUSTChild.addBatch()
                isExcuteDistIns = true
              } // end of case 
            } // end of isStRecExist match  
          }) // end of store loop 


          /*executing the batch */
          if (isExcuteHeadIns) pstmtHead.executeBatch()
          if (isExcuteDistIns) pstmtRUSTChild.executeBatch()
          if (isExcuteDistUpd) pstmtUpdDist.executeBatch()

          /*In case of  Re-adding the deletd article ,If  user has come with store level filter criteria then others store has to be set to "ADD" status  */
          if (isExcuteDELtoADD) pstmtDELtoADD.execute()
          log.debug(" OMXDCUDGlue() doSave => article Add/upd  successfully done .. for artNr[ " + artEnt.art + "]")
    })
    } catch {
      case sqlE: SQLException => {
        log.error("OMXDCUDGlue() => doSave ) SQL operation is failed:" ,sqlE)
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("OMXDCUDGlue() =>  doSave() operation is failed:" ,e)
        result = -1
        throw e
      }
    } finally {
      if (pstmtHead != null) pstmtHead.close(); if (pstmtRUSTChild != null) pstmtRUSTChild.close()
      if (pstmtRUSUChild != null) pstmtRUSUChild.close(); if (pstmtUpdDist != null) pstmtUpdDist.close()
      if (pstmtDELtoADD != null) pstmtDELtoADD.close(); if (pstmtPRUpd != null) pstmtPRUpd.close()
	  log.info(s"${RootAppConstants.TRANS_END} doSave OMXD process ended.")
    }
    result
  } // end of doSave 

  
  
   /**
   * This method will insert distribution record into zb_bestellung , zb_lief_bestellun and  zb_bkz_verteilung tables
   */
 
  
  def doSaveForRush(artEnt: OMXDArticleEntity, filter: Option[OMFilterEntity], con: Connection, ispriceQtyUpd: Boolean = false): Int = {
	var result = 0
    var pstmtHead: PreparedStatement = null
    var pstmtRUSTChild: PreparedStatement = null
    var pstmtRUSUChild: PreparedStatement = null
    var pstmtUpdDist: PreparedStatement = null
    var pstmtDELtoADD: PreparedStatement = null
    var pstmtPRUpd: PreparedStatement = null
    log.info(s"${RootAppConstants.TRANS_BEGIN} doSaveForRush OM process started.")
    try {
      
     artEnt.dcEntities.foreach(dcEnty =>{
       
     if(RootApp.considerMRP){
       var artEntity = new ListBuffer[OMXDArticleEntity]()
       artEntity += artEnt
       /* to set MRP, VAT & GST for INDIA*/
             new MRPUtils().setRUSHORDMRPBUBPVATGST4ArtList(artEntity, artEnt.suppNo.toInt, dcEnty.dcno, artEnt.distOrdDay, true, con)
       }
       
      val addList = dcEnty.stEntities.filter(stEnty => ((stEnty.distQty > 0 || stEnty.distUpdStatus.equalsIgnoreCase(STATUS_ADD)) && stEnty.getChangeType == StateChangeType.ADD))
     val projVLID = getProjectVlXdId(artEnt.projId, con)
     val ordTyp: String = if (filter.get.isRushType) RUST_TYP else BBST_TYP
     var tidLief = dcEnty._tid
      var isExcuteHeadIns = false
          var isExcuteDistIns = false
          var isExcuteDistUpd = false
          var isExcuteDELtoADD = false
          var utilGlue: Option[SAUtilGlue] = None
          utilGlue = Some(new SAUtilGlue(con))
          val paxdSupList = utilGlue.get.getPaxdSupplierList()
          paxdSupList.contains(artEnt.suppNo) match {
          case true =>{
                   
               addList.foreach(stEnty => { /*changed*/
      addList.isEmpty match {
        case true => log.debug("")
        case false => {
          tidLief = stEnty.tid_lief  /*For PAXD supplier we assign store tid_lef instead of aritcle tid*/      
          pstmtHead = con.prepareStatement(query4DistHeaderIns)
          /*check the RUSU or BUSU record in the zb_bestellung table ,if not exists then insert the record */
          if (tidLief == -1) {
            val ordTyp: String = if (filter.get.isRushType) RUSU_TYP else BBSU_TYP
            tidLief = getExistingTIDPAXD(ordTyp, filter, artEnt.projId, projVLID,artEnt.suppNo, stEnty.hier_lfd, DateUtil.toSqlDate(artEnt.distOrdDay), DateUtil.toSqlDate(artEnt.distDelDay), con,dcEnty.dcno)
          }
          tidLief match {
            case -1 => {
              tidLief = getTID(con)
              
              val ordNbr = genRUSHOrderNumber(con)
              pstmtHead.setLong(1, tidLief)
              pstmtHead.setLong(2, ordNbr)
              pstmtHead.setString(3, RUSU_TYP)
              pstmtHead.setDate(4, DateUtil.toSqlDate(artEnt.distOrdDay))
              pstmtHead.setDate(5, DateUtil.toSqlDate(artEnt.distDelDay))
              pstmtHead.setInt(6, filter.get.supNo.toInt)
              pstmtHead.setInt(7, dcEnty.dcno)
              pstmtHead.setObject(8, null)
              pstmtHead.setString(9, STATUS_NEW)
              pstmtHead.setString(10, null)
              pstmtHead.setLong(11, artEnt.projId)
              pstmtHead.setObject(12, null)
              pstmtHead.setObject(13, stEnty.hier_lfd) /*changed*/
              pstmtHead.setObject(14, RootApp.vl_HierLfd) /*changed*/
              pstmtHead.setString(15, FAX_STATUS)
              pstmtHead.setString(16, filter.get.loggedInUserID)
              pstmtHead.setTimestamp(17, DateUtil.utilDateToSqlTimestamp(new Date()))
              pstmtHead.setString(18, filter.get.loggedInUserID)
              pstmtHead.setTimestamp(19, DateUtil.utilDateToSqlTimestamp(new Date()))
              pstmtHead.setInt(20, filter.get.puarId)
              pstmtHead.execute()
            }
            
            case _ => /*nothing */
          } // end of match 
              stEnty.tid_lief = tidLief
          /* insert record into child table zb_lief_bestellung for price information */
              isArticleExistInLiefBestellung(tidLief, artEnt.projArtId, con) match {
            /*If record not existing in zb_lief_bestellung table then insert record with price info */
            case -1 => {
              pstmtRUSUChild = con.prepareStatement(query4RUSUChildTab)
              pstmtRUSUChild.setLong(1, tidLief)
              pstmtRUSUChild.setLong(2, artEnt.art)
              pstmtRUSUChild.setLong(3, artEnt.variant)
              pstmtRUSUChild.setLong(4, artEnt.gebi)
              pstmtRUSUChild.setLong(5, artEnt.subSysNo)

              if (artEnt.ufmOrdPrice == 0f) pstmtRUSUChild.setObject(6, null)
              else pstmtRUSUChild.setFloat(6, artEnt.ufmOrdPrice)

              pstmtRUSUChild.setString(7, filter.get.loggedInUserID)
              pstmtRUSUChild.setTimestamp(8, DateUtil.utilDateToSqlTimestamp(new Date()))
              pstmtRUSUChild.setString(9, filter.get.loggedInUserID)
              pstmtRUSUChild.setTimestamp(10, DateUtil.utilDateToSqlTimestamp(new Date()))
              pstmtRUSUChild.setInt(11, artEnt.projArtId)
              pstmtRUSUChild.setFloat(12, artEnt.mrp)
              pstmtRUSUChild.setFloat(13, artEnt.vat)
              pstmtRUSUChild.setInt(14, artEnt.EK_MWST)
              pstmtRUSUChild.setString(15, artEnt.hsn)
              pstmtRUSUChild.setFloat(16, artEnt.cGST)
              pstmtRUSUChild.setFloat(17, artEnt.sGST)
              pstmtRUSUChild.setFloat(18, artEnt.iGST)
              pstmtRUSUChild.setFloat(19, artEnt.cess)
              pstmtRUSUChild.execute()
                      }
            /*If record  existing in zb_lief_bestellung table and Re-added the deleted article  then Update  price info */
            case _ => {
              (artEnt.isAddedArticle || artEnt.is1StAddArtcile) match {
                case true => {
                  pstmtPRUpd = con.prepareStatement(priceUpdQry(false))
                  log.debug(" doSave()=> priceUpdQry:" + priceUpdQry(false))

                  if (artEnt.ufmOrdPrice == 0f) pstmtPRUpd.setObject(1, null) // zb_lief_bestellung.ek_preis_eur
                  else pstmtPRUpd.setFloat(1, artEnt.ufmOrdPrice)
                  pstmtPRUpd.setObject(2, null) // zb_lief_bestellung.ek_preis_eur_letzt
                  /* To set the auditing fields */
                  pstmtPRUpd.setString(3, filter.get.loggedInUserID)
                  pstmtPRUpd.setTimestamp(4, DateUtil.utilDateToSqlTimestamp(new Date()))
                  pstmtPRUpd.setLong(5, tidLief) // zb_lief_bestellung.tid
                  pstmtPRUpd.setInt(6, artEnt.projArtId) // zb_lief_bestellung.projektartikel_xd_id
                  pstmtPRUpd.execute()
                }
                case _ => /*nothing to do */
              } // end of  match 
            }
          } // end of recored check match 
    
         } // end of outer case 
        }
       })
      }
        
      case false =>{
      val addList = dcEnty.stEntities.filter(stEnty => ((stEnty.distQty > 0 || stEnty.distUpdStatus.equalsIgnoreCase(STATUS_ADD)) && stEnty.getChangeType == StateChangeType.ADD))
      addList.isEmpty match {
        case true => log.debug("")
        case false => {
          val ordTyp: String = if (filter.get.isRushType) RUST_TYP else BBST_TYP
          //val ordTyp: String = if (filter.get.isRushType) RUSU_TYP else BBST_TYP
          /*insert into header table zb_bestellung*/
          val projVLID = getProjectVlXdId(artEnt.projId, con)
          // val projektXdId = artEnt.projId
          var isExcuteHeadIns = false
          var isExcuteDistIns = false
          var isExcuteDistUpd = false
          var isExcuteDELtoADD = false

          tidLief = dcEnty._tid
          pstmtHead = con.prepareStatement(query4DistHeaderIns)
          /*check the RUSU record in the zb_bestellung table ,if not exists then insert the record */
          if (tidLief == -1) {
            tidLief = getExistingTID(RUSU_TYP, filter, artEnt.projId, projVLID, 0, DateUtil.toSqlDate(artEnt.distOrdDay), DateUtil.toSqlDate(artEnt.distDelDay), con, 0, dcEnty.dcno)
          }
          tidLief match {
            case -1 => {
              tidLief = getTID(con)
              val ordNbr = genRUSHOrderNumber(con)
              pstmtHead.setLong(1, tidLief)
              pstmtHead.setLong(2, ordNbr)
              pstmtHead.setString(3, RUSU_TYP)
              pstmtHead.setDate(4, DateUtil.toSqlDate(artEnt.distOrdDay))
              pstmtHead.setDate(5, DateUtil.toSqlDate(artEnt.distDelDay))
              pstmtHead.setInt(6, filter.get.supNo.toInt)
              pstmtHead.setInt(7, dcEnty.dcno)
              pstmtHead.setObject(8, null)
              pstmtHead.setString(9, STATUS_NEW)
              pstmtHead.setString(10, null)
              pstmtHead.setLong(11, artEnt.projId)
              pstmtHead.setObject(12, null)
              pstmtHead.setObject(13, null)
              pstmtHead.setObject(14, RootApp.vl_HierLfd)
              pstmtHead.setString(15, FAX_STATUS)
              pstmtHead.setString(16, filter.get.loggedInUserID)
              pstmtHead.setTimestamp(17, DateUtil.utilDateToSqlTimestamp(new Date()))
              pstmtHead.setString(18, filter.get.loggedInUserID)
              pstmtHead.setTimestamp(19, DateUtil.utilDateToSqlTimestamp(new Date()))
              pstmtHead.setInt(20, filter.get.puarId)
              pstmtHead.execute()
            }
            case _ => /*nothing */
          } // end of match 

          /* insert record into child table zb_lief_bestellung for price information */
          isArticleExistInLiefBestellung(tidLief, artEnt.projArtId, con) match {
            /*If record not existing in zb_lief_bestellung table then insert record with price info */
            case -1 => {
              pstmtRUSUChild = con.prepareStatement(query4RUSUChildTab)
              pstmtRUSUChild.setLong(1, tidLief)
              pstmtRUSUChild.setLong(2, artEnt.art)
              pstmtRUSUChild.setLong(3, artEnt.variant)
              pstmtRUSUChild.setLong(4, artEnt.gebi)
              pstmtRUSUChild.setLong(5, artEnt.subSysNo)

              if (artEnt.ufmOrdPrice == 0f) pstmtRUSUChild.setObject(6, null)
              else pstmtRUSUChild.setFloat(6, artEnt.ufmOrdPrice)

              pstmtRUSUChild.setString(7, filter.get.loggedInUserID)
              pstmtRUSUChild.setTimestamp(8, DateUtil.utilDateToSqlTimestamp(new Date()))
              pstmtRUSUChild.setString(9, filter.get.loggedInUserID)
              pstmtRUSUChild.setTimestamp(10, DateUtil.utilDateToSqlTimestamp(new Date()))
              pstmtRUSUChild.setInt(11, artEnt.projArtId)
              pstmtRUSUChild.setFloat(12, artEnt.mrp)
              pstmtRUSUChild.setFloat(13, artEnt.vat)
              pstmtRUSUChild.setInt(14, artEnt.EK_MWST)
              pstmtRUSUChild.setString(15, artEnt.hsn)
              pstmtRUSUChild.setFloat(16, artEnt.cGST)
              pstmtRUSUChild.setFloat(17, artEnt.sGST)
              pstmtRUSUChild.setFloat(18, artEnt.iGST)
              pstmtRUSUChild.setFloat(19, artEnt.cess)
              pstmtRUSUChild.execute()
            }
            /*If record  existing in zb_lief_bestellung table and Re-added the deleted article  then Update  price info */
            case _ => {
              (artEnt.isAddedArticle || artEnt.is1StAddArtcile) match {
                case true => {
                  pstmtPRUpd = con.prepareStatement(priceUpdQry(false))
                  log.debug(" doSave()=> priceUpdQry:" + priceUpdQry(false))

                  if (artEnt.ufmOrdPrice == 0f) pstmtPRUpd.setObject(1, null) // zb_lief_bestellung.ek_preis_eur
                  else pstmtPRUpd.setFloat(1, artEnt.ufmOrdPrice)
                  pstmtPRUpd.setObject(2, null) // zb_lief_bestellung.ek_preis_eur_letzt
                  /* To set the auditing fields */
                  pstmtPRUpd.setString(3, filter.get.loggedInUserID)
                  pstmtPRUpd.setTimestamp(4, DateUtil.utilDateToSqlTimestamp(new Date()))
                  pstmtPRUpd.setLong(5, tidLief) // zb_lief_bestellung.tid
                  pstmtPRUpd.setInt(6, artEnt.projArtId) // zb_lief_bestellung.projektartikel_xd_id
                  pstmtPRUpd.execute()
                }
                case _ => /*nothing to do */
              } // end of  match 
            }
          } // end of recored check match 

          
        } // end of outer case 
      }
        }// end of ouer match 
      
      }
          if (pstmtHead != null) pstmtHead.clearParameters()
      
          /*insert into child  table zb_bkz_verteilung*/
          pstmtRUSTChild = con.prepareStatement(query4RUSTChildTab)
          pstmtUpdDist = con.prepareStatement(qry4DistUpd)
          pstmtDELtoADD = con.prepareStatement(qry4DELtoADDAtArtLevel)
          log.debug(" query4DistHeaderIns=> " + query4DistHeaderIns)
          log.debug(" ================================== ")
          log.debug(" query4RUSTChildTab=> " + query4RUSTChildTab)
          log.debug(" ================================== ")
          log.debug(" qry4DistUpd=> " + qry4DistUpd)
          addList.foreach(stEle => {
           if(paxdSupList.contains(artEnt.suppNo))
           {
             tidLief=stEle.tid_lief
           }
            var tid = getExistingTID(ordTyp, filter, 0, projVLID, stEle.hier_lfd.toInt, DateUtil.toSqlDate(artEnt.distOrdDay), DateUtil.toSqlDate(artEnt.distDelDay), con,0, dcEnty.dcno)
            var soNr = 0l
            filter.get.isNewDist match {
              /*get the existing sales order number for the store (store hier_lfd ) and for the same delday*/
              case false => soNr = getExistingSoNr(stEle.hier_lfd, projVLID, dcEnty.dcno, DateUtil.toSqlDate(artEnt.distDelDay), DateUtil.toSqlDate(artEnt.distOrdDay), ordTyp, con)
              case _ => /*Nothing to do */
            } // end of match 

            tid match {
              case -1 => {
                tid = getTID(con);
                pstmtHead.setLong(1, tid)
                pstmtHead.setObject(2, null)
                pstmtHead.setString(3, ordTyp)
                pstmtHead.setDate(4, DateUtil.toSqlDate(artEnt.distOrdDay))
                pstmtHead.setDate(5, DateUtil.toSqlDate(artEnt.distDelDay))
                pstmtHead.setObject(6, null)
                pstmtHead.setInt(7, dcEnty.dcno)
                pstmtHead.setString(8, STATUS_INITIAL)
                pstmtHead.setObject(9, null)
                pstmtHead.setObject(10, null)
                pstmtHead.setObject(11, null)
                pstmtHead.setInt(12, projVLID)
                pstmtHead.setInt(13, stEle.hier_lfd)
                pstmtHead.setObject(14, RootApp.vl_HierLfd)
                pstmtHead.setObject(15, FAX_STATUS) 
                pstmtHead.setString(16, filter.get.loggedInUserID)
                pstmtHead.setTimestamp(17, DateUtil.utilDateToSqlTimestamp(new Date()))
                pstmtHead.setString(18, filter.get.loggedInUserID)
                pstmtHead.setTimestamp(19, DateUtil.utilDateToSqlTimestamp(new Date()))
                pstmtHead.setInt(20, filter.get.puarId)
                pstmtHead.addBatch()
                isExcuteHeadIns = true
              }
              case _ => /*nothing */
            } // end of match 

            /*check the distribution record already exists */
            val isStRecExist = isStoreRecExistInDist(tid, tidLief, artEnt.projArtId, con)
            isStRecExist match {
              /* if record exist then update record in zb_bkz_verteilung table */
              case true => {
                (artEnt.isAddedArticle || artEnt.is1StAddArtcile) match {
                  /* if added article is already exists with article status "DEL" ,then update the recored from DEL state to ADD state and also update the qty */
                  case true => {
                    pstmtUpdDist.setString(1, STATUS_ADD) //status
                    pstmtUpdDist.setString(2, STATUS_EPR) //status_export_mdls
                    pstmtUpdDist.setString(3, STATUS_EXP) //status_export_store
                    if (stEle.distQty>0f  ) pstmtUpdDist.setLong(8, soNr) // markt_bestell_nr_1
                    else pstmtUpdDist.setLong(8, 0) // markt_bestell_nr_1

                    /**
                     * In case of  Re-adding the deleted article , user has come with
                     * store level filter criteria then others store has to be set to "ADD" status
                     */
                    /*To set the auditing fields  */
                    pstmtDELtoADD.setString(1, filter.get.loggedInUserID)
                    pstmtDELtoADD.setTimestamp(2, DateUtil.utilDateToSqlTimestamp(new Date()))

                    /*where clauss*/
                    pstmtDELtoADD.setLong(3, tidLief) // tid_lief
                    pstmtDELtoADD.setInt(4, artEnt.projArtId) // projektartikel_xd_id
                    isExcuteDELtoADD = true
                  }
                  case _ => {
                    pstmtUpdDist.setString(1, null) //status 
                    pstmtUpdDist.setString(2, STATUS_NEW) //status_export_mdls
                    pstmtUpdDist.setString(3, STATUS_NEW) //status_export_store
                    pstmtUpdDist.setLong(8, soNr) // markt_bestell_nr_1
                  }
                } // end of  match 

                /* Updating the order qty  */
                pstmtUpdDist.setFloat(4, stEle.distQty1) // akt_menge_1
                pstmtUpdDist.setFloat(5, stEle.distQty2) // akt_menge_2
                pstmtUpdDist.setFloat(6, stEle.distQty3) // akt_menge_3
                pstmtUpdDist.setFloat(7, stEle.distQty4) // akt_menge_4

                /* To set the auditing fields */
                pstmtUpdDist.setString(9, filter.get.loggedInUserID)
                pstmtUpdDist.setTimestamp(10, DateUtil.utilDateToSqlTimestamp(new Date()))

                /*where clauss*/
                pstmtUpdDist.setLong(11, tid) // tid
                pstmtUpdDist.setLong(12, tidLief) // tid_lief
                pstmtUpdDist.setInt(13, artEnt.projArtId) // projektartikel_xd_id

                pstmtUpdDist.addBatch()
                isExcuteDistUpd = true
              }

              /*  insert distribution into zb_bkz_verteilung table */
              case _ => {
                pstmtRUSTChild.setLong(1, tid)
                pstmtRUSTChild.setLong(2, tidLief)
                pstmtRUSTChild.setInt(3, artEnt.art)
                pstmtRUSTChild.setInt(4, artEnt.variant)
                pstmtRUSTChild.setInt(5, artEnt.gebi)
                pstmtRUSTChild.setInt(6, artEnt.subSysNo)
                pstmtRUSTChild.setFloat(7, stEle.distQty1)
                pstmtRUSTChild.setFloat(8, stEle.distQty2)
                pstmtRUSTChild.setFloat(9, stEle.distQty3)
                pstmtRUSTChild.setFloat(10, stEle.distQty4)

                if (stEle.distQty > 0f) pstmtRUSTChild.setLong(11, soNr) // MARKT_BESTELL_NR_1
                else pstmtRUSTChild.setLong(11, 0) // MARKT_BESTELL_NR_1
                pstmtRUSTChild.setLong(12, 0) // MARKT_BESTELL_NR_2
                pstmtRUSTChild.setLong(13, 0) // MARKT_BESTELL_NR_3
                pstmtRUSTChild.setLong(14, 0) // MARKT_BESTELL_NR_4

                pstmtRUSTChild.setFloat(15, dcEnty.moq)
                pstmtRUSTChild.setInt(16, if (dcEnty.orderFactor) 1 else 0)

                filter.get.isNewDist match {
                  case true => {
                    pstmtRUSTChild.setObject(17, null) // zb_bkz_verteilung.status
                    pstmtRUSTChild.setString(18, STATUS_NEW) // zb_bkz_verteilung.STATUS_EXPORT_STORE
                    pstmtRUSTChild.setString(19, STATUS_NEW) //zb_bkz_verteilung.STATUS_EXPORT_MDLS

                  } // end of case true
                  case _ => {
                    (artEnt.isAddedArticle || artEnt.is1StAddArtcile) match {
                      case true => {
                        /*in case of ADD Article  and RE-Add deleted article */
                        pstmtRUSTChild.setString(17, STATUS_ADD) // zb_bkz_verteilung.status
                        pstmtRUSTChild.setString(18, STATUS_EXP) // zb_bkz_verteilung.STATUS_EXPORT_STORE
                        pstmtRUSTChild.setString(19, STATUS_EPR) //zb_bkz_verteilung.STATUS_EXPORT_MDLS

                      }
                      case _ => {
                        /*i ncase of  EXP */
                        if (ispriceQtyUpd) pstmtRUSTChild.setString(17, STATUS_PR_QU_UPD)
                        else         pstmtRUSTChild.setString(17, STATUS_QU_UPD) 
                        pstmtRUSTChild.setString(18, STATUS_EXP) // zb_bkz_verteilung.STATUS_EXPORT_STORE
                        pstmtRUSTChild.setString(19, artEnt.distOrdStatus) //zb_bkz_verteilung.STATUS_EXPORT_MDLS

                      }
                    } // end of  artEnt.isAddedArticle match  
                  } // end of case _

                } // end of    filter.get.isNewDist match   

                pstmtRUSTChild.setString(20, filter.get.loggedInUserID)
                pstmtRUSTChild.setTimestamp(21, DateUtil.utilDateToSqlTimestamp(new Date()))
                pstmtRUSTChild.setString(22, filter.get.loggedInUserID)
                pstmtRUSTChild.setTimestamp(23, DateUtil.utilDateToSqlTimestamp(new Date()))
                pstmtRUSTChild.setInt(24, artEnt.projArtId)
                pstmtRUSTChild.addBatch()
                isExcuteDistIns = true
              } // end of case 
            } // end of isStRecExist match  
          }) // end of store loop 


          /*executing the batch */
          if (isExcuteHeadIns) pstmtHead.executeBatch()
          if (isExcuteDistIns) pstmtRUSTChild.executeBatch()
          if (isExcuteDistUpd) pstmtUpdDist.executeBatch()

          /*In case of  Re-adding the deletd article ,If  user has come with store level filter criteria then others store has to be set to "ADD" status  */
          if (isExcuteDELtoADD) pstmtDELtoADD.execute()
          log.debug(" OMXDCUDGlue() doSave => article Add/upd  successfully done .. for artNr[ " + artEnt.art + "]")
           } ) 
    } catch {
      case sqlE: SQLException => {
        log.error("OMXDCUDGlue() => doSave ) SQL operation is failed:" ,sqlE)
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("OMXDCUDGlue() =>  doSave() operation is failed:" ,e)
        result = -1
        throw e
      }
    } finally {
      if (pstmtHead != null) pstmtHead.close(); if (pstmtRUSTChild != null) pstmtRUSTChild.close()
      if (pstmtRUSUChild != null) pstmtRUSUChild.close(); if (pstmtUpdDist != null) pstmtUpdDist.close()
      if (pstmtDELtoADD != null) pstmtDELtoADD.close(); if (pstmtPRUpd != null) pstmtPRUpd.close()
      log.info(s"${RootAppConstants.TRANS_END} doSaveForRush OM process Ended.")
    }
    result
  } // end of doSave 

  /**
   * This method will  update ordQty of an article for the store  . record will be update in  zb_bkz_verteilung table
   */
  def doQtyUpd(artEnt: OMXDArticleEntity, filter: Option[OMFilterEntity], con: Connection): Int = {
    var result = 0
    var pstmt: PreparedStatement = null
    val isExpQtyUpd = true
	log.info(s"${RootAppConstants.TRANS_BEGIN} doQtyUpd OM process started.")
    try {

      val ordTyp: String = if (filter.get.isRushType) RUST_TYP else BBST_TYP
      pstmt = con.prepareStatement(qtyUpdQry)
      /* ufm 117 changes */
      val updList = if(filter.get.isRushNew) artEnt.dcEntities.flatMap(_.stEntities).filter(ele => ele.getChangeType == StateChangeType.UPDATE)
      else artEnt.dcEntities.flatMap(_.stEntities).filter(ele => ele.getChangeType == StateChangeType.UPDATE)
      updList.isEmpty match {
        case true => log.debug("")
        case false => {
          log.debug("doQtyUpd()=>  qtyUpdQry: " + qtyUpdQry)

          updList.foreach(stEle => {
            log.debug(" artEnt.distOrdStatus:" + artEnt.distOrdStatus)
            log.debug(" stEle.salesOrdNo:" + stEle.salesOrdNo)
            if(filter.get.isNewDist) artEnt.distOrdStatus="NEW"
            
            /* Updating status */
            artEnt.distOrdStatus match {
              case STATUS_NEW => {
                pstmt.setString(1, null) //status 
                pstmt.setObject(6, 0) // letzte_ges_menge
                pstmt.setLong(7, 0l) // markt_bestell_nr_1
                pstmt.setString(8, STATUS_NEW)
              }
              case _ => {
                (filter != None && filter.get.isBbxdType) match {
                  /*If BBXD process ... */
                  case true => {
                    var soNr = 0l
                    if (stEle.salesOrdNo == 0l) {
                      val projVLID = getProjectVlXdId(artEnt.projId, con)
                      soNr = getExistingSoNr(stEle.hier_lfd, projVLID, stEle.dc.toInt, DateUtil.toSqlDate(artEnt.distDelDay), DateUtil.toSqlDate(artEnt.distOrdDay), ordTyp, con)
                    } else {
                      soNr = stEle.salesOrdNo
                    }

                    if (artEnt.isAddedArticle) {
                      pstmt.setLong(7, soNr) // markt_bestell_nr_1
                      pstmt.setString(8, artEnt.distOrdStatus) //status_export_mdls
                      
                      pstmt.setObject(6, 0) // letzte_ges_menge
                      pstmt.setString(1, STATUS_ADD) // status

                    } else {
                      
                      pstmt.setLong(7, soNr) // markt_bestell_nr_1
                      pstmt.setString(8, STATUS_EXP)
                      /**
                       * if store is in "NEW" status then letzte_ges_menge should be null else old values need to be set
                       * And also set the status filed to "UPD"
                       */
                      if (stEle.distUpdStatus.equalsIgnoreCase(STATUS_NEW) || stEle.distUpdStatus.equalsIgnoreCase(STATUS_UPD)) {
                        pstmt.setObject(6, 0) // letzte_ges_menge
                        if (artEnt.isQtyChanged()) pstmt.setString(1, STATUS_UPD) // status
                      } else {
                        pstmt.setFloat(6, stEle.orgDistQty) // letzte_ges_menge
                        if (artEnt.isQtyChanged()) pstmt.setString(1, STATUS_QU_UPD) // status 
                      }
                    }

                  } // BBXD process check 

                  /*If RUSH process ... */
                  case _ => {
                    pstmt.setLong(7, stEle.salesOrdNo) // markt_bestell_nr_1
                    pstmt.setString(8, stEle.distOrdStatus) //status_export_mdls
                    
                    if (artEnt.isAddedArticle)  pstmt.setObject(6, 0) // letzte_ges_menge
                    else 						pstmt.setFloat(6, stEle.orgDistQty) // letzte_ges_menge 

                    if (artEnt.isAddedArticle) pstmt.setString(1, STATUS_ADD) // status
                    else if (artEnt.isQtyChanged()) pstmt.setString(1, STATUS_QU_UPD) // status

                  }
                }

              }
            }
            /* Updating the order qty and price */
            pstmt.setFloat(2, stEle.distQty1) // akt_menge_1
            pstmt.setFloat(3, stEle.distQty2) // akt_menge_2
            pstmt.setFloat(4, stEle.distQty3) // akt_menge_3
            pstmt.setFloat(5, stEle.distQty4) // akt_menge_4

            /* To set the auditing fields */
            pstmt.setString(9, filter.get.loggedInUserID)
            pstmt.setTimestamp(10, DateUtil.utilDateToSqlTimestamp(new Date()))

            /*where clauss*/
            pstmt.setLong(11, stEle.tid) // tid
            pstmt.setLong(12, stEle.tid_lief) // tid_lief
            pstmt.setInt(13, artEnt.projArtId) // projektartikel_xd_id

            /*
            stEle.salesOrdNo match {
              case x if (x > 0l) => pstmt.setLong(15, stEle.salesOrdNo)
              case _ => pstmt.setLong(15, 0l)
            } */

            pstmt.addBatch()

          }) // end of store  loop
          pstmt.executeBatch()
          log.debug(" OMXDCUDGlue() => doQtyUpd() article update  successfully done .. for artNr[ " + artEnt.art + "]")

        } // end of case false
      } // end of match      

      /*call save method to insert save request if any */
      if(filter.get.isRushNew) doSaveForRush(artEnt, filter, con)
      else doSave(artEnt, filter, con)

    } catch {
      case sqlE: SQLException => {
        log.error("OMXDCUDGlue() =>  doQtyUpd() SQL operation is failed:" ,sqlE)
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("OMXDCUDGlue() =>  doQtyUpd() operation is failed:" ,e)
        result = -1
        throw e
      }
    } finally {
      /* do finally operations */
      if (pstmt != null) pstmt.close()
	  log.info(s"${RootAppConstants.TRANS_END} doQtyUpd OM process ended.")	
    } //end of try
    result
  } // end of  doQtyUpd  

  /**
   * This method will  update order del day.
   *
   * In case of delivery day change of BBSU order , then distribution need to be done newly without touching the existing distribution for the same BBSU order.
   * the old distribution will be send to MDLS
   */

  def doDelDayUpd(artLb: ListBuffer[OMXDArticleEntity], filter: Option[OMFilterEntity], con: Connection): Int = {
    var result = 0
    var pstmtXDUpd: PreparedStatement = null
    var pstmtXDToRUSHUpd: PreparedStatement = null
    var pstmtDistHead: PreparedStatement = null
    var pstmtUpdDist: PreparedStatement = null
    var isExcHeadIns = false
    var isExcChildIns = false
    log.info(s"${RootAppConstants.TRANS_BEGIN} doDelDayUpd OM process started.")
    try {
      val ordTyp: String = if (filter.get.isRushType) RUST_TYP else BBST_TYP

      /*RUSU PO order delivery day update and also bestell_status update */
      pstmtXDUpd = con.prepareStatement(qry4HeadDelDayUpd)
      log.debug("doDelDayUpd()=>  qry4HeadDelDayUpd: " + qry4HeadDelDayUpd)

      /*RUSU PO order delivery day update and also bestell_status update */
      pstmtXDToRUSHUpd = con.prepareStatement(qry4HeadDelDayUpdConvertToRUSH)
      log.debug("doDelDayUpd()=>  qry4HeadDelDayUpdConvertToRUSH: " + qry4HeadDelDayUpdConvertToRUSH)

      /*insert into header table zb_bestellung*/
      pstmtDistHead = con.prepareStatement(query4DistHeaderIns)
      log.debug("doDelDayUpd()=>  query4DistHeaderInt: " + query4DistHeaderIns)
      
      /**update into zb_bkz_verteilung*/
            pstmtUpdDist = con.prepareStatement(qry4BBXDDistDelDayUpd)
            log.debug("doDelDayUpd()=>  qry4RUSH/BBXDDistDelDayUpd: " + qry4BBXDDistDelDayUpd)
      
      val liArt = artLb.filter(ele => ele.isDelDayChanged)
    // val liOrds = liArt.groupBy(ele => ele.tid)
      val liOrds=liArt.groupBy(ele => ele.dcEntities.groupBy { x => x._tid })
      liOrds.foreach(ordEle => {
        var storeDistLst = HashMap[Int, Long]()
        var orderType = ordTyp
        (filter.get.isBbxdType && ordEle._2.head.isConvertedToRSUH) match {
          case false => {
        pstmtXDUpd.setString(1, RootAppConstants.STATUS_DAT_UPD) //bestell_status 
        pstmtXDUpd.setDate(2, DateUtil.toSqlDate(ordEle._2.head.distDelDay)) // liefer_dat
        pstmtXDUpd.setDate(3, DateUtil.toSqlDate(ordEle._2.head.oldStocDelDay)) // liefer_dat_letzt
        /* To set the auditing fields */
        pstmtXDUpd.setString(4, filter.get.loggedInUserID)
        pstmtXDUpd.setTimestamp(5, DateUtil.utilDateToSqlTimestamp(new Date()))
        pstmtXDUpd.setLong(6, ordEle._1.head._1) // tid
        pstmtXDUpd.addBatch()

          }
          case true => {

            log.info("The BBXD order is Converted to RUSH as Delivery date update confilict exist this order.")
            pstmtXDToRUSHUpd.setString(1, RootAppConstants.STATUS_DAT_UPD) //bestell_status 
            pstmtXDToRUSHUpd.setDate(2, DateUtil.toSqlDate(ordEle._2.head.distDelDay)) // liefer_dat
            pstmtXDToRUSHUpd.setDate(3, DateUtil.toSqlDate(ordEle._2.head.oldStocDelDay)) // liefer_dat_letzt
            pstmtXDToRUSHUpd.setString(4, RootAppConstants.RUSU_TYP) //bestell_status 
            /* To set the auditing fields */
            pstmtXDToRUSHUpd.setString(5, filter.get.loggedInUserID)
            pstmtXDToRUSHUpd.setTimestamp(6, DateUtil.utilDateToSqlTimestamp(new Date()))
            pstmtXDToRUSHUpd.setLong(7, ordEle._1.head._1) // tid
            pstmtXDToRUSHUpd.addBatch()
            
            /** to Convert BBxd order to RUSH*/
            orderType = RUST_TYP

          }

        }

        ordEle._2.foreach(artEle => {
          val projVLID = getProjectVlXdId(ordEle._2.head.projId, con)

          artEle.stores.foreach(stEle => {

            stEle.tid != -1l match {
              case true => {
                var tid = getExistingTID(orderType, filter, 0, projVLID, stEle.hier_lfd.toInt, DateUtil.toSqlDate(ordEle._2.head.distOrdDay), DateUtil.toSqlDate(ordEle._2.head.distDelDay), con)
                if (!storeDistLst.contains(stEle.hier_lfd)) {
                  tid match {
                    case -1 => {
                      tid = getTID(con)
                      pstmtDistHead.setLong(1, tid)
                      pstmtDistHead.setObject(2, null)
                      pstmtDistHead.setString(3, orderType)
                      pstmtDistHead.setDate(4, DateUtil.toSqlDate(ordEle._2.head.distOrdDay))
                      pstmtDistHead.setDate(5, DateUtil.toSqlDate(ordEle._2.head.distDelDay))
                      pstmtDistHead.setObject(6, null)
                      pstmtDistHead.setInt(7, stEle.dc.toInt)
                      pstmtDistHead.setString(8, null)//status
                      pstmtDistHead.setObject(9, null)//bestell_status
                      pstmtDistHead.setObject(10, null)//bestell_dat
                      pstmtDistHead.setLong(11, ordEle._2.head.projId)
                      pstmtDistHead.setInt(12, projVLID)
                      pstmtDistHead.setInt(13, stEle.hier_lfd)
                      pstmtDistHead.setObject(14, RootApp.vl_HierLfd)
                      pstmtDistHead.setString(15, FAX_STATUS)
                      pstmtDistHead.setString(16, filter.get.loggedInUserID)
                      pstmtDistHead.setTimestamp(17, DateUtil.utilDateToSqlTimestamp(new Date()))
                      pstmtDistHead.setString(18, filter.get.loggedInUserID)
                      pstmtDistHead.setTimestamp(19, DateUtil.utilDateToSqlTimestamp(new Date()))
                      pstmtDistHead.setInt(20, filter.get.puarId)
                      pstmtDistHead.addBatch()
                      storeDistLst.put(stEle.hier_lfd, tid)
                      isExcHeadIns = true
                    }
                    case _ => /*nothing */
                  } // end of tid match
                }

                /* update the distribution TID in zb_bkz_verteilung for each store
 				distribution record */
                if (tid == -1) tid = storeDistLst.getOrElse(stEle.hier_lfd, -1)
                tid != -1 match {
                  case true => {
                    pstmtUpdDist.setLong(1, tid)
                    pstmtUpdDist.setString(2, filter.get.loggedInUserID)
                    pstmtUpdDist.setTimestamp(3, DateUtil.utilDateToSqlTimestamp(new Date()))
                        pstmtUpdDist.setObject(4, null) // existing markt_bestell_nr_1 value null                        
                        pstmtUpdDist.setLong(5, stEle.tid) // existing TID
                        pstmtUpdDist.setLong(6, stEle.tid_lief) // existing order reference 
                        pstmtUpdDist.setLong(7, artEle.projArtId) // project article ID 

                    pstmtUpdDist.addBatch()
                    isExcChildIns = true
                  }
                  case false => /* do nothing */
                }
              }
              case false => /* do nothing */
            }
          }) // end of store loop
        }) // end of article loop

        if (isExcHeadIns) pstmtDistHead.executeBatch()
        if (isExcChildIns) pstmtUpdDist.executeBatch()
        pstmtXDUpd.executeBatch()
        pstmtXDToRUSHUpd.executeBatch()

      }
    //   }
    )
    } catch {
      case sqlE: SQLException => {
        log.error("OMXDCUDGlue() =>  doDelDayUpd() SQL operation is failed:" ,sqlE)
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("OMXDCUDGlue() =>  doDelDayUpd() operation is failed:" ,e)
        result = -1
        throw e
      }
    } finally {
      /* do finally operations */
      if (pstmtXDUpd != null) pstmtXDUpd.close()
      if (pstmtDistHead != null) pstmtDistHead.close()
      if (pstmtUpdDist != null) pstmtUpdDist.close()
      log.info(s"${RootAppConstants.TRANS_END} doDelDayUpd OM process ended.")
	  } //end of try
    result
  } // end of  doDelDayUpd  

  /**
   * This method will  update ordQty of an article for the store  . record will be update in  zb_bkz_verteilung table
   */
  def doPriceQtyUpd(artEnt: OMXDArticleEntity, filter: Option[OMFilterEntity], con: Connection): Int = {
    var result = 0
    var pstmt: PreparedStatement = null
    val isExpQtyUpd = true
	log.info(s"${RootAppConstants.TRANS_BEGIN} doPriceQtyUpd OM process started.")
    try {

      val ordTyp: String = if (filter.get.isRushType) RUST_TYP else BBST_TYP
      pstmt = con.prepareStatement(priceQtyUpdQry)
      /* ufm 117 changes */
       val updList = if(filter.get.isRushNew) artEnt.dcEntities.flatMap(_.stEntities).filter(ele => ele.getChangeType == StateChangeType.UPDATE)
      else artEnt.dcEntities.flatMap(_.stEntities).filter(ele => ele.getChangeType == StateChangeType.UPDATE)
     
      updList.isEmpty match {
        case true => log.debug("")
        case false => {
          log.debug("doPriceQtyUpd()=>  priceQtyUpdQry: " + priceQtyUpdQry)

          updList.foreach(stEle => {
            log.debug(" artEnt.distOrdStatus:" + artEnt.distOrdStatus)
            log.debug(" stEle.salesOrdNo:" + stEle.salesOrdNo)
            if(filter.get.isRushNew)artEnt.distOrdStatus="NEW"
            /* Updating status */
            artEnt.distOrdStatus match {
              case STATUS_NEW => {
                pstmt.setString(1, null) //status 
                pstmt.setObject(6, 0) // letzte_ges_menge
                pstmt.setLong(7, 0l) // markt_bestell_nr_1
                pstmt.setString(8, STATUS_NEW)
              }
              case _ => {
                (filter != None && filter.get.isBbxdType) match {
                  /*If BBXD process ... */
                  case true => {
                    var soNr = 0l
                    if (stEle.salesOrdNo == 0l) {
                      val projVLID = getProjectVlXdId(artEnt.projId, con)
                      soNr = getExistingSoNr(stEle.hier_lfd, projVLID, stEle.dc.toInt, DateUtil.toSqlDate(artEnt.distDelDay), DateUtil.toSqlDate(artEnt.distOrdDay), ordTyp, con)
                    } else {
                      soNr = stEle.salesOrdNo
                    }

                    if (artEnt.isAddedArticle) {
                      pstmt.setLong(7, soNr) // markt_bestell_nr_1
                      pstmt.setString(8, artEnt.distOrdStatus) //status_export_mdls

                      pstmt.setObject(6, 0) // letzte_ges_menge
                      pstmt.setString(1, STATUS_ADD) // status

                    } else {

                      pstmt.setLong(7, soNr) // markt_bestell_nr_1
                      pstmt.setString(8, STATUS_EXP)
                      /**
                       * if store is in "NEW" status then letzte_ges_menge should be null else old values need to be set
                       * And also set the status filed to "UPD"
                       */
                      if (stEle.distUpdStatus.equalsIgnoreCase(STATUS_NEW) || stEle.distUpdStatus.equalsIgnoreCase(STATUS_UPD)) {
                        pstmt.setObject(6, 0) // letzte_ges_menge
                        if (artEnt.isQtyChanged()) pstmt.setString(1, STATUS_UPD) // status
                      } else {
                        pstmt.setFloat(6, stEle.orgDistQty) // letzte_ges_menge
                        if (artEnt.isQtyChanged()) pstmt.setString(1, STATUS_PR_QU_UPD) // status 
                      }
                    }

                  } // BBXD process check 

                  /*If RUSH process ... */
                  case _ => {
                    pstmt.setLong(7, stEle.salesOrdNo) // markt_bestell_nr_1
                    pstmt.setString(8, stEle.distOrdStatus) //status_export_mdls

                    if (artEnt.isAddedArticle) pstmt.setInt(6, 0) // letzte_ges_menge
                    else pstmt.setFloat(6, stEle.orgDistQty) // letzte_ges_menge 

                    if (artEnt.isAddedArticle) pstmt.setString(1, STATUS_ADD) // status
                    else if (artEnt.isQtyChanged()) pstmt.setString(1, STATUS_PR_QU_UPD) // status

                  }
                }

              }
            }
            /* Updating the order qty and price */
            pstmt.setFloat(2, stEle.distQty1) // akt_menge_1
            pstmt.setFloat(3, stEle.distQty2) // akt_menge_2
            pstmt.setFloat(4, stEle.distQty3) // akt_menge_3
            pstmt.setFloat(5, stEle.distQty4) // akt_menge_4

            /* To set the auditing fields */
            pstmt.setString(9, filter.get.loggedInUserID)
            pstmt.setTimestamp(10, DateUtil.utilDateToSqlTimestamp(new Date()))

            /*where clauss*/
            pstmt.setLong(11, stEle.tid) // tid
            pstmt.setLong(12, stEle.tid_lief) // tid_lief
            pstmt.setInt(13, artEnt.projArtId) // projektartikel_xd_id
           
            /*
            stEle.salesOrdNo match {
              case x if (x > 0l) => pstmt.setLong(15, stEle.salesOrdNo)
              case _ => pstmt.setLong(15, 0l)
            } */

            pstmt.addBatch()

          }) // end of store  loop
          pstmt.executeBatch()
          log.debug(" OMXDCUDGlue() => doPriceQtyUpd() article update  successfully done .. for artNr[ " + artEnt.art + "]")

        } // end of case false
      } // end of match      

      /*price update */
      // if(filter.get.isRushNew){
      artEnt.dcEntities.foreach(dcEnty => {
        doPriceUpd(artEnt, dcEnty, filter, con, true, dcEnty._tid)
      })
     // }
     // else doPriceUpd(artEnt, filter, con, true)
      /*call save method to insert save request if any */
      if(filter.get.isRushNew) doSaveForRush(artEnt, filter, con)
      else doSave(artEnt, filter, con)

    } catch {
      case sqlE: SQLException => {
        log.error("OMXDCUDGlue() =>  doPriceQtyUpd() SQL operation is failed:" ,sqlE)
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("OMXDCUDGlue() =>  doPriceQtyUpd() operation is failed:" ,e)
        result = -1
        throw e
      }
    } finally {
      /* do finally operations */
      if (pstmt != null) pstmt.close()
		log.info(s"${RootAppConstants.TRANS_END} doPriceQtyUpd OM process ended.")
    } //end of try
    result
  } // end of  doPriceQtyUpd  

  /**
   * This method will  update price  of an article e in  zb_lief_bestellung table
   */
  def doPriceUpd(artEnt: OMXDArticleEntity, dcEnty: OMXDDCEntity, filter: Option[OMFilterEntity], con: Connection, ispriceQtyUpd: Boolean = false ,tid:Long =0): Int = {
    var result = 0
    var pstmt: PreparedStatement = null
    var pstmtStatus: PreparedStatement = null
    var isUpd=true
    log.info(s"${RootAppConstants.TRANS_BEGIN} doPriceUpd OM process started.")
    try {
      if(dcEnty.getUpdStatus==null || dcEnty.getUpdStatus=="EXP" || dcEnty.stEntities.filter(_.distFlagWWS==2).size>0 ) isUpd=false
        
      pstmt = con.prepareStatement(priceUpdQry(isUpd))

      log.debug(" doPriceUpd()=> priceUpdQry:" + priceUpdQry(isUpd))

      artEnt.distOrdStatus match {
        case STATUS_NEW => {
          if (artEnt.ufmOrdPrice == 0f) pstmt.setObject(1, null) // zb_lief_bestellung.ek_preis_eur
          else pstmt.setFloat(1, artEnt.ufmOrdPrice) // zb_lief_bestellung.ek_preis_eur

          pstmt.setObject(2, null) // zb_lief_bestellung.ek_preis_eur_letzt

        }  
        case _ => {
          (artEnt.isAddedArticle || artEnt.is1StAddArtcile) match {
            case true => {
              if (artEnt.ufmOrdPrice == 0f) pstmt.setObject(1, null) // zb_lief_bestellung.ek_preis_eur
              else pstmt.setFloat(1, artEnt.ufmOrdPrice) // zb_lief_bestellung.ek_preis_eur

              pstmt.setObject(2, null) // zb_lief_bestellung.ek_preis_eur_letzt

            }
            case _ => {
              if (artEnt.ufmOrdPrice == 0f) pstmt.setFloat(1, artEnt.mmsBubp) // zb_lief_bestellung.ek_preis_eur
              else pstmt.setFloat(1, artEnt.ufmOrdPrice) // zb_lief_bestellung.ek_preis_eur
              if(dcEnty.getUpdStatus==null || dcEnty.getUpdStatus=="EXP" || dcEnty.stEntities.filter(_.distFlagWWS==2).size>0){
              if (artEnt.dbUfmOrdPrice == 0f) pstmt.setFloat(2, artEnt.mmsBubp) // zb_lief_bestellung.ek_preis_eur_letzt
              else pstmt.setFloat(2, artEnt.dbUfmOrdPrice) // zb_lief_bestellung.ek_preis_eur_letzt
              }else{
                 pstmt.setObject(2, null)  // zb_lief_bestellung.ek_preis for dummy update
              }
            }
          } // end of inner match
        }
      } // end of outer match

      /* To set the auditing fields */
      pstmt.setString(3, filter.get.loggedInUserID)
      pstmt.setTimestamp(4, DateUtil.utilDateToSqlTimestamp(new Date()))
      //if(filter.get.isRushNew) 
        pstmt.setLong(5, tid)
     // else pstmt.setLong(5, artEnt.tid) // zb_lief_bestellung.tid
      pstmt.setInt(6, artEnt.projArtId) // zb_lief_bestellung.projektartikel_xd_id
      pstmt.execute()

      /*status update in zb_bkz_verteilung.status column to PR_UPD in case of update mode */
      filter.get.isNewDist match {
        /*in case of update mode and but  not an added article */
        case false => {
          (artEnt.isAddedArticle || artEnt.is1StAddArtcile) match {
            case false => {
              ispriceQtyUpd match {
                case false => {
                  pstmtStatus = con.prepareStatement(priceUpdQry4StatusChange)
                  log.debug(" doPriceUpd()=> priceUpdQry4StatusChange:" + priceUpdQry4StatusChange)
                  pstmtStatus.setString(1, STATUS_PR_UPD)
                  pstmtStatus.setString(2, filter.get.loggedInUserID)
                  pstmtStatus.setTimestamp(3, DateUtil.utilDateToSqlTimestamp(new Date()))
                 // if(filter.get.isRushNew ) 
                    pstmtStatus.setLong(4, tid)
                 // else pstmtStatus.setLong(4, artEnt.tid) // zb_bkz_verteilung.tid_lief
                  pstmtStatus.setInt(5, artEnt.projArtId) // zb_bkz_verteilung.projektartikel_xd_id
                  pstmtStatus.execute()
                }
                /* case PR_QU_UPD */
                case true => {

                  pstmtStatus = con.prepareStatement(prqQuUpdQry4StatusChange)
                  log.debug(" PR_QU_UPD : doPriceUpd()=> prqQuUpdQry4StatusChange:" + prqQuUpdQry4StatusChange)
                  //pstmtStatus.setString(1, STATUS_PR_UPD)
                  pstmtStatus.setString(1, filter.get.loggedInUserID)
                  pstmtStatus.setTimestamp(2, DateUtil.utilDateToSqlTimestamp(new Date()))
                 // if(filter.get.isRushNew ) 
                     pstmtStatus.setLong(3, tid)
                 // else pstmtStatus.setLong(3, artEnt.tid) // zb_bkz_verteilung.tid_lief
                  pstmtStatus.setInt(4, artEnt.projArtId) // zb_bkz_verteilung.projektartikel_xd_id
                  pstmtStatus.execute()

                }

              } //end of match 
            }
            case _ => /*nothing*/

          } //end of match 
        }
        case _ => /*nothing to update status in case of RUSH NEW distribution */
      }
      log.debug(" OMXDCUDGlue() =>   doPriceUpd() article add/update  successfully done .. for artNr[ " + artEnt.art + "]")
    } catch {
      case sqlE: SQLException => {
        log.error("OMXDCUDGlue() =>   doPriceUpd() SQL operation is failed:" ,sqlE)
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("OMXDCUDGlue() =>  doPriceUpd() operation is failed:" ,e)
        result = -1
        throw e
      }
    } finally {
      /* do finally operations */
      if (pstmt != null) pstmt.close()
      if (pstmtStatus != null) pstmtStatus.close()
      log.info(s"${RootAppConstants.TRANS_END} doPriceUpd OM process ended.")
    } //end of try
    result
  } // end of  doPriceUpd  

  /**
   * This method will  delete  an article from the all sales orders
   * record will be update in  zb_bkz_verteilung table.
   */
  def doDelete(artEnt: OMXDArticleEntity, filter: Option[OMFilterEntity], con: Connection , tid:Long=0): Int = {
    var result = 0
    var pstmt: PreparedStatement = null
    try {
      /*
      val delLi = artEnt.stores.filter(_.tid > 0l)
      delLi.isEmpty match {
        case true => log.debug("")
        case false => {
          pstmt = con.prepareStatement(qry4DelDistArt)
          log.debug(" OMXDCUDGlue() => doDelete()  qry4DelDistArt: " + qry4DelDistArt)
          /*preparing the tid for joining in the main query */
          delLi.foreach(stEle => {
            /* in "exp" mode deleted qty need to be maintaned in letzte_ges_menge column   */
           ///pstmt.setFloat(1, stEle.orgDistQty) // letzte_ges_menge
            /* To set the auditing fields */
            pstmt.setString(1, filter.get.loggedInUserID)
            pstmt.setTimestamp(2, DateUtil.utilDateToSqlTimestamp(new Date()))
            /*where clauss*/
            pstmt.setLong(3, artEnt.tid) //  which is tid_lief in zb_bkz_verteilung 
            pstmt.setInt(4, artEnt.projArtId) // projektartikel_xd_id
            pstmt.addBatch()

          }) // end of stEle loop
          /*executing article delete ie updating qty fields to zero*/
          pstmt.executeBatch()
          log.debug(" OMXDCUDGlue() => doDelete() article delete ( UPDATE )  successfully done .. for artNr[ " + artEnt.art + "]")

        } // end of case false
      } // end of match  
      
      */
      if (filter.get.isRushNew) {
        pstmt = con.prepareStatement(qry4DelDistArt)
        log.debug(" OMXDCUDGlue() => doDelete()  qry4DelDistArt: " + qry4DelDistArt)

        pstmt.setString(1, filter.get.loggedInUserID)
        pstmt.setTimestamp(2, DateUtil.utilDateToSqlTimestamp(new Date()))
        /*where clauss*/
        pstmt.setLong(3, tid)
        pstmt.setInt(4, artEnt.projArtId) // projektartikel_xd_id
        pstmt.execute()
      } else {
        artEnt.dcEntities.foreach(dcEnty => {
          pstmt = con.prepareStatement(qry4DelDistArt)
          log.debug(" OMXDCUDGlue() => doDelete()  qry4DelDistArt: " + qry4DelDistArt)

          pstmt.setString(1, filter.get.loggedInUserID)
          pstmt.setTimestamp(2, DateUtil.utilDateToSqlTimestamp(new Date()))
          /*where clauss*/
          pstmt.setLong(3, dcEnty._tid) //  which is tid_lief in zb_bkz_verteilung 
          pstmt.setInt(4, artEnt.projArtId) // projektartikel_xd_id
          pstmt.execute()
        })
      }
      

    } catch {
      case sqlE: SQLException => {
        log.error("OMXDCUDGlue() =>  doDelete() SQL operation is failed:" ,sqlE)
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("OMXDCUDGlue() =>  doDelete() operation is failed:" ,e)
        result = -1
        throw e
      }
    } finally {
      /* do finally operations */
      if (pstmt != null) pstmt.close()

    } //end of try
    result
  } // end of  doDelete  

  /*delete order if all the article are deleed under that order */
  def doDelOrd(artEnt: OMXDArticleEntity, filter: Option[OMFilterEntity], con: Connection, tid: Long = 0): Int = {
    var result = 0
    var pstmt: PreparedStatement = null
    try {
      artEnt.dcEntities.foreach(eleDc => {
        val isOrdDel = canOrdDel(eleDc._tid, con)
        isOrdDel match {
          case true => {
            if (filter.get.isRushNew) {
              pstmt = con.prepareStatement(qry4OrdDel)
              pstmt.setString(1, filter.get.loggedInUserID)
              pstmt.setTimestamp(2, DateUtil.utilDateToSqlTimestamp(new Date()))
              pstmt.setLong(3, tid)
              pstmt.execute()
            } else {
              isPositionsExist(eleDc._tid, con) match {
                case true => //
                case false =>
                  pstmt = con.prepareStatement(qry4OrdDel)
                  /* To set the auditing fields */
                  pstmt.setString(1, filter.get.loggedInUserID)
                  pstmt.setTimestamp(2, DateUtil.utilDateToSqlTimestamp(new Date()))
                  pstmt.setLong(3, eleDc._tid) //  which is tid in zb_verteilung 
                  pstmt.execute()
              }

            }

          }
          case _ => /*nothing to do*/
        } // end of match 
      })
    } catch {
      case sqlE: SQLException => {
        log.error("OMXDCUDGlue() =>  doDelOrd() SQL operation is failed:", sqlE)
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("OMXDCUDGlue() =>  doDelOrd() operation is failed:", e)
        result = -1
        throw e
      }
    } finally {
      /* do finally operations */
      if (pstmt != null) pstmt.close()

    } //end of try
    result
  } // end of  doDelOrd  

  /* To check article is exist in zb_lief_bestellung. returns true if exist otherwise false */
  def canOrdDel(tid_lief: Long, con: Connection): Boolean = {
    var result = false
    var pstmt: PreparedStatement = null
    try {
      log.debug(" qry4CheckOrdDel :=> " + qry4CheckOrdDel)
      pstmt = con.prepareStatement(qry4CheckOrdDel)
      pstmt.setLong(1, tid_lief)
      var rs = pstmt.executeQuery()
      while (rs.next()) {
        result = if (rs.getInt("cnt") == 0) true else false
      }
      if (rs != null) rs.close()
    } catch {
      case sqlE: SQLException => {
        log.error(" OMXDCUDGlue() => canOrdDel ()  Getting  tid  failed  :" ,sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("OMXDCUDGlue() =>  canOrdDel ()  Getting  tid failed :" ,e)
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close()
    }
    result
  } // end of canOrdDel  

  def isPositionsExist(tid_lief: Long, con: Connection): Boolean = {

    var result = false
    var pstmt: PreparedStatement = null
    try {
      log.debug(" qryForPositionsCheck :=> " + qryForPositionsCheck)
      pstmt = con.prepareStatement(qryForPositionsCheck)
      pstmt.setString(1, STATUS_EXP)
      pstmt.setLong(2, tid_lief)
      var rs = pstmt.executeQuery()
      while (rs.next()) {
        result = if (rs.getInt("cnt") == 0) false else true
      }
      if (rs != null) rs.close()
    } catch {
      case sqlE: SQLException => {
        log.error(" isPositionsExist() => Getting  tid  failed  :", sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("isPositionsExist =>    Getting  tid failed :", e)
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close()
    }
    result

  }

  /*Generate sequence ID  for the table zb_bestellung table from the sequence  TID_SEQ  */
  def getTID(con: Connection): Long = {
    var seq: Long = -1;
    var pstmt: PreparedStatement = null
    try {
      pstmt = con.prepareStatement(query4TID)
      log.debug(" query4TID =>" + query4TID)
      if (con != null) {
        var rs = pstmt.executeQuery()
        if (rs.next()) seq = rs.getLong("tid")
        if (rs != null) rs.close()
      }
    } catch {
      case sqlE: SQLException => {
        log.error(" OMXDCUDGlue() => getTID() is failed:" ,sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("OMXDCUDGlue() => getTID() is failed:" ,e)
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close()
    } //end of try
    seq
  } //end of getTID 

  /* To get the sales line id by giving project ID */
  def getProjectVlXdId(projXdId: Long, con: Connection): Int = {
    var result: Int = -1
    var pstmt: PreparedStatement = null
    try {
      pstmt = con.prepareStatement(sqlToFetchProjVlXdId)
      log.debug(" sqlToFetchProjVlXdId=> " + sqlToFetchProjVlXdId)
      pstmt.setLong(1, projXdId)
      val rs = pstmt.executeQuery()
      while (rs.next()) {
        result = rs.getInt("PROJEKT_VL_XD_ID")
      } //end of while			
      if (rs != null) rs.close()
    } catch {
      case sqlE: SQLException => {
        log.error(" OMXDCUDGlue() => getProjectVlXdId () Getting the project vl xd id failed for ga given proj xd id:" ,sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error(" OMXDCUDGlue() => getProjectVlXdId () Getting the project vl xd id failed for ga given proj xd id:" ,e)
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close()
    } //end of try
    result
  } //end of getProjectVlXdId  

  /* get the existing tid for the supplier and store */
  def getExistingTID(bestllTyp: String, filter: Option[OMFilterEntity], projektXdId: Long, projVLID: Int, stHierLfd: Int, ordDate: Date, deliveryDate: Date, con: Connection, suppNo: Int = 0,dc:Int=0): Long = {
    var result: Long = -1
    var pstmt: PreparedStatement = null
    var finalQuery = ""
    try {
      if (bestllTyp == RUSU_TYP) {
        finalQuery = sqlToFetchExistingTID + checkProjektXdId(projektXdId)
        finalQuery = finalQuery + " " + checkSupplier(filter.get.supNo.toInt)
        finalQuery = finalQuery + " " + checkOrdStatus(STATUS_NEW, STATUS_NOTIFIED)
      }
      if (bestllTyp == BBSU_TYP) {
        finalQuery = sqlToFetchExistingTID + checkProjektXdId(projektXdId)
        finalQuery = finalQuery + " " + checkSupplier(suppNo)
      }
      if (bestllTyp == RUST_TYP || bestllTyp == BBST_TYP) {
        finalQuery = sqlToFetchExistingTID + checkProjektVL(projVLID)
        finalQuery = finalQuery + " " + checkHierLfd(stHierLfd)
      }

      pstmt = con.prepareStatement(finalQuery)
      pstmt.setString(1, bestllTyp)
      pstmt.setDate(2, DateUtil.toSqlDate(ordDate)) // distribution order day
      pstmt.setDate(3, DateUtil.toSqlDate(deliveryDate)) // distribution delivery day
      if(filter.get.isRushType || filter.get.isBbxdType) pstmt.setInt(4, dc)
      else pstmt.setInt(4, filter.get.dcNo.toInt)
      val rs = pstmt.executeQuery()
      while (rs.next()) {
        result = rs.getLong("tid")
      }
      if (rs != null) rs.close()
    } catch {
      case sqlE: SQLException => {
        log.error(" OMXDCUDGlue() => getExistingTID ()  Getting  tid  failed  :" ,sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("OMXDCUDGlue() =>  getExistingTID ()  Getting  tid failed :" ,e)
        throw e
      }
    } finally {

      if (pstmt != null) pstmt.close()
    }
    result
  }
  
  def getExistingTIDPAXD(bestllTyp: String, filter: Option[OMFilterEntity], projektXdId: Long, projVLID: Int,suppNo: Int, stHierLfd: Int, ordDate: Date, deliveryDate: Date, con: Connection, dc:Int=0): Long = {
    var result: Long = -1
    var pstmt: PreparedStatement = null
    var finalQuery = ""
    var supNo=0
    try {
      
       if (bestllTyp == BBSU_TYP) {
         supNo=suppNo
         finalQuery = sqlToFetchExistingTID + checkProjektXdId(projektXdId)
         finalQuery = finalQuery + " " + checkSupplier(suppNo)
         finalQuery = finalQuery + " " + checkHierLfd(stHierLfd)
      }
      if (bestllTyp == RUSU_TYP) {
        finalQuery = sqlToFetchExistingTID + checkProjektXdId(projektXdId)
       if(filter.get.isNewDist)
       {
                supNo=filter.get.supNo.toInt 
              finalQuery = finalQuery + " " + checkOrdStatus(STATUS_NEW, STATUS_NOTIFIED)   
       }
       else  {
          supNo=suppNo
          finalQuery = finalQuery + " " + checkOrdStatusRushnotNew(STATUS_NEW, STATUS_EXP,STATUS_NOTIFIED) 
             }
       
        finalQuery = finalQuery + " " + checkSupplier(supNo)
        
        finalQuery = finalQuery + " " + checkHierLfd(stHierLfd)
      }
      
      pstmt = con.prepareStatement(finalQuery)
      pstmt.setString(1, bestllTyp)
      pstmt.setDate(2, DateUtil.toSqlDate(ordDate)) // distribution order day
      pstmt.setDate(3, DateUtil.toSqlDate(deliveryDate)) // distribution delivery day
      
      if (bestllTyp == RUSU_TYP || bestllTyp == BBSU_TYP) pstmt.setInt(4, dc)
      else pstmt.setInt(4, filter.get.dcNo.toInt)
      
      
      log.debug(" final query=> " + finalQuery)
      val rs = pstmt.executeQuery()
      while (rs.next()) {
        result = rs.getLong("tid")
      }
      if (rs != null) rs.close()
    } catch {
      case sqlE: SQLException => {
        log.error(" OMXDCUDGlue() => getExistingTID ()  Getting  tid  failed  :" ,sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("OMXDCUDGlue() =>  getExistingTID ()  Getting  tid failed :" ,e)
        throw e
      }
    } finally {

      if (pstmt != null) pstmt.close()
    }
    result
  }

  

  /* To check article is exist in zb_lief_bestellung. returns true if exist otherwise false */
  def isArticleExistInLiefBestellung(tid: Long, projArtXdId: Int, con: Connection): Long = {
    var result: Long = -1
    var pstmt: PreparedStatement = null
    try {
      log.debug(" sqlToFetchExistingTID=> " + sqlToChkExistArt)
      pstmt = con.prepareStatement(sqlToChkExistArt)
      pstmt.setLong(1, tid)
      pstmt.setInt(2, projArtXdId)
      var rs = pstmt.executeQuery()
      while (rs.next()) {
        result = rs.getLong(1)
      }
      if (rs != null) rs.close()

    } catch {
      case sqlE: SQLException => {
        log.error(" OMXDCUDGlue() => getExistingTID ()  Getting  tid  failed  :" ,sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("OMXDCUDGlue() =>  getExistingTID ()  Getting  tid failed :" ,e)
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close()
    }
    result
  } // end of isArticleExistInLiefBestellung

  /* To check store dist record  exist in zb_bkz_verteilung. returns true if exist otherwise false */
  def isStoreRecExistInDist(tid: Long, tidLief: Long, projArtId: Int, con: Connection): Boolean = {
    var result: Boolean = false
    var pstmt: PreparedStatement = null
    try {
      log.debug(" isStoreRecExistInDist()=>  qry4StoreExistInDist=> " + qry4StoreExistInDist)
      pstmt = con.prepareStatement(qry4StoreExistInDist)
      pstmt.setLong(1, tid)
      pstmt.setLong(2, tidLief)
      pstmt.setInt(3, projArtId)
      var rs = pstmt.executeQuery()
      while (rs.next()) {
        if (rs.getInt("cnt") != 0) result = true
      }
      if (rs != null) rs.close()

    } catch {
      case sqlE: SQLException => {
        log.error(" OMXDCUDGlue() => isStoreRecExistInDist ()    failed  :" ,sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("OMXDCUDGlue() =>  isStoreRecExistInDist ()   failed :" ,e)
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close()
    }
    result
  } // end of isStoreRecExistInDist  

  /* get the existing sales order no  for the store and same delday*/
  def getExistingSoNr(stHierLfd: Int, projVLId: Int, dcNo: Int, delDay: Date, distDay: Date, ordTyp: String, con: Connection): Long = {
    var result: Long = 0l
    var pstmt: PreparedStatement = null
    try {
      log.debug(" qryToFetchExistingSONr=> " + qryToFetchExistingSONr)
      pstmt = con.prepareStatement(qryToFetchExistingSONr)

      pstmt.setDate(1, DateUtil.toSqlDate(delDay))
      pstmt.setDate(2, DateUtil.toSqlDate(distDay))
      pstmt.setInt(3, stHierLfd)
      pstmt.setInt(4, dcNo)
      pstmt.setString(5, ordTyp)

      val rs = pstmt.executeQuery()
      while (rs.next()) {
        result = rs.getLong("salesOrdNo")
      } //end of while			
      if (rs != null) rs.close()
    } catch {
      case sqlE: SQLException => {
        log.error(" OMXDCUDGlue() => getExistingSoNr () Getting salesOrdNo failed :" ,sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("OMXDCUDGlue() =>  getExistingSoNr ()  Getting salesOrdNo failed :" ,e)
        throw e
      }
    } finally {

      if (pstmt != null) pstmt.close()
    } //end of try
    result
  } //end of getExistingSONr   

  def getSalesOrdNo(stHierLfd: Int, filter: Option[OMFilterEntity], con: Connection): Long = {
    var pstmt: PreparedStatement = null
    var salesOrdNo = 0L
    var stOrdNumQuery = ""
    try {
      stOrdNumQuery = "select " + filter.get.getSalesOrdNoWhereClause + " +  " + salesOrdNoQuery + " from dual "
      log.debug(" stOrdNumQuery:" + stOrdNumQuery)

      pstmt = con.prepareStatement(stOrdNumQuery)

      pstmt.setDate(1, DateUtil.getCurrentDate) //pi_bestell_dat 
      pstmt.setInt(2, RootApp.vl_HierLfd) //pi_hier_lfd_vl
      pstmt.setInt(3, stHierLfd) //pi_hier_lfd_markt	
      pstmt.setInt(4, filter.get.puar) //eksg
      pstmt.setDate(5, DateUtil.toSqlDate(DateUtil.toSqlDate(filter.get.delDayFrom))) //pi_liefer_dat
      pstmt.setInt(6, filter.get.dcNo.toInt) //l_lager_lief_nr

      val rs = pstmt.executeQuery()
      while (rs.next()) {
        salesOrdNo = rs.getLong("salesOrdNo")
      } //end of while			
      if (rs != null) rs.close()

    } catch {
      case e: Exception => {
        log.error(" getSalesOrdNo() failed:" ,e)
        throw e
      }
    } finally {
      /* do finally operations */
      if (pstmt != null) pstmt.close()

    } //end of try 

    salesOrdNo
  } // end of getSalesOrdNo

  /**
   * This method creates RUSH order number
   */
  def genRUSHOrderNumber(con: Connection): Long = {
    var orderNr = 0L
    var stmt: Statement = null
    log.info(s"${RootAppConstants.TRANS_BEGIN} genRUSHOrderNumber OM process started.")
    try {
      stmt = con.createStatement()
      val rs = stmt.executeQuery(rushOrderQuery);
      while (rs.next()) {
        orderNr = rs.getLong(1)
      }
      if (orderNr != 0) {
        orderNr = orderNr.+(getOrdAdditionalInfo(con));
        log.debug(" Generated Order number " + orderNr)
      }
    } catch {
      case e: Exception => {
        log.error("Could not able create RUSH order from unique sequence")
        val now = new Date();
        val uniqueDate = new SimpleDateFormat("yyyyMMWDDD");
        val uniqueTime = new SimpleDateFormat("HHmmssSSS");
        var orderNr = new BigInteger(uniqueDate.format(now)).add(new BigInteger(uniqueTime.format(now)));
        orderNr.longValue()
      }
    }
    log.info(s"${RootAppConstants.TRANS_END} genRUSHOrderNumber OM process ended.")
    orderNr
  }
  /**
   * This method returns order additional Information.
   */
  def getOrdAdditionalInfo(con: Connection): Long = {
    var addVal = 0L
    var stmt: Statement = null;
    try {
      stmt = con.createStatement()
      val rs = stmt.executeQuery(rushOrdAddtnalInfo)
      while (rs.next()) {
        addVal = rs.getLong(1)
      }
      addVal = addVal.-(1)
    } catch {
      case e: Exception => {
        log.error("Has some technical problem in getting order addtional information")
      }
    }
    addVal

  }

  /**
   * Generate new order number
   */
  def getOrdNr(con: Connection): Long = {
    var seq: Long = -1
    val pstmt: PreparedStatement = con.prepareStatement(newOrdNrQuery)
    try {
      if (con != null) {
        var rs = pstmt.executeQuery()
        if (rs.next()) seq = rs.getLong("ordNr")
        if (rs != null) rs.close()
      }
    } catch {
      case sqlE: SQLException => {
        log.error("getOrdNr is failed:" ,sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("getOrdNr is failed:" ,e)
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close()
    } //end of try
    seq
  } //end of getOrdNr


  /**
   * Check BBSU orders are already exist or not for the Delivery date
   */
  def checkExistingBBSUOrds(filter: OMFilterEntity, ordLi: Map[Long, ListBuffer[OMXDArticleEntity]]) = {
    val con = RootApp.datasource.getConnection()
    var ordersList = ListBuffer[Tuple3[Long, Long, Date]]()
    var tidLief: Long = -1
    try {
      ordLi.foreach(ord => {
        tidLief = getExistingTID(BBSU_TYP, Option(filter), ord._2.head.projId, 0, 0, DateUtil.toSqlDate(ord._2.head.distOrdDay), DateUtil.toSqlDate(ord._2.head.distDelDay), con, ord._2.head.suppNo)
        (tidLief != -1) match { case true => { ordersList.+=((ord._1, ord._2.head.suppNo, ord._2.head.distDelDay)); ord._2.foreach(_.isConvertedToRSUH_=(true)) }; case false => }
      })
    } catch {
      case sqlE: SQLException => {
        log.error("getOrdNr is failed:" ,sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("getOrdNr is failed:" ,e)
        throw e
      }
    } finally {
      if (con != null) con.close()
    } //end of try
    ordersList
  } //end of getOrdNr

  def checkProjektVL(proVlId: Int) = "and zb.projekt_vl_xd_id   = " + proVlId
  def checkHierLfd(storeHierLfd: Int) = "and zb.hier_lfd   = " + storeHierLfd
  def checkSupplier(supplier: Int) = "and zb.lief_nr   = " + supplier
  def checkOrdStatus(ordStatusNew: String, notified: String) = "and (zb.bestell_status  =" + "'" + ordStatusNew + "'" + " or zb.bestell_status = " + "'" + notified + "')"
  def checkOrdStatusRushnotNew(ordStatusNew: String, notified: String,export:String) = "and (zb.bestell_status  =" + "'" + ordStatusNew + "'" +" or zb.bestell_status = " + "'"+export+"'"+" or zb.bestell_status = " + "'" + notified + "')"
  def checkProjektXdId(projektXdId: Long) = "and zb.projekt_xd_id   = " + projektXdId

  ///  ------------SQL QUERIES----------////
  /* Query to insert a new PRED record into zb_bestellung. */
  val query4DistHeaderIns = """
						    	insert into ZB_BESTELLUNG(
						          TID,                                                               
						          BESTELL_NR,                                                                      
						          BESTELL_TYP,                                                                     
						          BESTELL_DAT ,                                                                    
						          LIEFER_DAT,                                                                      
						          ERSTE_ZWEITE_LIEF_KZ,                                                            
						          LIEF_NR,                                                                         
						          LAGER_LIEF_NR,                                                                   
						          STATUS ,                                                                         
						          BESTELL_STATUS ,                                                                 
						          BESTELL_ART, 
    							  PROJEKT_XD_ID,                                                                   
						          PROJEKT_VL_XD_ID  ,                                                              
						          HIER_LFD   ,                                                                     
						          HIER_LFD_VL  ,                                                                   
						          ZEITPUNKT_MARKT_IMPORT,                                                          
						          LIEFER_DAT_NAECHST,                                                              
						          LIEF_DAT_NAECHST_MARKT_ABW ,                                                     
						          FAX_STATUS ,                                                                     
						          KOMMENTAR ,                                                                       
						          ERST_PERS_NR ,                                                                   
						          ERST_DAT   ,                                                                     
						          AEND_PERS_NR ,                                                                   
						          LETZ_AEND_DAT ,
    							  EKSG_XD_ID 
						    	) values(
						    	 ?			    --  TID          1
						        ,? 			--  BESTELL_NR   2                                                        
						        ,?     --  BESTELL_TYP        3                                                 
						        ,?             --  BESTELL_DAT 4                                                       
						        ,?             --  LIEFER_DAT   5                                                       
						        ,1       	   --  ERSTE_ZWEITE_LIEF_KZ                                               
						        ,?          --  LIEF_NR    6                                                     
						        ,?             --  LAGER_LIEF_NR    7                                                  
						        ,?            --  STATUS     8                                                        
						        ,?          --  BESTELL_STATUS  9                                                   
						        ,?          --  BESTELL_ART   10
    							,?          --  PROJEKT_XD_ID    11                                                     
						        ,?          --  PROJEKT_VL_XD_ID 12                                                       
						        ,?          --  HIER_LFD    (store id)   13                                           
						        ,?     --  HIER_LFD_VL     14                                                   
						        ,null       --  ZEITPUNKT_MARKT_IMPORT                                             
						        ,null       --  LIEFER_DAT_NAECHST                                                 
						        ,null       --  LIEF_DAT_NAECHST_MARKT_ABW                                         
						        ,?       --  FAX_STATUS           15                                              
						        ,null       --  KOMMENTAR                                                          
						        ,?          --  ERST_PERS_NR  16                                                      
						        ,?          --  ERST_DAT      17                                                       
						        ,?          --  AEND_PERS_NR  18                                                       
						        ,?          --  LETZ_AEND_DAT 19
    							,? )         --  EKSG_XD_ID   20
    
						        		"""
						        		
  /**
   * Query to insert a new RUSH record into ZB_LIEF_BESTELLUNG.
   */
  val query4RUSUChildTab = """
			      insert into ZB_LIEF_BESTELLUNG 
												( 
												TID    
												,ART_NR                         
												,VAR                            
												,GEBI_NR
      											,SUBSYS_ART_NR
                                                ,EK_PREIS_EUR
                                                ,ERST_PERS_NR
												,ERST_DAT                       
												,AEND_PERS_NR                   
												,LETZ_AEND_DAT                  
												,PROJEKTARTIKEL_XD_ID
                        ,mrp 
                        ,ststz  
                        ,EK_MWST
                        ,HSN
                        ,CGST
                        ,SGST
                        ,IGST
                        ,CESS
												) 
										values (
										        ?             ----TID                       
										       ,?             ----ART_NR                         
										       ,?             ----VAR                            
										       ,?             ----GEBI_NR
      										 ,?             ----SUBSYS_ART_NR
      										 ,?             ----EK_PREIS_EUR
										       ,?             ----ERST_PERS_NR                   
										       ,?             ----ERST_DAT                       
										       ,?             ----AEND_PERS_NR                   
										       ,?             ----LETZ_AEND_DAT                  
										       ,?             ----PROJEKTARTIKEL_XD_ID
                           ,?             ----MRP
                           ,?             ----STSTZ
                           ,?             ----EK_MWST
                           ,?             ----HSN
                           ,?             ----CGST
                           ,?             ----SGST
                           ,?             ----IGST
                           ,?             ----CESS          
										    )
      """
  /**
   * Query to insert a new RUSH record into ZB_BKZ_VERTEILUNG.
   */
  val query4RUSTChildTab = """
			      insert into ZB_BKZ_VERTEILUNG 
												( 
												TID                            
												,TID_LIEF                       
												,ART_NR                         
												,VAR                            
												,GEBI_NR                        
												,SUBSYS_ART_NR                  
												,SOLL_MENGE_1                   
												,SOLL_MENGE_2                   
												,SOLL_MENGE_3                   
												,SOLL_MENGE_4                   
												,AKT_MENGE_1                    
												,AKT_MENGE_2                    
												,AKT_MENGE_3                    
												,AKT_MENGE_4                    
												,LETZTE_GES_MENGE               
												,MARKT_BESTELL_POS_1            
												,MARKT_BESTELL_POS_2            
												,MARKT_BESTELL_POS_3            
												,MARKT_BESTELL_POS_4            
												,MARKT_BESTELL_NR_1             
												,MARKT_BESTELL_NR_2             
												,MARKT_BESTELL_NR_3             
												,MARKT_BESTELL_NR_4             
												,MIAB_MENGE                     
												,VIELFACH_KZ                    
												,GESPERRT                       
												,VERTEIL_KZ                     
												,STATUS                         
												,EXPORT_NUMMER                  
												,STATUS_EXPORT_STORE            
												,STATUS_EXPORT_MDLS             
												,ERST_PERS_NR                   
												,ERST_DAT                       
												,AEND_PERS_NR                   
												,LETZ_AEND_DAT                  
												,PROJEKTARTIKEL_XD_ID           
												,BESTELLUNG_ZUGEORDNET 
												,bestellung_xd_id                      
												) 
										values (
										        ?            ----TID    1                        
										       ,?             ----TID_LIEF   2                    
										       ,?             ----ART_NR     3                    
										       ,?             ----VAR       4                     
										       ,?             ----GEBI_NR    5                    
										       ,?             ----SUBSYS_ART_NR   6               
										       ,0            ----SOLL_MENGE_1                   
										       ,0             ----SOLL_MENGE_2                   
										       ,0             ----SOLL_MENGE_3                   
										       ,0             ----SOLL_MENGE_4                   
										       ,?              ----AKT_MENGE_1                    
										       ,?             ----AKT_MENGE_2                    
										       ,?             ----AKT_MENGE_3                    
										       ,?             ----AKT_MENGE_4   10                 
										       ,null          ----LETZTE_GES_MENGE               
										       ,0             ----MARKT_BESTELL_POS_1            
										       ,0             ----MARKT_BESTELL_POS_2            
										       ,0             ----MARKT_BESTELL_POS_3            
										       ,0             ----MARKT_BESTELL_POS_4            
										       ,?             ----MARKT_BESTELL_NR_1             
										       ,?             ----MARKT_BESTELL_NR_2             
										       ,?             ----MARKT_BESTELL_NR_3             
										       ,?             ----MARKT_BESTELL_NR_4             
										       ,?             ----MIAB_MENGE    11                 
										       ,?             ----VIELFACH_KZ    12                
										       ,0             ----GESPERRT                       
										       ,0             ----VERTEIL_KZ                     
										       ,?             ----STATUS                         
										       ,1             ----EXPORT_NUMMER  13                
										       ,?             ----STATUS_EXPORT_STORE  14          
										       ,?             ----STATUS_EXPORT_MDLS     15        
										       ,?             ----ERST_PERS_NR            16       
										       ,?             ----ERST_DAT                17       
										       ,?             ----AEND_PERS_NR            18       
										       ,?             ----LETZ_AEND_DAT            19      
										       ,?             ----PROJEKTARTIKEL_XD_ID  20
										       ,0             ----BESTELLUNG_ZUGEORDNET   
										       ,0            ----zbv.bestellung_xd_id=0                         
										    )
      """

  /* Query to get the sales line id by giving the sales line number */
  val sqlToFetchProjVlXdId = """
	    select a.PROJEKT_VL_XD_ID from zb_PROJEKTE_VL_XD a , zb_projekte_xd b
		where b.PROJEKT_XD_ID = ?
		and a.PROJEKT_XD_ID  = b.PROJEKT_XD_ID 
		and b.status != '""" + STATUS_CLO + """'
	  """
  /* Query to get the TID of ZB_BESTELLUNG table*/
  val query4TID = "SELECT TID_SEQ.NEXTVAL as tid FROM dual"

  /*query to get the existing TID for the store of the same distribution delivery Day */
  val sqlToFetchExistingTID = """
	    select tid 
    	from  zb_bestellung zb
		where 1=1 
		and   zb.bestell_typ   = ?
		and trunc(zb.bestell_dat) = trunc(?)
		and trunc(zb.liefer_dat)  = trunc(?)
		and zb.lager_lief_nr      = ?
    
	  """

  /*query to get the existing TID for the store of the same distribution delivery Day */
  val sqlToChkExistArt = """
	    select tid as tid 
    	from  zb_lief_bestellung zb
		where 1=1 
		and   zb.tid   = ?
		and   zb.projektartikel_xd_id   = ?
	  """

  /*query to check store record exists in distribution table*/
  val qry4StoreExistInDist = """
	    select count(*) as cnt
    	from  zb_bkz_verteilung zbv
		where 1=1 
		and   zbv.tid       			  = ?
		and   zbv.tid_lief   			  = ?
    	and   zbv.projektartikel_xd_id    = ?
	  """

  /* query to update qty fields and status fields   when qty update operation is performed in stock distribution */
  val qtyUpdQry = """ 
						update    zb_bkz_verteilung zbv 
	  									   set zbv.status 	     = ?
						                  ,zbv.akt_menge_1 		 = ?
						                  ,zbv.akt_menge_2 		 = ?
						                  ,zbv.akt_menge_3 		 = ?
						                  ,zbv.akt_menge_4 		 = ?
	     								  ,zbv.letzte_ges_menge = (case when (nvl(status,'NEW') in ('EXP','NEW') or bestellung_xd_id=2)
                                                                        then ? else letzte_ges_menge end)
    									  ,zbv.markt_bestell_nr_1= ?
    									  ,zbv.status_export_mdls = ?
						                  ,zbv.aend_pers_nr = ?
						                  ,zbv.letz_aend_dat = ?
						                  , zbv.bestellung_xd_id=0 
						where 1              = 1 
						and zbv.tid          =  ?
						and zbv.tid_lief     =  ?
  						and zbv.projektartikel_xd_id    = ?
	     			 --   and zbv.markt_bestell_nr_1      = ? 
	     			      
    """

  /* query to update qty and price*/
  val priceQtyUpdQry = """ 
						update    zb_bkz_verteilung zbv 
	  									   set zbv.status 	     = ?
						                  ,zbv.akt_menge_1 		 = ?
						                  ,zbv.akt_menge_2 		 = ?
						                  ,zbv.akt_menge_3 		 = ?
						                  ,zbv.akt_menge_4 		 = ?
	     								  ,zbv.letzte_ges_menge = (case when (nvl(status,'NEW') in ('EXP','NEW') or bestellung_xd_id=2)
                                                                        then ? else letzte_ges_menge end)
    									  ,zbv.markt_bestell_nr_1= ?
    									  ,zbv.status_export_mdls = ?
						                  ,zbv.aend_pers_nr = ?
						                  ,zbv.letz_aend_dat = ?
						                  ,zbv.bestellung_xd_id=0
						where 1              = 1 
						and zbv.tid          =  ?
						and zbv.tid_lief     =  ?
  						and zbv.projektartikel_xd_id    = ?
	     			  --  and zbv.markt_bestell_nr_1      = ? 
	     			      
    """

  val qry4DistUpd = """ 
						update    zb_bkz_verteilung zbv 
	  									   set zbv.status 	     = ?
    									  ,status_export_mdls    = ?									  
    									  ,status_export_store   = ?
						                  ,zbv.akt_menge_1 		 = ?
						                  ,zbv.akt_menge_2 		 = ?
						                  ,zbv.akt_menge_3 		 = ?
						                  ,zbv.akt_menge_4 		 = ?
    									  ,markt_bestell_nr_1    = ?
	     								  ,zbv.letzte_ges_menge  = decode ( zbv.status ,'""" + STATUS_DEL + """',null,zbv.letzte_ges_menge )
						                  ,zbv.aend_pers_nr = ?
						                  ,zbv.letz_aend_dat = ?
						                  ,zbv.bestellung_xd_id=0 
	     								  
						where 1              = 1 
						and zbv.tid          =  ?
						and zbv.tid_lief     =  ?
  						and zbv.projektartikel_xd_id    = ?
    """

  /*In case of  Re-adding the deletd article ,If  user has come with store level filter criteria then others store has to be set to "ADD" status  */
  val qry4DELtoADDAtArtLevel = """ 
						update    zb_bkz_verteilung zbv 
	  									   set zbv.status 	     = '"""+STATUS_ADD+"""'
    									  ,status_export_mdls    = '"""+STATUS_EPR+"""'									  
	     								  ,zbv.letzte_ges_menge  = decode ( zbv.status ,'"""+STATUS_DEL+"""',null,zbv.letzte_ges_menge )
						                  ,zbv.aend_pers_nr = ?
						                  ,zbv.letz_aend_dat = ?
						                  ,zbv.bestellung_xd_id=0 
	     								  
						where 1              			= 1 
						and zbv.tid_lief     			=  ?
  						and zbv.projektartikel_xd_id    = ?
	     			      
    """

  /* query to update qty fields to zero when delete operation is performed in stock distribution */
  val qry4DelDistArt = """ 
						 update    zb_bkz_verteilung zbv 
								set zbv.status 			  = decode(zbv.status_export_mdls,'""" + STATUS_EPR + """', '""" + STATUS_PRE_DEL + """'
						
																												  ,'""" + STATUS_EXP + """', '""" + STATUS_PRE_DEL + """'
																												  ,'""" + STATUS_PRE_DEL + """'
																												)
										  ,zbv.status_export_mdls = '"""+STATUS_EXP+"""'
										  
								  		  ,zbv.letzte_ges_menge = nvl( ( akt_menge_1 +akt_menge_2 + akt_menge_3 +akt_menge_4),0)																												  
                                          ,zbv.akt_menge_1   = 0
                                          ,zbv.akt_menge_2   = 0
                                          ,zbv.akt_menge_3   = 0
                                          ,zbv.akt_menge_4   = 0
                                          ,zbv.aend_pers_nr  = ?
                                          ,zbv.letz_aend_dat = ?
                                          ,zbv.bestellung_xd_id=0 
                        where 1          				= 1 
                       -- and  ( ( akt_menge_1 +akt_menge_2 + akt_menge_3 +akt_menge_4) > 0 or  letzte_ges_menge > 0) 
		                and  zbv.tid_lief               = ?
                        and  zbv.projektartikel_xd_id   = ?

				"""

  /*Query to update  the price for the BBXD/RUSH order in zb_lief_bestellung.ek_preis_eur   */
  def priceUpdQry(isUpd:Boolean=false) = """ 
						update zb_lief_bestellung zlb 
						       set zlb.ek_preis_eur        = ? """+
  				( if(!isUpd)",zlb.ek_preis_eur_letzt  = ? " else ",zlb.ek_preis=? ")+
                     """ ,zlb.aend_pers_nr        = ?
                         ,zlb.letz_aend_dat       = ?
  
						where 1                         = 1 
						and  zlb.tid                    = ?
						and  zlb.projektartikel_xd_id   = ?
"""

  /*Query to update  the status when price upd done  for the BBXD/RUSH order in zb_lief_bestellung.ek_preis_eur   */
  val priceUpdQry4StatusChange = """ 
						update    			zb_bkz_verteilung zbv 
	  									   set zbv.status 	     = ?
						                  ,zbv.aend_pers_nr = ?
						                  ,zbv.letz_aend_dat = ?
						                  ,zbv.bestellung_xd_id=0 
						where 1              			= 1 
	  				    and  (  ( akt_menge_1 +akt_menge_2 + akt_menge_3 +akt_menge_4) > 0  or nvl(letzte_ges_menge,0) > 0  ) 
						and zbv.tid_lief     			=  ?
  						and zbv.projektartikel_xd_id    = ?
  					"""

  /*Query to update  the status when price upd done  for the BBXD/RUSH order in zb_lief_bestellung.ek_preis_eur   */
  val prqQuUpdQry4StatusChange = """ 
						update    			zb_bkz_verteilung zbv 
	  									   set zbv.status 	     = decode (zbv.status,'""" + STATUS_QU_UPD + """','""" + STATUS_PR_QU_UPD + """'
	  									   											,'""" + STATUS_UPD + """','""" + STATUS_PR_QU_UPD + """'
	  									   											,'""" + STATUS_PR_UPD + """' ,       null                      ,zbv.status )
						                  ,zbv.aend_pers_nr = ?
						                  ,zbv.letz_aend_dat = ?
						                  ,zbv.bestellung_xd_id=0
						where 1              			= 1 
	  				    and  (  ( akt_menge_1 +akt_menge_2 + akt_menge_3 +akt_menge_4) > 0  or nvl(letzte_ges_menge,0) > 0  )
						and zbv.tid_lief     			= ?
  						and zbv.projektartikel_xd_id    = ?
  						                 
  					"""

  /*query to fetch the existing sales order number for the store and delday */
  val qryToFetchExistingSONr = """ 
							select  
							max(markt_bestell_nr_1)  as salesOrdNo
							from  
							 zb_bestellung dist 
							,zb_bkz_verteilung zbv
							where 1             = 1 
							and dist.tid                = zbv.tid 
							and trunc(dist.liefer_dat)  = ?
                and trunc(dist.bestell_dat) = ?
  							and dist.hier_lfd           = ?
  							and dist.lager_lief_nr      = ? 
 							and  bestell_typ    		= ?

"""

  /*Query to get store order number */
  val salesOrdNoQuery = """  
								      zb020k01.get_new_ordernumber(    
								                                        ?   --pi_bestell_dat
								                                       ,?   --pi_hier_lfd_vl
								                                       ,?   --pi_hier_lfd_markt
								                                       ,?   --l_projart.eksg
								                                       ,?   --pi_liefer_dat
								                                       ,-1
								                                       ,1
								                                       ,'""" + PRED_TYP + """'
								                                       ,?   --l_lager_lief_nr
								                                       )     as salesOrdNo 
								                                       
	 
"""
  /*Query to get new RUSH order number */
  val rushOrderQuery = """
             SELECT HBJ_SEQ02.nextval FROM dual
      """
  /* query to get RUSH order additional information */
  val rushOrdAddtnalInfo = """
             select c02k01.C02P02_GET_PAR_N('ZB','BEST_NR_ADD', 99000000 ) MD_PLUS from dual 
      """

  /* query for delete bbxd/rush order if all the article under that order are  deleted. */
  val qry4CheckOrdDel = """
					select count(*)  as cnt
  					from zb_bkz_verteilung 
					where 1=1 
					and ( status not in (   '""" + STATUS_PRE_DEL + """'   ,'""" + STATUS_DEL + """'  )    or  status  is   null ) 
					and tid_lief = ?  
  """

  val qryForPositionsCheck = """
					  select count(*)  as cnt
  					from zb_bkz_verteilung 
					where 1=1 
					and ( status not in (   '""" + STATUS_PRE_DEL + """'   ,'""" + STATUS_DEL + """'  )    or  status  is   null ) 
          and STATUS_EXPORT_MDLS=?
					and tid_lief = ?
					  """

  /*query to update order to PRE_DEL  after final export this status chagned to DEL */
  val qry4OrdDel = """
					update zb_bestellung set   bestell_status ='""" + STATUS_PRE_DEL + """'
                                   ,aend_pers_nr        = ?
                                   ,letz_aend_dat       = ?
                                   ,bestellung_xd_id=0
     				where tid= ?	
     	
				"""

  /*in case of delivery day update , updating BBXD/RUSH   distribution records   */

  def qry4BBXDDistDelDayUpd = """  update    zb_bkz_verteilung zbv 
								    set zbv.tid = ?    												
								  -- ,zbv.status_export_mdls = '""" + RootAppConstants.STATUS_EPR + """'								   								   
						           ,zbv.aend_pers_nr      = ?
						           ,zbv.letz_aend_dat      = ?
								   ,zbv.markt_bestell_nr_1= ?
								   ,zbv.bestellung_xd_id=0
								 
						where  1 = 1					    
    					and zbv.tid          			= ? 	
						and zbv.tid_lief     			= ?
                        and zbv.projektartikel_xd_id   = ? 
						
		"""

  /* RUSH/BBXD  PO delivery day update */
  val qry4HeadDelDayUpd = """ 
						update    zb_bestellung zb 
	  									   set zb.bestell_status     = ?
    									  ,zb.liefer_dat             = ?
    									  ,liefer_dat_letzt          = ?	
						                  ,zb.aend_pers_nr 			 = ?
						                  ,zb.letz_aend_dat 		 = ?
						                  ,zb.bestellung_xd_id=0
						where 1              						 = 1 
						and zb.tid		     						 = ?
	     			      
    """

  /* Del Day UPD by converting BBXD to RUSH*/
  val qry4HeadDelDayUpdConvertToRUSH = """ 
						update    zb_bestellung zb 
	  									   set zb.bestell_status     = ?
    									  ,zb.liefer_dat             = ?
    									  ,liefer_dat_letzt          = ?
    									  ,zb.bestell_typ            = ?
						                  ,zb.aend_pers_nr 			 = ?
						                  ,zb.letz_aend_dat 		 = ?
						                  ,zb.bestellung_xd_id=0
						where 1              						 = 1 
						and zb.tid		     						 = ?
	     			      
    """

  val newOrdNrQuery = """  select HBJ_SEQ02.nextval + (c02k01.C02P02_GET_PAR_N('ZB','BEST_NR_ADD', 99000000 )-1) ordNr from dual """

  /* BBXD  Distributed Quantity update on delivery Day Update */
  val qry4XDDistUpadte = """ 
						 update zb_bkz_verteilung zbv
                            set zbv.akt_menge_1 = ?
                                ,zbv.status = ?
                                ,zbv.aend_pers_nr      = ?
					            ,zbv.letz_aend_dat      = ?
					            ,zbv.bestellung_xd_id=0
                                where 1 =1
  								and zbv.akt_menge_1 > 0
                                and zbv.tid_lief=?
    							and PROJEKTARTIKEL_XD_ID   = ?
    
  					"""

}  // end of class OMSDCUDGlue


