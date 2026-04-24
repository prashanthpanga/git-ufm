package net.metrosystems.ufm.common.util

import net.metrosystems.base.persistence.DBGlue
import java.sql.ResultSet
import java.sql.Connection
import net.metrosystems.ufm.common.calc.ArtVarGeb
import net.metrosystems.ufm.dsd.entity.DSDOrdEntity
import net.metrosystems.ufm.dsd.entity.DSDOrdSelFilterEntity
import net.metrosystems.base.util.UFMLogger.log
import scala.collection.mutable.ListBuffer
import java.util.Date
import java.sql.PreparedStatement
import java.sql.SQLException
import net.metrosystems.base.util.DateUtil
import net.metrosystems.base.persistence.DBGlue
import net.metrosystems.ufm.dsd.entity.DSDOrdEntity
import net.metrosystems.base.web.RootApp
import java.sql.CallableStatement
import net.metrosystems.ufm.stockorder.entity.StkOrdArticleEntity
import net.metrosystems.ufm.ordermaintenance.xdock.entity.OMXDArticleEntity
import net.metrosystems.ufm.supplierassignment.entity.SAArticleEntity
import net.metrosystems.ufm.supplierassignment.entity.SAArticleEntity
import net.metrosystems.ufm.supplierassignment.entity.SAArticleEntity
import net.metrosystems.ufm.stockorder.entity.StkOrdArticleEntity
import net.metrosystems.ufm.stockorder.entity.StkOrdArticleEntity

@serializable
class MRPUtils extends DBGlue[MRPBUBPVATEntity] {

  def defaultMapping = (rs: ResultSet) => MRPBUBPVATEntity(rs.getInt("art_Nr"),
    rs.getInt("var"),
    rs.getInt("gebi_Nr"),
    rs.getInt("MRP_KZ"),
    rs.getInt("MRP_AKTIV_KZ"),
    rs.getInt("MRP_ID"),
    rs.getFloat("BUBP"),
    rs.getFloat("MRP"),
    rs.getFloat("VAT"),
    rs.getInt("EK_MWST"))

  def load(id: Int) = _load("", List(id)).head
  def save(entitiy: MRPBUBPVATEntity) = {}
  def update(entity: MRPBUBPVATEntity) = {}
  def loadAll = _load("", Nil)

  /**
   *  Trasnform StkOrdArticleEntity to MRPBUBPVATGSTEntity
   *  calculating MRP, VAT And GST For MRPBUBPVATGSTEntity
   *  And Again setting these values back to StkOrdArticleEntity
   */
  def setSTKORDMRPBUBPVATGST4ArtList(stkArtEntList: ListBuffer[StkOrdArticleEntity], suppNo: Int, dcNr: Int, delDay: Date, isBubpReq: Boolean, con: Connection = null) = {
    var prst: PreparedStatement = null
    var prstmt: PreparedStatement = null
    var dcHierlfd: Int = 0
    var sid: Int = 0
    var mrpArtEntList: ListBuffer[MRPBUBPVATGSTEntity] = new ListBuffer[MRPBUBPVATGSTEntity]()
    if (stkArtEntList.size > 0) {
      try {
        stkArtEntList.foreach(ele => {
          val mrpTaxEnty = MRPBUBPVATGSTEntity(ele.artNr, ele.varNr, ele.gebiNr)
          mrpTaxEnty.vkGebiNr = ele.vkGebiNr
          mrpArtEntList += mrpTaxEnty
        })

        prst = con.prepareStatement(dcHierLfdQury)
        prst.setInt(1, dcNr)
        val rs = prst.executeQuery()
        if (rs.next) {
          dcHierlfd = rs.getInt("hier_lfd_dc")
        }
        if (rs != null) rs.close()
        if(dcHierlfd !=0 ){
        prstmt = con.prepareStatement(sidQuery)
        prstmt.setInt(1, dcHierlfd)
        val resultSet = prstmt.executeQuery()
        if (resultSet.next) {
          sid = resultSet.getInt("bkz")
        }
        if (resultSet != null) resultSet.close()
       
          val result = setMRPBUBPVAT4ArtList(mrpArtEntList, suppNo, dcHierlfd, sid, delDay, isBubpReq, con)
          stkArtEntList.foreach(artEle => {
            val ele = result.filter(_.avg == artEle.avg).headOption match {
              case Some(x) => {
                artEle.mrp = x.mrp
                artEle.vat = x.vat
                artEle.EK_MWST = x.EK_MWST
                artEle.hsn = x.hsn
                artEle.cess = x.cess
                artEle.cGST = x.cGST
                artEle.sGST = x.sGST
                artEle.iGST = x.iGST
              }
              case None => //
            }

          })
        }

      } catch {
        case sqlE: SQLException => {
          log.error("get hier_lfd_dc & get sid failed:", sqlE)
          throw sqlE
        }
        case e: Exception => {
          log.error("get hier_lfd_dc & get sid failed:", e)
          throw e
        }
      } finally {
        if (prst != null) prst.close()
        if (prstmt != null) prstmt.close()
      }
    }
  } // end of setSTKORDMRPBUBPVATGST4ArtList

  /**
   *  Trasnform SAArticleEntity to MRPBUBPVATGSTEntity
   *  calculating MRP, VAT, BUBP And GST For MRPBUBPVATGSTEntity
   *  And Again setting these values back to SAArticleEntity
   */

  def setBBXDORDMRPBUBPVATGST4ArtList(bbxdArtEntList: ListBuffer[SAArticleEntity], suppNo: Int, dcNr: Int, delDay: Date, isBubpReq: Boolean, con: Connection = null) = {
    var prst: PreparedStatement = null
    var prstmt: PreparedStatement = null
    var dcHierlfd: Int = 0
    var sid: Int = 0
    var mrpArtEntList: ListBuffer[MRPBUBPVATGSTEntity] = new ListBuffer[MRPBUBPVATGSTEntity]()
    if (bbxdArtEntList.size > 0) {
      try {
        bbxdArtEntList.foreach(ele => {
          val mrpTaxEnty = MRPBUBPVATGSTEntity(ele.artNr, ele.varNr, ele.gebiNr)
         mrpTaxEnty.vkGebiNr = ele.vkGebiNr
         mrpArtEntList += mrpTaxEnty
        }) // end of foreach
        /* to get dc_hier_lfd & SID*/
        prst = con.prepareStatement(dcHierLfdQury)
        prst.setInt(1, dcNr)
        val rs = prst.executeQuery()
        if (rs.next) {
          dcHierlfd = rs.getInt("hier_lfd_dc")
        }
        if (rs != null) rs.close()
        if(dcHierlfd !=0 ){
        prstmt = con.prepareStatement(sidQuery)
        prstmt.setInt(1, dcHierlfd)
        val resultSet = prstmt.executeQuery()
        if (resultSet.next) {
          sid = resultSet.getInt("bkz")
        }
        if (resultSet != null) resultSet.close() 
        
          val result = setMRPBUBPVAT4ArtList(mrpArtEntList, suppNo, dcHierlfd, sid, delDay, isBubpReq, con)
          bbxdArtEntList.foreach(artEle => {
            val ele = result.filter(_.avg == artEle.avg).headOption match {
              case Some(x) => {
                artEle.mrp = x.mrp
                artEle.vat = x.vat
                artEle.EK_MWST = x.EK_MWST
                artEle.hsn = x.hsn
                artEle.cess = x.cess
                artEle.cGST = x.cGST
                artEle.sGST = x.sGST
                artEle.iGST = x.iGST
              }
              case None => // NOthing
            }

          })
        }
      } catch {
        case sqlE: SQLException => {
          log.error("get hier_lfd_dc & get sid failed:", sqlE)
          throw sqlE
        }
        case e: Exception => {
          log.error("get hier_lfd_dc & get sid failed:", e)
          throw e
        }
      } finally {
        if (prst != null) prst.close()
        if (prstmt != null) prstmt.close()
      } // end of finally
    }

  } // end of  setBBXDORDMRPBUBPVATGST4ArtList

  /**
   *  Trasnform OMXDArticleEntity to MRPBUBPVATGSTEntity
   *  calculating MRP, VAT, BUBP And GST For MRPBUBPVATGSTEntity
   *  And Again setting these values back to OMXDArticleEntity
   */

  def setRUSHORDMRPBUBPVATGST4ArtList(rushArtList: ListBuffer[OMXDArticleEntity], suppNo: Int, dcNr: Int, delDay: Date, isBubpReq: Boolean, con: Connection = null) = {
    var prst: PreparedStatement = null
    var prstmt: PreparedStatement = null
    var dcHierlfd: Int = 0
    var sid: Int = 0
    var mrpArtEntList: ListBuffer[MRPBUBPVATGSTEntity] = new ListBuffer[MRPBUBPVATGSTEntity]()
    if (rushArtList.size > 0) {
      try {
        rushArtList.foreach(ele =>
          {
            val mrpTaxEnty = MRPBUBPVATGSTEntity(ele.art, ele.variant, ele.gebi)
            val artDcStInfoMap = RootApp.proxyMD.getArtDCStoreInfoMap(delDay)
            val artDcStResultMap = artDcStInfoMap.filter(ele => (ele.projStatus.equalsIgnoreCase("IWO") && ele.bkCode <= 2
              && (delDay.compareTo(ele.fromDt) >= 0 && delDay.compareTo(ele.toDt) <= 0))).groupBy(_.avg)
            log.info("In-memory article dc store relation artDcStResultMap size :" + artDcStResultMap.size)
            artDcStResultMap.contains(ele.avg) match {
              case true => mrpTaxEnty.vkGebiNr = artDcStResultMap(ele.avg).head.vkBdlNr
              case false => {
                log.debug("avg of the airtcle" + ele.avg)
                val vkGebiNr = getVkGebiNr(ele.art, ele.variant, ele.gebi, delDay, con)
                mrpTaxEnty.vkGebiNr = if (vkGebiNr != 0) vkGebiNr else ele.gebi
              }
            }
            mrpArtEntList += mrpTaxEnty
          }) // end of foreach
        /* to get dc_hier_lfd & SID*/
        prst = con.prepareStatement(dcHierLfdQury)
        prst.setInt(1, dcNr)
        val rs = prst.executeQuery()
        if (rs.next) {
          dcHierlfd = rs.getInt("hier_lfd_dc")
        }
        if (rs != null) rs.close()
        if(dcHierlfd !=0 ){
        prstmt = con.prepareStatement(sidQuery)
        prstmt.setInt(1, dcHierlfd)
        val resultSet = prstmt.executeQuery()
        if (resultSet.next) {
          sid = resultSet.getInt("bkz")
        }
        if (resultSet != null) resultSet.close()

          val result = setMRPBUBPVAT4ArtList(mrpArtEntList, suppNo, dcHierlfd, sid, delDay, isBubpReq, con)
          rushArtList.foreach(artEle => {
            val ele = result.filter(_.avg == artEle.avg).headOption match {
              case Some(x) => {
                artEle.mrp = x.mrp
                artEle.vat = x.vat
                artEle.EK_MWST = x.EK_MWST
                artEle.hsn = x.hsn
                artEle.cess = x.cess
                artEle.cGST = x.cGST
                artEle.sGST = x.sGST
                artEle.iGST = x.iGST
              }
              case None => // Nothing
            }

          }) // end of foreach
        } // end of if
      } catch {
        case sqlE: SQLException => {
          log.error("get hier_lfd_dc & get sid failed:", sqlE)
          throw sqlE
        }
        case e: Exception => {
          log.error("get hier_lfd_dc & get sid failed:", e)
          throw e
        }
      } finally {
        if (prst != null) prst.close()
        if (prstmt != null) prstmt.close()
      } // end of finally
    }
  } // end of setRUSHORDMRPBUBPVATGST4ArtList

  /**
   *  Trasnform DSDOrdEntity to MRPBUBPVATGSTEntity
   *  calculating MRP, VAT, BUBP And GST For MRPBUBPVATGSTEntity
   *  And Again setting these values back to DSDOrdEntity
   */
  def setDSDORDMRPBUBPVATGST4ArtList(dsdArtList: ListBuffer[DSDOrdEntity], suppNo: Int, stHierlfd: Int, sid: Int, delDay: Date, isBubpReq: Boolean, con: Connection = null, onlyMMSBubp:Boolean= false) = {
    var mrpArtEntList: ListBuffer[MRPBUBPVATGSTEntity] = new ListBuffer[MRPBUBPVATGSTEntity]()
    if (dsdArtList.size > 0) {
      dsdArtList.foreach(ele =>
        {
          val mrpTaxEnty = MRPBUBPVATGSTEntity(ele.artNr, ele.varNr, ele.gebiNr)
          mrpTaxEnty.vkGebiNr = ele.vkGebiNr
          mrpArtEntList += mrpTaxEnty
        })
      val result = setMRPBUBPVAT4ArtList(mrpArtEntList, suppNo, stHierlfd, sid, delDay, isBubpReq, con)
      dsdArtList.foreach(artEle => {
        val ele = result.filter(_.avg == artEle.avg).headOption match {
          case Some(x) => {
            artEle.mrp = x.mrp
            if(!onlyMMSBubp)artEle.price = x.price
            artEle.vat = x.vat
            artEle.EK_MWST = x.EK_MWST
            artEle.hsn = x.hsn
            artEle.cess = x.cess
            artEle.cGST = x.cGST
            artEle.sGST = x.sGST
            artEle.iGST = x.iGST
            artEle.mmsBubp = x.price.toFloat
          }
          case None => // Nothing
        }
      })
    }
  } // end of setDSDORDMRPBUBPVATGST4ArtList

  /** To set BUBP, MRP, VAT for the given articles*/
  def setMRPBUBPVAT4ArtList(artList: ListBuffer[MRPBUBPVATGSTEntity], suppNo: Int, stHierlfd: Int, sId: Int = 0, delDay: Date, isBubpReq: Boolean, con: Connection = null): ListBuffer[MRPBUBPVATGSTEntity] = {
    val isConAvailable = (con != null)
    val connection = if (isConAvailable) con else RootApp.datasource.getConnection()
    var insertToTemp: PreparedStatement = null
    try {
      if (!isConAvailable) connection.setAutoCommit(false)
      log.debug("delete AVG records from ZB_TEMP_ARTVARGEBI table ")
      _saveAndStayOpen("delete from ZB_TEMP_ARTVARGEBI ", Nil, connection)

      insertToTemp = connection.prepareStatement("insert into ZB_TEMP_ARTVARGEBI (art_nr,var ,gebi_nr ) values( ?,?,? )")
      //inserting zb_temp_artvargebi
      artList.foreach(artEle => {
        insertToTemp.setInt(1, artEle.artNr)
        insertToTemp.setInt(2, artEle.varNr)
        insertToTemp.setInt(3, artEle.vkGebiNr)
        insertToTemp.addBatch()
      })
      insertToTemp.executeBatch()

      val date = if (getBUBPDefParam(connection) == 1) delDay else DateUtil.today
      /** To set BUBP for the given articles*/
      setMRP4ArtList(artList, suppNo, stHierlfd, date, connection)
      /** To set BUBP for the given articles*/
      if (isBubpReq) setBUBP4MRPArtList(artList, suppNo, stHierlfd, date, connection)
      /** To set VAT for the given articles*/
      setVAT4ArtList(artList, suppNo, stHierlfd, date, connection)
      /** To set GST Article Information*/
      setGSTExtraArtInfo(artList, suppNo, sId, date, connection)
      if (!isConAvailable) connection.commit
    } catch {
      case sqlE: SQLException => {
        log.error("setMRPBUBPVAT4ArtList operation is failed:", sqlE)
        connection.rollback()
      }
      case e: Exception => {
        log.error("setMRPBUBPVAT4ArtList operation is failed:", e)
      }
    } finally {
      if (!isConAvailable && connection != null) connection.close
      if (insertToTemp != null) insertToTemp.close
    }
    artList
  } // end of setMRPBUBPVAT4ArtList 

  /** To set BUBP for the given articles*/
  private def setBUBP4MRPArtList(artList: ListBuffer[MRPBUBPVATGSTEntity], suppNo: Int, stHierlfd: Int, date: Date, con: Connection) {

    try {
      log.debug("bubp4MRPArticlesQuery : " + bubp4MRPArticlesQuery)
      val paramList = suppNo :: stHierlfd :: date :: Nil
      val bubp4MRPArtList = _loadAndStayOpen(bubp4MRPArticlesQuery, paramList, con)
      val mrpArtMap = bubp4MRPArtList.groupBy(_.avg)
      artList.foreach(ele => {
        (mrpArtMap.contains(ele.avgWithSalesBundle)) match {
          case true => {
            val artList = mrpArtMap(ele.avgWithSalesBundle)
            ele.price = artList.groupBy(_.MRP_AKTIV_KZ).contains(1) match {
              case true  => artList.groupBy(_.MRP_AKTIV_KZ).get(1).get.head.BUBP
              case false => artList.minBy(_.MRP_ID).BUBP
            }
          }
          case false =>
          /**The article not found in list mrp tables so default value is taken*/
        }
      })

    } catch {
      case e: Exception => {
        log.error("setBUBP4MRPArtList is failed:", e)
      }
    } finally {
    }

  } // end of setBUBP4MRPArtList
  
  /*to get the BUBP value for each article for stockorder*/

  def getBUBP(artList: StkOrdArticleEntity, suppNo: Int, stHierlfd: Int, delDay: Date, con: Connection): BigDecimal = {
    var bubp: BigDecimal = 0.0
    // val date = if (getBUBPDefParam(con) == 1) delDay else DateUtil.today
    try {
      log.debug("bubp4MRPArticlesQuery : " + bubp4MRPArticlesQuery)
      val paramList = suppNo :: stHierlfd :: delDay :: Nil
      val bubp4MRPArtList = _loadAndStayOpen(bubp4MRPArticlesQuery, paramList, con)
      val mrpArtMap = bubp4MRPArtList.groupBy(_.avg)
      mrpArtMap.contains(artList.avgWithSalesBundle) match {
        case true => {
          val newArtList = mrpArtMap(artList.avgWithSalesBundle)
          bubp = newArtList.groupBy(_.MRP_AKTIV_KZ).contains(1) match {
            case true  => newArtList.groupBy(_.MRP_AKTIV_KZ).get(1).get.head.BUBP
            case false => newArtList.minBy(_.MRP_ID).BUBP
          }
        }

        case false =>
        /**The article not found in list mrp tables so default value is taken*/
      }
    } catch {
      case sqle: SQLException => log.error("getBUBP is failed: ", sqle)
      case e: Exception       => log.error("getBUBP is failed: ", e)
    } // end of catch
    bubp
  }// end of setBUBP
  
  
  def getSABUBP(artList: SAArticleEntity, suppNo: Int, stHierlfd: Int, delDay: Date, con: Connection): BigDecimal = {
    var bubp: BigDecimal = 0.0
    // val date = if (getBUBPDefParam(con) == 1) delDay else DateUtil.today
    try {
      log.debug("bubp4MRPArticlesQuery : " + bubp4MRPArticlesQuery)
      val paramList = suppNo :: stHierlfd :: delDay :: Nil
      val bubp4MRPArtList = _loadAndStayOpen(bubp4MRPArticlesQuery, paramList, con)
      val mrpArtMap = bubp4MRPArtList.groupBy(_.avg)
      mrpArtMap.contains(artList.avgWithSalesBundle) match {
        case true => {
          val newArtList = mrpArtMap(artList.avgWithSalesBundle)
          bubp = newArtList.groupBy(_.MRP_AKTIV_KZ).contains(1) match {
            case true  => newArtList.groupBy(_.MRP_AKTIV_KZ).get(1).get.head.BUBP
            case false => newArtList.minBy(_.MRP_ID).BUBP
          }
        }

        case false =>
        /**The article not found in list mrp tables so default value is taken*/
      }
    } catch {
      case sqle: SQLException => log.error("getSABUBP is failed: ", sqle)
      case e: Exception       => log.error("getSABUBP is failed: ", e)
    } // end of catch
    bubp
  }// end of getSABUBP
  

  /** To set BUBP for the given articles*/
  private def setMRP4ArtList(artList: ListBuffer[MRPBUBPVATGSTEntity], suppNo: Int, stHierlfd: Int, date: Date, con: Connection) {
    try {
      log.debug("setMrpKzQuery : " + setMrpKzQuery)
      _saveAndStayOpen("delete from zb_temp_calc_bubp ", Nil, con)
      _saveAndStayOpen(setMrpKzQuery, List(date), con)
      log.debug("mrp4MrpKz1ArtsQuery : " + mrp4MrpKz1ArtsQuery)
      val paramList4MRPKZ1 = suppNo :: stHierlfd :: Nil
      var mrpArtList = _loadAndStayOpen(mrp4MrpKz1ArtsQuery, paramList4MRPKZ1, con)
      /*val paramList4MRPKZ23 = suppNo :: stHierlfd :: date :: Nil
      mrpArtList =  mrpArtList :::(_loadAndStayOpen(mrp4MrpKz23ArtsQuery, paramList4MRPKZ23, con))*/

      //Defect ID : 37506 1EGT218081 - MRP & taxes - MRP indicator 2,3

      val paramList4MRPKZ234StHierLfd = suppNo :: stHierlfd :: date :: Nil
      val paramList4MRPKZ234VLHierLfd = suppNo :: RootApp.vl_HierLfd :: date :: Nil
      var mrp23WithStHierLfd = _loadAndStayOpen(mrp4MrpKz23ArtsQuery, paramList4MRPKZ234StHierLfd, con)
      val mrp23WithSLHierLfd = _loadAndStayOpen(mrp4MrpKz23ArtsQuery, paramList4MRPKZ234VLHierLfd, con)
      val artWithOnlySLHierLfd = mrp23WithSLHierLfd.groupBy(_.avg).keySet diff mrp23WithStHierLfd.groupBy(_.avg).keySet
      mrp23WithStHierLfd = mrp23WithStHierLfd ::: (mrp23WithSLHierLfd.groupBy(_.avg).filter(ele => artWithOnlySLHierLfd.contains(ele._1)).flatMap(_._2).toList)
      mrpArtList = mrpArtList ::: (mrp23WithStHierLfd)
      val mrpArtMap = mrpArtList.groupBy(_.avg)

      artList.foreach(ele => {
        (mrpArtMap.contains(ele.avgWithSalesBundle) match {
          case true => {
            val artList = mrpArtMap(ele.avgWithSalesBundle)
            ele.mrp = artList.groupBy(_.MRP_AKTIV_KZ).contains(1) match {
              case true  => artList.groupBy(_.MRP_AKTIV_KZ).get(1).get.head.MRP
              case false => artList.maxBy(_.MRP_ID).MRP
            }
          }
          case false =>
          /**The article not found in list mrp tables so default value is taken*/
        })
      })

    } catch {
      case e: Exception => {
        log.error("setMRP4ArtList is failed:", e)
      }
    }

  } // end of setMRP4ArtList
  /** To get import_sl value */
  def getImportSl(suppNo: Int, stHierLfd: Int, con: Connection): Int = {
    var getSupplierType: PreparedStatement = null
    var supplierType: Int = 0
    var rs: ResultSet = null
    try {
      getSupplierType = con.prepareStatement(suppType4VatQry)
      getSupplierType.setInt(1, suppNo)
      getSupplierType.setInt(2, stHierLfd)
      rs = getSupplierType.executeQuery()
      if (rs.next()) {
        supplierType = rs.getInt("import_sl")
      }

    } catch {
      case e: Exception => {
        log.error("getImportSL is failed:", e)
      }
    } finally {
      if (rs != null) rs.close()
      if (getSupplierType != null) getSupplierType.close()
    }
    supplierType
  }

  /** To set BUBP for the given articles*/
  private def setVAT4ArtList(artList: ListBuffer[MRPBUBPVATGSTEntity], suppNo: Int, stHierLfd: Int, date: Date, con: Connection) {

    var supplierType: Int = 0
    supplierType = getImportSl(suppNo, stHierLfd, con)
    supplierType match {
      case 1 => {
        val paramList = stHierLfd :: date :: date :: date :: Nil
        val vatArtList = _loadAndStayOpen(vatQry, paramList, con)
        val vatArtMap = vatArtList.groupBy(_.avg)
        artList.foreach(ele => {
          (vatArtMap.contains(ele.avgWithSalesBundle)) match {
            case true => {
              ele.vat = vatArtMap(ele.avgWithSalesBundle).head.VAT
              ele.EK_MWST = vatArtMap(ele.avgWithSalesBundle).head.EK_MWST
            }
            case false =>
            /**The article not found in list VAT tables so default value is taken*/
          }
        })

      }
      case _ => /*Set default value*/
    }
  } // end of setVat4ArtList

  //Day may be order or delivery day
  def getBUBPDefParam(con: Connection): Int = {
    var bubpDefParam: PreparedStatement = null
    var rs: ResultSet = null
    var bubpDefParamVal = 0
    try {
      // Date is delivery or order day
      var bubpDefParam = con.prepareStatement(defBUBPParamQuery)
      rs = bubpDefParam.executeQuery()
      if (rs.next) {
        bubpDefParamVal = rs.getInt("bubpDefParam")
      }
    } catch {
      case e: Exception => {
        log.error("getDsdOrdEntitiesByFilterParams is failed:", e)
      }
    } finally {
      if (rs != null) rs.close()
      if (bubpDefParam != null) bubpDefParam.close()
    }
    bubpDefParamVal
  }

  def setGSTExtraArtInfo(artList: ListBuffer[MRPBUBPVATGSTEntity], suppNo: Int, sId: Int, date: Date, con: Connection) = {
    var stmt: CallableStatement = null
    try {

      stmt = con.prepareCall("{  call tx900gst.GET_BUYING_GST(?, ?, ?, ?,?, ?, ?, ?,?, ?, ?, ?,?, ?, ?, ?,?,?,?,?)}")
      log.debug(" setGSTExtraArtInfo: procedure  call tx900gst.GET_BUYING_GST(?, ?, ?, ?,?, ?, ?, ?,?, ?, ?, ?,?, ?, ?, ?,?,?,?,?)} ")
      artList.foreach(ele => {

        /* set the input values */
        stmt.setInt(1, ele.artNr)
        stmt.setInt(2, suppNo)
        stmt.setInt(3, sId)
        stmt.setDate(4, DateUtil.toSqlDate(date))

        stmt.registerOutParameter(5, java.sql.Types.INTEGER)
        stmt.registerOutParameter(6, java.sql.Types.DECIMAL)
        stmt.registerOutParameter(7, java.sql.Types.INTEGER)
        stmt.registerOutParameter(8, java.sql.Types.DECIMAL)
        stmt.registerOutParameter(9, java.sql.Types.INTEGER)
        stmt.registerOutParameter(10, java.sql.Types.DECIMAL)
        stmt.registerOutParameter(11, java.sql.Types.INTEGER)
        stmt.registerOutParameter(12, java.sql.Types.DECIMAL)
        stmt.registerOutParameter(13, java.sql.Types.INTEGER)
        stmt.registerOutParameter(14, java.sql.Types.INTEGER)
        stmt.registerOutParameter(15, java.sql.Types.INTEGER)
        stmt.registerOutParameter(16, java.sql.Types.INTEGER)
        stmt.registerOutParameter(17, java.sql.Types.INTEGER)
        stmt.registerOutParameter(18, java.sql.Types.INTEGER)
        stmt.registerOutParameter(19, java.sql.Types.VARCHAR)
        stmt.registerOutParameter(20, java.sql.Types.VARCHAR)

        /* Execute the procedure call */
        stmt.execute();

        val hsn = stmt.getString(18)
        val cgstPer = stmt.getFloat(6)
        val sgstPer = stmt.getFloat(8)
        val igstPer = stmt.getFloat(10)
        val cessPer = stmt.getFloat(12)
        if (hsn != null) ele.hsn = hsn
        ele.cGST = cgstPer
        ele.sGST = sgstPer
        ele.iGST = igstPer
        ele.cess = cessPer
      }) // end of loop 
    } catch {
      case sqlE: SQLException => {
        log.error("setGSTExtraArtInfo() failed:", sqlE)
        throw sqlE
      }
      case e: Exception => {
        log.error("setGSTExtraArtInfo() failed:", e)
        throw e
      }
    } finally {
      if (stmt != null) stmt.close()

    } //end of finally
  } // end of setGSTExtraArtInfo  

  /**
   * This method is to fetch vk_gebi_nr based on article AVG.
   */
  def getVkGebiNr(artNr: Int, varNr: Int, gebiNr: Int, date: Date, con: Connection) = {
    log.debug("getVkGebiNr called..")
    var pStmt: CallableStatement = null
    var rs: java.sql.ResultSet = null
    var vkGebiNr: Int = 0
    try {
      pStmt = con.prepareCall("{? = call zb300k01.get_vk_gebi_nr( ? , ? , ? ,? )}")
      pStmt.registerOutParameter(1, java.sql.Types.VARCHAR)
      pStmt.setInt(2, artNr)
      pStmt.setInt(3, varNr)
      pStmt.setInt(4, gebiNr)
      pStmt.setDate(5, DateUtil.toSqlDate(date))
      pStmt.execute()
      vkGebiNr = pStmt.getInt(1)
    } catch {
      case sqlE: SQLException => {
        log.error("getVkGebiNr()  failed:", sqlE)
      }
    } finally {
      if (pStmt != null) pStmt.close()
      if (rs != null) rs.close()
    }
    vkGebiNr
  }

  /**To Get MRP_KZ flag for articles*/
  val setMrpKzQuery = """
    insert all into  zb_temp_calc_bubp
        select ma.art_nr
            ,tmp.var 
            ,tmp.gebi_nr  ---- lief_nr is used as gebi_nr
            ,ma.mrp_kz    ---- stgrp_eur is used as MRP_KZ         
            ,ma.gueltig_ab
            ,ma.gueltig_bis
      from  MA_NWW_WW_DAT ma ,zb_temp_artvargebi tmp
        where 1               = 1   
        and ma.art_nr       = tmp.art_nr
        and trunc(?) between ma.gueltig_ab and ma.gueltig_bis
    
    """

  /**
   * TO get bubp price
   */
  val defBUBPParamQuery = """
              SELECT to_number( text )  as bubpDefParam
                FROM li_text
               WHERE module  = 'LM501F11'
                 AND arg1    = 'DEFAULT_BUBP'
                 AND lang_id = 'GER'
                 AND ROWNUM  = 1
              """
  /**To fetch  MRP for MRP_KZ = 1   */
  val mrp4MrpKz1ArtsQuery = """
  select a.art_nr, a.var, a.lief_nr gebi_nr,  mrp_id, MRP_AKTIV_KZ, a.stgrp_eur MRP_KZ, mrp, null bubp,null vat,null EK_MWST
      from  zb_temp_calc_bubp a  ,MA_HIER_MRP_AKTIV b
        where 1=1
          and a.art_nr=b.art_nr
          and a.var = b.var
          and a.lief_nr = b.vk_gebi_nr     ---- lief_nr is used as vk_gebi_nr 
          and b.lief_nr = ?
          and b.hier_lfd = ?
          and a.stgrp_eur in  (1) -- stgrp_eur is used as MRP_KZ
           ORDER BY  a.art_nr ,a.var, a.lief_nr
          
          """

  /**To fetch  MRP for MRP_KZ is 2,3 articles */
  val mrp4MrpKz23ArtsQuery = """
   select  a.art_nr, a.var, a.lief_nr gebi_nr, a.stgrp_eur MRP_KZ,0 MRP_ID,  0 MRP_AKTIV_KZ, le_mrp MRP ,null bubp,null vat,null EK_MWST
          from zb_temp_calc_bubp a, MA_NWW_HIER_KALK_DAT b
            where 1=1
                and a.art_nr=b.art_nr
                and a.var = b.var
                and a.lief_nr = b.vk_gebi_nr ---- lief_nr is used as vk_gebi_nr 
                and b.lief_nr = ?
                and b.hier_lfd = ?
                and a.stgrp_eur in  (2,3) -- stgrp_eur is used as MRP_KZ 
                and trunc(?) between b.gueltig_ab and b.gueltig_bis
                ORDER BY  b.art_nr ,b.var          
          """

  /**
   * TO get bubp price
   */
  val bubp4MRPArticlesQuery = """
					select avg.art_nr, avg.var, avg.gebi_nr, mrp_aktiv_kz,mrp_id,ek_preis bubp, 0 mrp_kz, null mrp, null vat,null EK_MWST
              from MA_HIER_MRP_MASTER_VIEW bubp, ZB_TEMP_ARTVARGEBI avg
              where 1=1
                  and bubp.art_nr = avg.art_nr
                  and bubp.var = avg.var
                  and bubp.vk_gebi_nr = avg.gebi_nr
                  and bubp.lief_nr = ?
                  and bubp.hier_lfd = ?
                  and  trunc(?) between bubp.gueltig_ab and bubp.gueltig_bis
					"""
  val suppType4VatQry = """select import_sl from li_bkz_allg where lief_nr=? and hier_lfd=?
"""

  val dcHierLfdQury = "select hier_lfd_dc from LI_HIER_KOND_PFL_REST_DAT  where lief_nr=?"
  val sidQuery = "select bkz from rt_bkz2 where hier_lfd=?"

  val vatQry = """select avg.art_nr, avg.var, avg.gebi_nr gebi_nr,  null mrp_id, null MRP_AKTIV_KZ,
 null MRP_KZ, null mrp, null bubp, b.ststz vat ,NVL(a.ek_mwst, x.ek_mwst) EK_MWST 
--from MA_HIER_MWST_WW_DAT_VIEW a, rt_mwst b ,zb_temp_artvargebi avg 
from MA_HIER_MWST_DAT a, rt_mwst b ,zb_temp_artvargebi avg ,ma_ww_dat x
where a.art_nr = avg.art_nr 
and x.art_nr  =a.art_nr
and a.hier_lfd = ? 
and a.ek_mwst = b.mwst 
and trunc(?) between trunc(a.gueltig_ab) and trunc(a.gueltig_bis)
and trunc(?) between trunc(b.gueltig_ab) and trunc(b.gueltig_bis) 
and trunc(?) between trunc(x.gueltig_ab) and trunc(x.gueltig_bis) 
"""
  
}

case class MRPBUBPVATEntity(artNr: Int,
                            varNr: Int,
                            gebiNr: Int, // represents sales bundle number, need to comapre with same.
                            MRP_KZ: Int,
                            MRP_AKTIV_KZ: Int,
                            MRP_ID: Int,
                            BUBP: Float,
                            MRP: Float,
                            VAT: Float,
                            EK_MWST: Int) {
  val avg = ArtVarGeb(artNr, varNr, gebiNr)

}