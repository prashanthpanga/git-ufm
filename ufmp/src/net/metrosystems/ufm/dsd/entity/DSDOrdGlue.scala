package net.metrosystems.ufm.dsd.entity

import java.sql.ResultSet
import net.metrosystems.base.persistence.DBGlue
import net.metrosystems.base.util.UFMLogger.log
import java.sql.SQLException
import net.metrosystems.base.web.RootApp
import net.metrosystems.ufm.common.calc.ArtVarGeb
import net.metrosystems.ufm.common.masterdata.ArticleInfoEntity
import scala.collection.mutable.ListBuffer
import net.metrosystems.ufm.common.util.UFMUtils
import scala.collection.mutable.HashMap
import java.sql.{ PreparedStatement, CallableStatement, Connection }
import java.util.Date
import net.metrosystems.base.util.DateUtil
import net.metrosystems.base.util.StateChangeType
import net.metrosystems.base.web.RootAppConstants
import net.metrosystems.ufm.common.util.ArticleAdditionalInfoUtil
import net.metrosystems.ufm.common.util.MRPUtils
import net.metrosystems.ufm.common.util.UFMUtils

@serializable
class DSDOrdGlue(filterEnty: DSDOrdSelFilterEntity) extends DBGlue[DSDOrdEntity] {

  log.debug("call Dsd order Glue")
  
  def defaultMapping = (rs: ResultSet) => {val entity = DSDOrdEntity(rs.getInt("artNo"),
    rs.getString("art_bez"),
    rs.getInt("varNo"),
    rs.getInt("gebiNr"),
    rs.getInt("subSys"),
    rs.getInt("moq"),
    rs.getFloat("price"),
    rs.getFloat("ordQty"),
    rs.getInt("projArtId"),
    rs.getLong("ordNo"),
    rs.getString("ordStatus"),
    rs.getInt("ord_tid"),
    false,
    0.0f)
    entity.mrp = rs.getFloat("MRP")
    entity.vat = rs.getFloat("vat")
    entity}

  def load(id: Int) = _load("", List(id)).head
  def save(entitiy: DSDOrdEntity) = {}
  def update(entity: DSDOrdEntity) = {}
  def loadAll = _load("", Nil)

  val curdGule = new DSDOrdInsUpdGlue()
  val vlHierLfd = RootApp.vl_HierLfd

  def filterEntity = filterEnty
  
  /**
   * To get the DSD order entities(Article Entities, Order entities)
   * @To Do
   */

  var suppNo = if (filterEnty.supNo != null && !filterEnty.supNo.trim.equals("")) filterEnty.supNo.toInt else 0

  def getDsdOrdEntities(): ListBuffer[DSDOrdEntity] = {
    val con = RootApp.datasource.getConnection()
    var dsdOrdEntities = ListBuffer[DSDOrdEntity]()
    var isExistOrdNo: Boolean = false

    try {
      con.setAutoCommit(false)
      //Note:Don't change the order calls
      log.debug("Start getMDArticleList ...Call")
      var mdResult = getMDArticleList()
      log.debug("End getMDArticleList ...Call")

      /** setting the eksg id */
      log.debug("Start set EksgId ...Call")
      if (mdResult.size > 0) filterEnty.puarId_=(getEksgId(con))
      log.debug("End set EksgId ...  Call")

      /**Get orders based on order no or filter input conditions*/
      dsdOrdEntities = if (filterEnty.orderNo != null && !filterEnty.orderNo.trim.equals("")) { isExistOrdNo = true; getDsdOrdersByOrdNo() } else getDsdOrdersByFilterParameters()

      /**Check weather given order no contains data or not*/
      if (isExistOrdNo && dsdOrdEntities.isEmpty) dsdOrdEntities

      else {
        dsdOrdEntities.isEmpty match {
          case true => {
            /**Filtered article based on the  artNo */
            if (mdResult.size > 0 && filterEnty.artNos != null && !filterEnty.artNos.equals("")) {
              mdResult = getArtBsdOnArtNoSearchOnMD(UFMUtils.doSplit(filterEnty.artNos), mdResult)
            }
            /**Filtered article based on the  artNo */
            if (mdResult.size > 0 && filterEnty.subsysNos != null && !filterEnty.subsysNos.equals("")) {
              mdResult = getArtBsdOnSubsysNoSearchOnMD(UFMUtils.doSplit(filterEnty.subsysNos),mdResult)
            }
            
            
            /**Filtered article based on the  artDesc */
            if (mdResult.size > 0 && filterEnty.artDesc != null && !filterEnty.artDesc.equals("")) {
              mdResult = getArtBsdOnArtDescSearchOnMD(filterEnty.artDesc, mdResult)
            }
            dsdOrdEntities = transformEntityandSetPrice(mdResult, con)
			if (!dsdOrdEntities.isEmpty) setArtAdditionalInfo(dsdOrdEntities, mdResult, con)
          }
          case false => {
             /**Set article additional information */
            if (!dsdOrdEntities.isEmpty) setArtAdditionalInfo(dsdOrdEntities, mdResult, con)
            /**Filtered article based on the  artNo */
            if (filterEnty.artNos != null && !filterEnty.artNos.equals("")) {
              dsdOrdEntities = getArtBsdOnArtNoSearch(UFMUtils.doSplit(filterEnty.artNos), dsdOrdEntities)
            }
                        
            /**Filtered article based on the  artNo */
            if (filterEnty.subsysNos != null && !filterEnty.subsysNos.equals("")) {
              dsdOrdEntities = getArtBsdOnSubsysNoSearch(UFMUtils.doSplit(filterEnty.subsysNos),dsdOrdEntities)
            }
            
            /**Filtered article based on the  artDesc */
            if (filterEnty.artDesc != null && !filterEnty.artDesc.equals("")) {
              dsdOrdEntities = getArtBsdOnArtDescSearch(filterEnty.artDesc, dsdOrdEntities)
            }
            // set MMSBubp for price deviation check UFM-20
            if(dsdOrdEntities.size > 0) setOnlyPrice(dsdOrdEntities, con)
          }
        }

	      if (dsdOrdEntities.size > 0) {
	    	  /** set the moq and factor for the article and supplier combination at supplier level */
	    	  log.debug("Start setSuppMOQAndFactor ...Call")
	    	  setSuppMOQAndFactor(dsdOrdEntities, con)
	    	  log.debug("After setSuppMOQAndFactor ...Call")
	    	  
	    	  setStoreStock(dsdOrdEntities, con)
	      }
	      
      }

		/*1EGT151323 - ES MCC UFM Online article description*/
		ArticleAdditionalInfoUtil.setDSDArtAddlInfo(dsdOrdEntities,filterEnty.delDay, con)
  
      
      con.commit()
    } catch {
      case sqlE: SQLException => {
        log.error("getDsdOrdEntities is failed:" ,sqlE)
      }
      case th: Throwable => {
        log.error("getDsdOrdEntities is failed:" , th)
      }
      case e: Exception => {
        log.error("getDsdOrdEntities is failed:" ,e)
      }
    } finally {
      if (con != null) con.close()
    }

    dsdOrdEntities
  } //end of getDsdOrdEntities

  /** This call using in refresh operation and get past data of DSD Ord entities*/
  def getDsdOrdEntitiesByFilterParams(): ListBuffer[DSDOrdEntity] = {
    val con = RootApp.datasource.getConnection()
    var dbDsdEntities = ListBuffer[DSDOrdEntity]()
    log.debug("DsdOrdEntities called with filter params...")
    try {
      con.setAutoCommit(false)
      //Note:Don't change the calls order 
      log.debug("Start getMDArticleList ...Call")
      var mdResult = getMDArticleList()
      log.debug("End getMDArticleList ...Call")

      /** setting the eksg id */
      log.debug("Start set EksgId ...Call")
      if (mdResult.size > 0) filterEnty.puarId_=(getEksgId(con))
      log.debug("End set EksgId ...  Call")

      /**Get orders based on order no or filter input conditions*/
      dbDsdEntities = if (filterEnty.orderNo != null && !filterEnty.orderNo.trim.equals("")) getDsdOrdersByOrdNo() else getDsdOrdersByFilterParameters()

      if (!dbDsdEntities.isEmpty) {
        /** set the Article description*/
        log.debug("Start setArtAdditionalInfo ...Call")
        setArtAdditionalInfo(dbDsdEntities, mdResult, con)
        log.debug("After setArtAdditionalInfo ...Call")

        /** set the moq and factor for the article and supplier combination at supplier level */
        log.debug("Start setSuppMOQAndFactor ...Call")
        setSuppMOQAndFactor(dbDsdEntities, con)
        log.debug("After setSuppMOQAndFactor ...Call")
        
        setStoreStock(dbDsdEntities, con)

        /**Filtered article based on the  artNo */
        if (filterEnty.artNos != null && !filterEnty.artNos.equals("")) {
          dbDsdEntities = getArtBsdOnArtNoSearch(UFMUtils.doSplit(filterEnty.artNos), dbDsdEntities)
        }
        
        /**Filtered article based on the  artNo */
        if (filterEnty.subsysNos != null && !filterEnty.subsysNos.equals("")) {
          dbDsdEntities = getArtBsdOnSubsysNoSearch(UFMUtils.doSplit(filterEnty.subsysNos), dbDsdEntities)
        }

        /**Filtered article based on the  artDesc */
        if (filterEnty.artDesc != null && !filterEnty.artDesc.equals("")) {
          dbDsdEntities = getArtBsdOnArtDescSearch(filterEnty.artDesc, dbDsdEntities)
        }
      }
      con.commit()

    } catch {
      case sqlE: SQLException => {
        log.error("getDsdOrdEntitiesByFilterParams is failed:" ,sqlE)
      }
      case th: Throwable => {
        log.error("getDsdOrdEntitiesByFilterParams is failed:" , th)
      }
      case e: Exception => {
        log.error("getDsdOrdEntitiesByFilterParams is failed:" ,e)
      }
    } finally {
      if (con != null) con.close()
    }

    dbDsdEntities
  } //end of getDsdOrdEntitiesByFilterParams

  /**get article list from In memory */
  def getMDArticleList() = {
    /** Get the In Memory Article Information */
    var mdArtList = ListBuffer[ArticleInfoEntity]()
    try {
      
      mdArtList = ListBuffer().++=((filterEnty.delDay == null || DateUtil.isPastDate(filterEnty.delDay)) match  {
        /*incase of history date it no need to pass del day as parameter , else  pass del day as parameter */
         case true => (RootApp.proxyMD.getArticleInfoMap().values.toList).filter(_.eksg == filterEnty.puar)
         case _    => (RootApp.proxyMD.getArticleInfoMap(filterEnty.delDay).values.toList).filter(_.eksg == filterEnty.puar)
       })
      
      log.debug("Start setStoreHierLfd ...")
      setStoreHierLfd()
      log.debug("After setStoreHierLfd ...")
    } catch {
      case e: Exception => {
        log.debug(" In Memory Article  Failed:" , e)
        throw new Exception("  In memory data not loaded.Please contact Administrator...")
      }
    }
    log.debug(" In Memory Article  size:" + mdArtList.size)
    mdArtList
  } //end of getMDArticleList

  /**Get orders based on order no */
  def getDsdOrdersByOrdNo(): ListBuffer[DSDOrdEntity] = {
    log.info("getDsdOrders using orderno:" + filterEnty.orderNo)
    val qryForOrders = qryForDsdOrdHead + filterEnty.getOrdWhereClause() + qryForDSDProjID
    log.debug("getDsdOrders using orderno:" + qryForOrders)
    val result = ListBuffer[DSDOrdEntity]().++=(_load(qryForOrders, Nil))
    result
  } //end of getDsdOrdersByOrdNo

  /**Get orders based on filter conditions */
  def getDsdOrdersByFilterParameters(): ListBuffer[DSDOrdEntity] = {
    log.debug("getDsdOrders using filter parameters...")
    val qryForOrders = qryForDsdOrdHead + filterEnty.getWhereClause() + qryForDsdOrdStatus + qryForDSDProjID
    log.debug("getDsdOrders using filter parameters:" + qryForOrders)
    val result = ListBuffer[DSDOrdEntity]().++=(_load((qryForOrders), Nil))
    result
  } //end of getDsdOrdersByFilterParameters

  def transformEntityandSetPrice(artResult: ListBuffer[ArticleInfoEntity], con: Connection) = {
    var result = ListBuffer[DSDOrdEntity]()
    /** Filtered artikels based on the  supplier Number*/
    val mdResult = applySupplierFilter(artResult, suppNo, con)
    /**convert the Article info to DSD entity*/
    if (mdResult.size > 0) result = mdResult.map(
    	ele => DSDOrdEntity(ele.artno, ele.articleDescription, ele.varno, ele.gbno, ele.subSysNr, 0, 0, 0, ele.projektartikelId, 0, "", 0, false, 0 ))
    	/** setting the BUBP price for the order entity*/
    log.debug("Start setBUBP ...Call")
    /** considerMRP parameter is true then set MRP, BUBP, VAT value and display BUBP and MRP in the screen otherwise set only BUBP from MD*/
    if (result.size > 0 && RootApp.considerMRP) {
      /** set VK gebi nr for the article to fetch store specific  BUBP, MRP & VAT values*/
      val artDcStInfoMap = RootApp.proxyMD.getArtDCStoreInfoMap(filterEnty.delDay)
      val artDcStResultMap = artDcStInfoMap.filter(ele => (ele.projStatus.equalsIgnoreCase("IWO") && ele.bkCode <= 2
        && (filterEntity.delDay.compareTo(ele.fromDt) >= 0 && filterEntity.delDay.compareTo(ele.toDt) <= 0))).groupBy(_.avg)
      log.info("In-memory article dc store relation artDcStResultMap size :" + artDcStResultMap.size)
      result.foreach(ele => {
          artDcStResultMap.contains(ele.avg) match {
          case true => ele.vkGebiNr = artDcStResultMap(ele.avg).head.vkBdlNr
          case false =>
            val vkGebiNr = getVkGebiNr(ele.artNr, ele.varNr, ele.gebiNr, filterEntity.delDay, con)
            ele.vkGebiNr = if (vkGebiNr != 0) vkGebiNr else ele.gebiNr
        }
      })
      //new MRPUtils().setMRPBUBPVAT4ArtList(result, suppNo, filterEnty.stHierLfd, filterEnty.sid, filterEnty.delDay, true, con)
    new MRPUtils().setDSDORDMRPBUBPVATGST4ArtList(result, suppNo, filterEnty.stHierLfd, filterEnty.sid, filterEnty.delDay, true, con)
    }
    else if(result.size > 0) setBUBP(result, con)
    log.debug("End setBUBP ...  Call")

    result
  } //end of transformEntityandSetPrice

  def setOnlyPrice(artResult: ListBuffer[DSDOrdEntity], con: Connection) = {
    /** setting the BUBP price for the order entity*/
    log.debug("Start setBUBP ...Call")
    /** considerMRP parameter is true then set MRP, BUBP, VAT value and display BUBP and MRP in the screen otherwise set only BUBP from MD*/
    if (artResult.size > 0 && RootApp.considerMRP) {
      /** set VK gebi nr for the article to fetch store specific  BUBP, MRP & VAT values*/
      val artDcStInfoMap = RootApp.proxyMD.getArtDCStoreInfoMap(filterEnty.delDay)
      val artDcStResultMap = artDcStInfoMap.filter(ele => (ele.projStatus.equalsIgnoreCase("IWO") && ele.bkCode <= 2
        && (filterEntity.delDay.compareTo(ele.fromDt) >= 0 && filterEntity.delDay.compareTo(ele.toDt) <= 0))).groupBy(_.avg)
      log.info("In-memory article dc store relation artDcStResultMap size :" + artDcStResultMap.size)
      artResult.foreach(ele => {
        artDcStResultMap.contains(ele.avg) match {
          case true => ele.vkGebiNr = artDcStResultMap(ele.avg).head.vkBdlNr
          case false =>
            val vkGebiNr = getVkGebiNr(ele.artNr, ele.varNr, ele.gebiNr, filterEntity.delDay, con)
            ele.vkGebiNr = if (vkGebiNr != 0) vkGebiNr else ele.gebiNr
        }
      })
      //new MRPUtils().setMRPBUBPVAT4ArtList(result, suppNo, filterEnty.stHierLfd, filterEnty.sid, filterEnty.delDay, true, con)
      new MRPUtils().setDSDORDMRPBUBPVATGST4ArtList(artResult, suppNo, filterEnty.stHierLfd, filterEnty.sid, filterEnty.delDay, true, con, true)
    } else if (artResult.size > 0) setBUBP(artResult, con, true)
    log.debug("End setBUBP ...  Call")

    artResult
  } //end of transformEntityandSetPrice

  def addMissingDsdArticles(dsdDbLb: ListBuffer[DSDOrdEntity], con: Connection, pushDsdFromSA: Boolean= false, isFromUpload:Boolean=false): ListBuffer[DSDOrdEntity] = {
    var dsdOrdEntities = ListBuffer[DSDOrdEntity]()
    var tempDsdEntities = ListBuffer[DSDOrdEntity]()
    var retResult = 1

    try {
      var mdLb = getMDArticleList()
      if (mdLb.size > 0) tempDsdEntities = transformEntityandSetPrice(mdLb, con)
      log.debug("saved articles in data base :" + dsdDbLb)

      pushDsdFromSA match {
        case true => { // push to dsd case 
      dsdDbLb.foreach(dbEle => {
        //tempDsdEntities = tempDsdEntities.filter(_.avg != dbEle.avg)
        tempDsdEntities.foreach(mdEle => {
          if (dbEle.avg == mdEle.avg) {
            dbEle.price_=(mdEle.price) // setting the latest BUBP price ( IM21351617 )
            tempDsdEntities.-=(mdEle) // removing  md article 
            tempDsdEntities.+=(dbEle) //adding  db article  by setting the latest  bubp price
          }
        })
      })
        }

        case _ => { // from dsd process
          if (isFromUpload) {
            dsdDbLb.foreach(dbEle => {
              //tempDsdEntities = tempDsdEntities.filter(_.avg != dbEle.avg)
              tempDsdEntities.foreach(mdEle => {
                if (dbEle.avg == mdEle.avg) {
                  if(dbEle.price != 0) (mdEle.price_=(dbEle.price))
                  if(dbEle.ordQty != null && dbEle.ordQty != 0) (mdEle.ordQty_=(dbEle.ordQty))// setting the latest BUBP price ( IM21351617 )
                  //tempDsdEntities.-=(mdEle) // removing  md article 
                  //tempDsdEntities.+=(dbEle) //adding  db article  by setting the latest  bubp price
                }
              })
            })
          } else {
          dsdDbLb.foreach(dbEle => {
        tempDsdEntities = tempDsdEntities.filter(_.avg != dbEle.avg)
      })}

        }
      } 
      
      log.debug("Remaining valid articles :" + tempDsdEntities)
    } catch {
      case sqlE: SQLException => {
        log.error("addMissingDsdArticles operation is failed:" ,sqlE)
        throw sqlE
      }
      case e: Exception => {
        log.error("addMissingDsdArticles operation is failed:" ,e)
        throw e
      }
    }
    tempDsdEntities
  } //end of addMissingDsdArticles

  /**get article list from In memory , set article description and tid*/
  def setArtAdditionalInfo(dsdDbLb: ListBuffer[DSDOrdEntity], mdLb: ListBuffer[ArticleInfoEntity], con: Connection) = {
    /** Get the In Memory Article Information */
    try {
      log.debug("Start setArticleInfo ...")
      setArticleInfo(dsdDbLb, mdLb, con)
      log.debug("After setArticleInfo ...")
      /**set order no and tid in filter entity*/
      setOrdNoAndTid(dsdDbLb.head)
    } catch {
      case sqlE: SQLException => {
        log.error("setArtAdditionalInfo is failed:" ,sqlE)
        throw sqlE
      }
      case e: Exception => {
        log.error("setArtAdditionalInfo is failed:" ,e)
        throw e
      }
    }
    if (dsdDbLb.size > mdLb.size) log.warn("Data base contains more articles then In memory artilces")
  } //end of setArtAdditionalInfo

  /**
   * To add the supplier entities to the filtered
   * artikel entities
   */
  def applySupplierFilter(artLi: ListBuffer[ArticleInfoEntity], suppNo: Int, con: Connection): ListBuffer[ArticleInfoEntity] = {
    var result = ListBuffer[ArticleInfoEntity]()

	var prstDelete = con.prepareStatement("delete from ZB_TEMP_ARTVARGEBI")
    var prstIns = con.prepareStatement("insert into ZB_TEMP_ARTVARGEBI (art_nr,var ,gebi_nr ) values( ?,?,? )")
    var prstTempIns: PreparedStatement = null
    var prst: PreparedStatement = null

    try {
		prstDelete.execute()
      /** Inserting filtered articles into temp table and joining with the article supplier master data tables */
      artLi.foreach(art => {
        prstIns.setInt(1, art.artno)
        prstIns.setInt(2, art.varno)
        prstIns.setInt(3, art.gbno)
        prstIns.addBatch()
      }) //end of foreach

      log.debug("Start  executeBatch for ZB_TEMP_ARTVARGEBI...Call=>" + System.currentTimeMillis())
      prstIns.executeBatch() // insert  art var gebi into  temp table ZB_TEMP_ARTVARGEBI
      log.debug("End  executeBatch for  ZB_TEMP_ARTVARGEBI ...Call=>" + System.currentTimeMillis())

      /** Insert supplier info  data into temp table "zb_temp_artvargebi_supp" from ma_hier_var_gebi_lief_dat table for the filtered articles.*/
      val tempInsQry = getTempArtVarGebiSuppQuery() + getTempAVGSuppQryWhereClause(suppNo)
      prstTempIns = con.prepareStatement(tempInsQry)
      log.debug("getTempArtVarGebiSuppQuery() :" + tempInsQry)

      log.debug("Start  tempArtVarGebiSuppQuery...Call=>" + System.currentTimeMillis())
      prstTempIns.execute()
      log.debug("End  tempArtVarGebiSuppQuery...  Call=>" + System.currentTimeMillis())

      /** Prepare the artikel and supplier query by taking the selected input */
      val artSuppQuery = getArtSuppActQryHead() + getArtSuppQryHeadWhereClause(suppNo)

      //val artSuppQuery = getArtSuppQryHead() + getArtSuppQryHeadWhereClause(suppNo)

      log.debug("Query for Article  Supplier from master tables Info:" + artSuppQuery)
      val prst = con.prepareStatement(artSuppQuery.toString())

      log.debug("Start  artSuppQuery ...Call=>" + System.currentTimeMillis())
      prst.setInt(1, filterEnty.stHierLfd)
      val rs = prst.executeQuery()
      log.debug("End  artSuppQuery ...  Call=>" + System.currentTimeMillis())

      while (rs.next()) {
        //DSD entities 
        var artNr = rs.getInt("artNr")
        var varNr = rs.getInt("varNr")
        var gebiNr = rs.getInt("gebiNr")

        result.appendAll(artLi.filter(_.avg == ArtVarGeb(artNr, varNr, gebiNr)))

      } //end of while

      if (rs != null) rs.close()

    } catch {
      case sqlE: SQLException => {
        log.error("getArtSuppList for a given filter criteria is failed:" ,sqlE)
        throw sqlE
      }
      case e: Exception => {
        log.error("getArtSuppList for a given filter criteria is failed:" ,e)
        throw e
      }
    } finally {
      if (prstTempIns != null) prstTempIns.close()
      if (prstIns != null) prstIns.close()
      if (prst != null) prst.close()
    } //end of try

    result
  } //end of applySupplierFilter

  /** set the article information like article desc from "In Memory Data" */
  def setArticleInfo(lbOrders: ListBuffer[DSDOrdEntity], artMD: ListBuffer[ArticleInfoEntity], con: Connection): Unit = {
    var prst: PreparedStatement = null
    var rs: java.sql.ResultSet = null

    lbOrders.foreach(dsdEle => {
      val ele = artMD.filter(_.avg == dsdEle.avg)
      if (!ele.isEmpty) {
        dsdEle.artDesc_=(ele.head.articleDescription)
        dsdEle.sgNr_=(ele.head.sgNr.toString)
        dsdEle.sortText_=(ele.head.sortText)
        dsdEle.sizeText_=(ele.head.sizeText)
        dsdEle.cbb_=(ele.head.cntBundle)
      } else {
        try {
          prst = con.prepareStatement(artInfoQry.toString())
          prst.setInt(1, dsdEle.artNr)
          prst.setInt(2, dsdEle.varNr)
          prst.setInt(3, dsdEle.gebiNr)
          prst.setDate(4, DateUtil.toSqlDate(filterEnty.delDay))
          prst.setDate(5, DateUtil.toSqlDate(filterEnty.delDay))
          prst.setDate(6, DateUtil.toSqlDate(filterEnty.delDay))
          rs = prst.executeQuery()
          while (rs.next()) {
            val artDesc = rs.getString("artDesc")
            dsdEle.artDesc_=(artDesc)
            val sgNr = rs.getString("sgNr")
            dsdEle.sgNr_=(if (sgNr != null) sgNr else null)
            val content_bundle = rs.getInt("content_bundle")
            val sorttext = rs.getString("sorttext")
            val sizetext = rs.getString("sizetext")
            val promotion = rs.getString("promotion")
            dsdEle.cbb_=(content_bundle)
            dsdEle.sortText_=(sorttext)
            dsdEle.sizeText_=(sizetext)
            dsdEle.promotion_=(promotion)
          } // end of while loop

        } catch {
          case sqlE: SQLException => {
            log.error("setArticleInfo  failed:" ,sqlE)
            throw sqlE
          }
          case e: Exception => {
            log.error("setArticleInfo  failed:" ,e)
            throw e
          }
        } finally {
          if (prst != null) prst.close()
          if (rs != null) rs.close()
        } //end of try
      } // end of else 
    }) // end of dsd order list loop
  } // end  setArticleInfo

  /**
   * set supplier  MOQ and FACTOR for each  article
   */
  def setSuppMOQAndFactor(lbOrders: ListBuffer[DSDOrdEntity], con: Connection) = {
	  val pStmt = con.prepareStatement(artSuppMOQFactorQuery)
			  var rs: java.sql.ResultSet = null
			  try {
				  log.debug("artSuppMOQFactorQuery:" + artSuppMOQFactorQuery)
				  lbOrders.foreach(ele => {
					  /** set the input values */
					  pStmt.setInt(1, ele.artNr)
					  pStmt.setInt(2, ele.varNr)
					  pStmt.setInt(3, ele.gebiNr)
					  pStmt.setInt(4, suppNo)
					  rs = pStmt.executeQuery()
					  var moq = 1f; var suppFactor = false;
					if(rs.next()) {
						  moq = rs.getFloat("moq")
								  suppFactor = if (rs.getInt("isMultiple") == 0) false else true
					  } //end of while	
					  ele.moq = moq
							  ele.factor = suppFactor
				  }) // end of order loop
			  } catch {
			  case sqlE: SQLException => {
				  log.error("setSuppMOQAndFactor()  failed:" ,sqlE)
				  //throw sqlE
			  }
			  case e: Exception => {
				  log.error("setSuppMOQAndFactor()  failed:" ,e)
				  //throw e
			  }
			  } finally {
				  if (pStmt != null) pStmt.close()
				  if (rs != null) rs.close()
			  } //end of finally
  } // end of setSuppMOQAndFactor
  
  /**
   * Set store stock each article
   */
  def setStoreStock(orders: ListBuffer[DSDOrdEntity], con: Connection) = {
  	
    var rs: java.sql.ResultSet = null
    val avgsStringParams =  orders
    	.map(o => "(?, ?, ?)")
    	.reduce((a:String, b:String) => a + ", " + b)
    val storeHierLfd = filterEnty.stHierLfd
    var paramIndex: Int = 3
    
    val sockQuery = STORE_STOCKS_FOR_HIER_LFD + "(" + avgsStringParams + ")"
    val pStmt = con.prepareStatement(sockQuery)
    
    var avgStocks = new HashMap[(Int, Int, Int), Float]
    
    try {
    	log.debug("storeStockQuery:" + sockQuery)
    	log.debug("storeStockQuery params:" + storeHierLfd + " " + 
   			orders.map(o => "(" + o.artNr + "," + o.varNr + "," + o.gebiNr +")").reduce((a:String, b:String) => a + ", " + b))

		pStmt.setInt(1, storeHierLfd)
		pStmt.setInt(2, storeHierLfd)
		pStmt.setInt(3, storeHierLfd)
		orders.foreach(order => {
			pStmt.setInt((paramIndex + 1), order.artNr)
			pStmt.setInt((paramIndex + 2), order.varNr)
			pStmt.setInt((paramIndex + 3), order.gebiNr)
			paramIndex = paramIndex + 3
		})
		
        
        val rs = pStmt.executeQuery()
        var avg: (Int, Int, Int) = null
        
        while (rs.next()) {
        	avg = (rs.getInt("art"), rs.getInt("var"), rs.getInt("gebi")) 
        	avgStocks.put(avg, rs.getFloat("openStock"))
        }	
      
        orders.foreach(order => {
        	order.storeStock = avgStocks.get((order.artNr, order.varNr, order.gebiNr)).getOrElse(0f)
        }) 
    } catch {
    	case sqlE: SQLException => {
    		log.error("setStoreStock()  failed:" ,sqlE)
    	}
        case e: Exception => {
        	log.error("setStoreStock()  failed:" ,e)
        }
    }
  }

  /**
   * set BUBP price
   */
  def setBUBP(lbOrders: ListBuffer[DSDOrdEntity], con: Connection, onlyMMSBubp:Boolean= false) = {
    val prstBUBPIns = con.prepareStatement(tempCalcBUBPQuery.toString() + getTempAVGSuppQryWhereClause(suppNo))
    log.debug(" prstBUBPIns:" + tempCalcBUBPQuery.toString() + getTempAVGSuppQryWhereClause(suppNo))

    val defBUBPParamStmt = con.prepareStatement(defBUBPParamQuery.toString())
    log.debug(" defBUBPParamStmt:" + defBUBPParamQuery.toString())

    val pBUBPPriStmt = con.prepareStatement(bubpPriceQuery.toString())
    log.debug(" pBUBPPriStmt:" + bubpPriceQuery.toString())

    var defBUBParam = 0
    try {
      /** inserting data from ma_var_lief_dat to GTT table  "zb_temp_calc_bubp"*/
      prstBUBPIns.execute()

      /** Getting the default BUBP parameter */
      val defRs = defBUBPParamStmt.executeQuery()

      while (defRs.next()) {
        defBUBParam = defRs.getInt("bubpDefParam")
      } //end of while

      log.debug("defBUBParam:" + defBUBParam)
      val defBUBPDate = if (defBUBParam == 1) filterEnty.delDay
      else filterEnty.delDay
      lbOrders.foreach(eleArt => {
        /** Get the UFM price for the given article ,var,gebi and suppNr*/
        var bewBubpPrice=UFMUtils.getUfmPrice(eleArt.artNr, eleArt.varNr,eleArt.gebiNr, suppNo,con)
        /** Get the bubp price for the given article ,var,suppNr and date if the ufmPrice is zero*/
        if(bewBubpPrice==0)
        bewBubpPrice = getBUBPPrice(eleArt.artNr, eleArt.varNr, suppNo, DateUtil.today, filterEnty.delDay, defBUBPDate, con, pBUBPPriStmt)
        if(!onlyMMSBubp)eleArt._price_=(bewBubpPrice.toFloat)
        eleArt.mmsBubp=(bewBubpPrice.toFloat)
      }) // end of article

      if (defRs != null) defRs.close()
    } catch {
      case sqlE: SQLException => {
        log.error("setBUBP failed:" ,sqlE)
        con.rollback()
        throw sqlE
      }
      case e: Exception => {
        log.error("setBUBP  failed:" ,e)
        throw e
      }
    } finally {

      if (pBUBPPriStmt != null) pBUBPPriStmt.close()
      if (prstBUBPIns != null) prstBUBPIns.close()
      if (defBUBPParamStmt != null) defBUBPParamStmt.close()
    } //end of try

  } //end of setBUBP

  /**
   * To get the bubp value
   */
  def getBUBPPrice(artNr: Int, varNr: Int, suppNr: Int, ordDay: Date, delDay: Date, defBUBPDate: Date, con: Connection, pStmt: PreparedStatement): BigDecimal = {
    var bubp: BigDecimal = 0
    var rs: java.sql.ResultSet = null
    try {
      pStmt.setInt(1, artNr)
      pStmt.setInt(2, varNr)
      pStmt.setInt(3, suppNr)
      pStmt.setDate(4, DateUtil.toSqlDate(delDay))
      pStmt.setDate(5, DateUtil.toSqlDate(delDay)) // if bubp param is 1 then consider delivery  date 
      pStmt.setDate(6, DateUtil.toSqlDate(ordDay)) // if bubp param is 2 then consider order  date
      pStmt.setDate(7, DateUtil.toSqlDate(defBUBPDate)) // if bubp param is null then select default BUBP param then decide ordDay OR DelDay		
      rs = pStmt.executeQuery()
      while (rs.next()) {
        bubp = rs.getBigDecimal("bubpPrice")
      } //end of while
    } catch {
      case sqlE: SQLException => {
        log.error("getBUBPPrice failed:" ,sqlE)
        throw sqlE
      }
      case e: Exception => {
        log.error("getBUBPPrice failed:" ,e)
        throw e
      }
    } finally {
      if (rs != null) rs.close()
    }
    bubp
  } //end of getBUBPPrice

  /**
   * To do the data sync operation of a given list of articles
   */
  def doSync(lbSQArtEntities: ListBuffer[DSDOrdEntity]): Int = {
    var retResult = 0
    val con = RootApp.datasource.getConnection()
    var lbAdd = new ListBuffer[DSDOrdEntity]
    var lbUpd = new ListBuffer[DSDOrdEntity]

    try {
      /** To maintain the sync operation of a save in a single transaction */
      con.setAutoCommit(false);

      /** Looping each  article and checking for the INSERT/UPDATE Operation */
      lbAdd = lbSQArtEntities.filter(_.ordNo == 0).filter(_.tid == 0)

      lbUpd = lbSQArtEntities.filter(_.getChangeType == StateChangeType.UPDATE).filter(_.tid != 0)

      if (filterEnty.isAddParamExist && !lbAdd.isEmpty) lbAdd.++=(addMissingDsdArticles(lbAdd, con))

      if (lbAdd != null && !lbAdd.isEmpty) {
        log.debug("Order no: " + lbAdd.head.ordNo + " tid value:" + lbAdd.head.tid)
        retResult = curdGule.insertDsdOrdRecords(lbAdd, filterEnty, con)
      } else if (lbUpd != null && !lbUpd.isEmpty && filterEnty.orderNo != 0) {
        log.debug("Updated articles Order no: " + filterEnty.orderNo + " tid value:" + filterEnty.tid)
        retResult = curdGule.updateDsdOrderRecords(lbUpd, filterEnty, con)
      }
      if (lbAdd == null && lbUpd == null) {
        retResult = -2
      }
      /** Commit the total transaction */
      con.commit()

    } catch {
      case sqlE: SQLException => {
        if (sqlE.getMessage().contains("ORA-00001")) {
          retResult = -3
          con.rollback()
        } else {
          log.error("doSync operation is failed:" ,sqlE)
          con.rollback()
          throw sqlE
        }
      }
      case e: Exception => {
        retResult = -1
        log.error("Data sync operation of Articles is failed:" ,e)
        con.rollback()
        throw e
      }
    } finally {
      /** do finally operations */
      if (con != null) con.close()
    } //end of try
    retResult
  } //end of doSync	
  
  // setting mrp and vat for the airtcles in Send to DSD 
  def getMrpBubpForDSD(dsdAddList: ListBuffer[DSDOrdEntity],con: Connection )
  {
    val artDcStInfoMap = RootApp.proxyMD.getArtDCStoreInfoMap(filterEnty.delDay)
      val artDcStResultMap = artDcStInfoMap.filter(ele => (ele.projStatus.equalsIgnoreCase("IWO") && ele.bkCode <= 2
        && (filterEntity.delDay.compareTo(ele.fromDt) >= 0 && filterEntity.delDay.compareTo(ele.toDt) <= 0))).groupBy(_.avg)
      log.info("In-memory article dc store relation artDcStResultMap size :" + artDcStResultMap.size)
      dsdAddList.foreach(ele => {
         
        artDcStResultMap.contains(ele.avg) match {
          case true => ele.vkGebiNr = artDcStResultMap(ele.avg).head.vkBdlNr
          case false =>
            log.debug("avg of the airtcle"+ele.avg)
            val vkGebiNr = getVkGebiNr(ele.artNr, ele.varNr, ele.gebiNr, filterEntity.delDay, con)
            ele.vkGebiNr = if (vkGebiNr != 0) vkGebiNr else ele.gebiNr
        }
      })
    // new MRPUtils().setMRPBUBPVAT4ArtList(dsdAddList, suppNo, filterEnty.stHierLfd, filterEnty.sid, filterEnty.delDay, false, con) 
    new MRPUtils().setDSDORDMRPBUBPVATGST4ArtList(dsdAddList, suppNo, filterEnty.stHierLfd, filterEnty.sid, filterEnty.delDay, false, con)
  }
  
  /**
   * doSync4SA
   */
  def doSync4SA(con: Connection, lbSQArtEntities: ListBuffer[DSDOrdEntity], isFromSa:Boolean, isFromUpload:Boolean= false,execId:Long=0L,priceCheck: Boolean = false): (String, String) = {
    var status = ""
    var lbAdd = ListBuffer[DSDOrdEntity]()
    var lbUpd = ListBuffer[DSDOrdEntity]()
    var lbTotalArtTOBeAdd = ListBuffer[DSDOrdEntity]()
    try {
      /** Looping each  article and checking for the INSERT/UPDATE Operation */
      lbAdd = lbSQArtEntities.filter(_.ordNo == 0).filter(_.tid == 0)

      lbUpd = lbSQArtEntities.filter(_.getChangeType == StateChangeType.UPDATE).filter(_.tid != 0)
      if(isFromUpload)filterEnty.execId_=(execId)

      filterEnty.puarId_=(getEksgId(con))
      status = if (lbAdd != null && !lbAdd.isEmpty) {
        log.debug("Order no: " + lbAdd.head.ordNo + " tid value:" + lbAdd.head.tid)
        curdGule.createOrderByOrderParam4SA(filterEnty, con)
        val existingDSDOrdArts = getDsdOrdEntitiesByFilterParams
        existingDSDOrdArts.size > 0 match {
          case true => {
            val isExistingArt = (existingDSDOrdArts.filter(artEnty => (artEnty.avg == lbAdd.head.avg)).size == 1)
            isExistingArt match {
              case true => {
                lbAdd.head.ordNo_=(filterEnty.orderNo.toLong)
                curdGule.updateDSDOrder4SA(filterEnty, con)
                curdGule.updateDsdPriQtyRecordsSA(lbAdd, filterEnty, con,isFromUpload,priceCheck)
              }
              
              case false => 
                {
                   if (RootApp.considerMRP) getMrpBubpForDSD(lbAdd,con)
                   curdGule.insertChildRecords(lbAdd, filterEnty, con,priceCheck)
                }
            }
            RootAppConstants.DSD_ORD_UPDATED
          }
          case false => {
            
            if (filterEnty.isAddParamExist && !lbAdd.isEmpty) lbTotalArtTOBeAdd.++=(addMissingDsdArticles(lbAdd, con,isFromSa,isFromUpload))
            var result = curdGule.insertParentRecords(filterEnty, con)
            if (result > 0) result = curdGule.insertChildRecords(lbTotalArtTOBeAdd, filterEnty, con,priceCheck)
            RootAppConstants.DSD_ORD_CREATED
          }
        }
      } else if (lbUpd != null && !lbUpd.isEmpty && filterEnty.orderNo != 0) {
        log.debug("Updated articles Order no: " + filterEnty.orderNo + " tid value:" + filterEnty.tid)
        if(isFromUpload)
          curdGule.updateExecId(filterEnty.tid, filterEnty.orderNo.toLong, filterEnty.execId, con)
        val result = curdGule.updateDsdPriQtyRecordsSA(lbUpd, filterEnty, con, isFromUpload,priceCheck)
        RootAppConstants.DSD_ORD_UPDATED
      } else ""
      if (lbAdd == null && lbUpd == null) {
        status = "NO_ART_FOUND"
      }
    } catch {
      case sqlE: SQLException => {
        if (sqlE.getMessage().contains("ORA-00001")) {
          status = "EXCEPTION"
        } else {
          log.error("doSync operation is failed:" ,sqlE)
          throw sqlE
        }
      }
      case e: Exception => {
        status = "EXCEPTION"
        log.error("Data sync operation of Articles is failed:" ,e)
        con.rollback()
        throw e
      }
    }
    (filterEnty.orderNo, status)
  }

  /**
   * Performs export functionality
   */
  def exportDsdOrder() = {
    var stmt: CallableStatement = null
    val con = RootApp.datasource.getConnection()
    /** Get the In Memory Article Information */
    try {
      log.debug("Start setStoreHierLfd ...")
      setStoreHierLfd()
      log.debug("After setStoreHierLfd ...")

      stmt = con.prepareCall("{? = call ZB150K01.EXPORT_153_DSD(?,?,?,?,?,?,?)}")
      log.debug(" expDsdOrd: procedure  { ? = call ZB150K01.EXPORT_153_DSD(?,?,?,?,?,?,?)} ")
      //In server it taken the previous day as order day, for checking purpose only
      log.debug("Export a DSD order with Order day : " + DateUtil.toSqlDate())
      //set out parameters
      stmt.registerOutParameter(1, java.sql.Types.VARCHAR)
      //set Input parameters
      stmt.setLong(2, filterEnty.orderNo.toLong)
      stmt.setDate(3, DateUtil.toSqlDate())
      stmt.setDate(4, DateUtil.toSqlDate(filterEnty.delDay))
      stmt.setInt(5, filterEnty.sl)
      stmt.setInt(6, filterEnty.stHierLfd)
      stmt.setInt(7, filterEnty.puar)
      stmt.setInt(8, filterEnty.resend);
      // Execute the procedure call 
      stmt.execute();

      val msg = stmt.getString(1)
      msg
    } catch {
      case sqlE: SQLException => {
        log.error("exportDsdOrder() operation isfailed:" ,sqlE)
        throw sqlE
      }
      case e: Exception => {
        log.error("exportDsdOrder() operation is failed:" ,e)
        throw e
      }
    } finally {
      if (stmt != null) stmt.close()
      if (con != null) con.close()
    } //end of finally
  } //end of exportDsdOrder

  /**Get EksgId by using puar */
  def getEksgId(con: Connection): Int = {
    val pStmt = con.prepareStatement("select eksg_xd_id from zb_eksg_xd where eksg = ?")
    var rs: java.sql.ResultSet = null
    var eksgId = 0
    try {
      log.debug("getEksgId() : select eksg_xd_id from zb_eksg_xd where eksg =?")

      pStmt.setInt(1, filterEnty.puar)
      rs = pStmt.executeQuery()
      while (rs.next()) {
        eksgId = rs.getInt("eksg_xd_id")
      } //end of while	
    } catch {
      case sqlE: SQLException => {
        log.error("getEksgId() operation is  failed:" ,sqlE)
        throw sqlE
      }
      case e: Exception => {
        log.error("getEksgId() operation is failed:" ,e)
        throw e
      }
    } finally {
      if (pStmt != null) pStmt.close()
      if (rs != null) rs.close()
    } //end of finally
    eksgId
  } //end of getEksgId
  
   /**Get isPuarWhiteList by using puar */
  def isPuarWhiteList(): Boolean = {
    var con:Connection =null
    var pStmt:PreparedStatement = null
    var rs: java.sql.ResultSet = null
    var isPuarWhiteList = false
    try {
      con = RootApp.datasource.getConnection()
      pStmt = con.prepareStatement("select dsd_supp_whitelist from zb_eksg_xd where eksg = ?")    
      pStmt.setInt(1, filterEnty.puar)
      rs = pStmt.executeQuery()
      while (rs.next()) {
        isPuarWhiteList = rs.getBoolean("dsd_supp_whitelist")
      } //end of while	
    } catch {
      case sqlE: SQLException => {
        log.error("isPuarWhiteList() operation is  failed:" ,sqlE)
        throw sqlE
      }
      case e: Exception => {
        log.error("isPuarWhiteList() operation is failed:" ,e)
        throw e
      }
    } finally {
      if (con != null) con.close()
      if (pStmt != null) pStmt.close()
      if (rs != null) rs.close()
    } //end of finally
    isPuarWhiteList
  } //end of isPuarWhiteList
  
   /**Get getDSDPUARWhiteListSuppliers by using puar */
  def getDSDPUARWhiteListSuppliers(fltrEnty:DSDOrdSelFilterEntity) = {
    var con:Connection =null
    var pStmt:PreparedStatement = null
    var rs: java.sql.ResultSet = null
    var supList = ListBuffer[DSDOrdSupRsltEntity]()
    try {
      con = RootApp.datasource.getConnection()
      val qry = "select lifno.LIEF_NR, lifno.SUPP_NAME from ZB_WHITELIST_SUPPLIER lifno where lifno.eksg =?" + getArtWhitelistSuppSerchQry
      pStmt = con.prepareStatement(qry)
      pStmt.setInt(1, filterEnty.puar)
      rs = pStmt.executeQuery()
      while (rs.next()) {
        supList += DSDOrdSupRsltEntity(rs.getInt("LIEF_NR"), rs.getString("SUPP_NAME"))
      } //end of while	
    } catch {
      case sqlE: SQLException => {
        log.error("getDSDPUARWhiteListSuppliers() operation is  failed:" ,sqlE)
        throw sqlE
      }
      case e: Exception => {
        log.error("getDSDPUARWhiteListSuppliers() operation is failed:" ,e)
        throw e
      }
    } finally {
      if (con != null) con.close()
      if (pStmt != null) pStmt.close()
      if (rs != null) rs.close()
    } //end of finally
    supList.toList
  } //end of getDSDPUARWhiteListSuppliers

  def setOrdNoAndTid(entity: DSDOrdEntity) {
    /** setting the order no */
    log.debug("set order no ...")
    if (entity.ordNo > 0) filterEnty.orderNo_=(entity.ordNo.toString())
    /** setting the tid id */
    log.debug("set tid ...")
    if (entity.tid > 0) filterEnty.tid_=(entity.tid)
  } //end of setOrdNoAndTid

  /** Based on order no, set the filter entity values */
  def setDsdOrdSelFiterEntity() = {
    val con = RootApp.datasource.getConnection()
    var result = 0
    try {

      log.debug("Start setSelFilterEntity ...Call")
      result = setSelFilterEntity(con)
      log.debug("End setSelFilterEntity ...Call")

      log.debug("Start setStoreSid ...")
      if (filterEnty.stHierLfd != 0 && result == 1) setStoreSid()
      log.debug("End setStoreSid ...")

      log.debug("Start setEksg ...Call")
      if (filterEnty.puarId != 0 && result == 1) setEksg(con)
      log.debug("End setEksg ...Call")
    } catch {
      case sqlE: SQLException => {
        result = -1
        log.error("setDsdOrdSelFiterEntity()  failed:" ,sqlE)
      }
      case e: Exception => {
        result = -1
        log.error("setDsdOrdSelFiterEntity()  failed:" ,e)
      }
    } finally {
      if (con != null) con.close()
    }
  } //end of setDsdOrdSelFiterEntity

  /**Get EksgId by using puar */

  def setSelFilterEntity(con: Connection) = {
    /**For setting supplier no,store hier lfd and eksg */
    val query = qryForDsdOrdFilterHead + filterEnty.getDsdOrdNo
    val pStmt = con.prepareStatement(query)
    var rs: java.sql.ResultSet = null
    /**For setting supplier name*/
    val preStmt = con.prepareStatement(qryForSupName)
    var rsForSupp: java.sql.ResultSet = null
    var result = 1
    try {
      log.debug("setSelFilterEntity() : " + query)
      rs = pStmt.executeQuery()
      while (rs.next()) {
        filterEnty.puarId_=(rs.getInt("eksg_id"))
        filterEnty.stHierLfd_=(rs.getInt("stHier_lfd"))
        filterEnty.supNo_=(rs.getString("supNo"))
        filterEnty.delDay_=(DateUtil.toUtilDate(rs.getDate("delDay")))
      } //end of while	
      if (filterEnty.supNo != null) {
        log.debug("setSelFilterEntity() for suplier name : " + qryForSupName)
        preStmt.setInt(1, filterEnty.supNo.toInt)
        rsForSupp = preStmt.executeQuery()
        while (rsForSupp.next()) {
          filterEnty.supName_=(rsForSupp.getString("name"))
        } //end of while	
      }

    } catch {
      case sqlE: SQLException => {
        result = -1
        log.error("setSelFilterEntity()  failed:" ,sqlE)
        throw sqlE
      }
      case e: Exception => {
        result = -1
        log.error("setSelFilterEntity()  failed:" ,e)
        throw e
      }
    } finally {
      if (pStmt != null) pStmt.close()
      if (rs != null) rs.close()
      if (preStmt != null) preStmt.close()
      if (rsForSupp != null) rsForSupp.close()
    } //end of finally
    result
  } //end of setSelFilterEntity

  def setStoreHierLfd() = {
    try {
      val storeMD = RootApp.proxyMD.getStoreInfoMap()
      storeMD.foreach(ele => if (ele._2.stNr == filterEnty.sid) filterEnty.stHierLfd_=(ele._2.stHierLfd)) // end of foreach
      filterEnty.vlHierLfd_=(vlHierLfd)
    } catch {
      case e: Exception => {
        throw new Exception("Store related In memory data not loaded.Please contact Administrator...")
      }
    }
  } //end of setStoreHierLfd

  def setStoreSid() = {
    try {
      val storeMD = RootApp.proxyMD.getStoreInfoMap()
      storeMD.foreach(ele => if (ele._2.stHierLfd == filterEnty.stHierLfd){
        filterEnty.sid_=(ele._2.stNr)
        filterEnty.sidWithName_= (ele._2.stNr.toString + " - "+ele._2.stName).toString
      } ) // end of foreach
      
      filterEnty.vlHierLfd_=(vlHierLfd)
    } catch {
      case e: Exception => {
        throw new Exception("Store related In memory data not loaded.Please contact Administrator...")
      }
    }
  } //end of setStoreSid

  /**Get Eksg by using puarId */
  def setEksg(con: Connection) = {
    val pStmt = con.prepareStatement("select  eksg  from zb_eksg_xd where eksg_xd_id = ?")
    var rs: java.sql.ResultSet = null
    try {
      log.debug("getEksg() : select  eksg  from zb_eksg_xd where eksg_xd_id = ?")

      pStmt.setInt(1, filterEnty.puarId)
      rs = pStmt.executeQuery()
      while (rs.next()) {
        filterEnty.puar_=(rs.getInt("eksg"))
      } //end of while	
    } catch {
      case sqlE: SQLException => {
        log.error("getEksg()  failed:" ,sqlE)
        throw sqlE
      }
      case e: Exception => {
        log.error("getEksg()  failed:" ,e)
        throw e
      }
    } finally {
      if (pStmt != null) pStmt.close()
      if (rs != null) rs.close()
    } //end of finally
  } //end of setEksg

  /**
   * To get supplier entities from In memory
   */
  def getSupplierList() = {

    val con = RootApp.datasource.getConnection()
    var supList = ListBuffer[DSDOrdSupRsltEntity]()

    log.debug("Start getMDArticleList ...Call in getSupplierList")
    val mdArtList = getMDArticleList()
    log.debug("End getMDArticleList ...Call in getSupplierList")

    con.setAutoCommit(false)
    var prstIns = con.prepareStatement("insert into ZB_TEMP_ARTVARGEBI (art_nr,var ,gebi_nr ) values( ?,?,? )")
    var prstTempIns: PreparedStatement = null
    var prst: PreparedStatement = null

    try {
      /** Inserting filtered articles into temp table and joining with the article supplier master data tables */
      mdArtList.foreach(art => {
        prstIns.setInt(1, art.artno)
        prstIns.setInt(2, art.varno)
        prstIns.setInt(3, art.gbno)
        prstIns.addBatch()
      }) //end of foreach

      log.debug("Start  executeBatch for ZB_TEMP_ARTVARGEBI...Call=>" + System.currentTimeMillis())
      prstIns.executeBatch() // insert  art var gebi into  temp table ZB_TEMP_ARTVARGEBI
      log.debug("End  executeBatch for  ZB_TEMP_ARTVARGEBI ...Call=>" + System.currentTimeMillis())

      /** Insert supplier info  data into temp table "zb_temp_artvargebi_supp" from ma_hier_var_gebi_lief_dat table for the filtered articles.*/
      val tempInsQry = getTempArtVarGebiSuppQuery() + getTempAVGSuppQryWhereClause(suppNo)
      prstTempIns = con.prepareStatement(tempInsQry)
      log.debug("getTempArtVarGebiSuppQuery() :" + tempInsQry)

      log.debug("Start  tempArtVarGebiSuppQuery...Call=>" + System.currentTimeMillis())
      prstTempIns.execute()
      log.debug("End  tempArtVarGebiSuppQuery...  Call=>" + System.currentTimeMillis())

      /** Prepare the artikel and supplier query by taking the selected input */
      val artSuppQuery = getArtSuppQryHead() + getArtSuppSerchQry

      log.debug("Query for Article  Supplier from master tables Info:" + artSuppQuery)
      val prst = con.prepareStatement(artSuppQuery.toString())

      log.debug("Start  artSuppQuery ...Call=>" + System.currentTimeMillis())
      val rs = prst.executeQuery()
      log.debug("End  artSuppQuery ...  Call=>" + System.currentTimeMillis())

      while (rs.next()) {
        //Supplier list entities 
        supList += DSDOrdSupRsltEntity(rs.getInt("suppNr"), rs.getString("suppName"))
      } //end of while
      if (rs != null) rs.close()
      con.commit()
    } catch {
      case sqlE: SQLException => {
        log.error("getArtSuppList for a given filter criteria is failed:" ,sqlE)
        con.rollback()
        throw sqlE
      }
      case e: Throwable => {
        log.error("getArtSuppList for a given filter criteria is failed:" ,e)
        throw e
      }
    } finally {
      if (prstTempIns != null) prstTempIns.close()
      if (prstIns != null) prstIns.close()
      if (prst != null) prst.close()
      if (con != null) con.close()
    } //end of try
    supList.toList.distinct
  } //end of getSupplierList

  /** Get the valid articles based on artikel description, search from MD */
  def getArtBsdOnArtDescSearch(artDesc: String, artMD: ListBuffer[DSDOrdEntity]): ListBuffer[DSDOrdEntity] = {
    var artResult = ListBuffer[DSDOrdEntity]()

    /** Apply article description filter, on master list */
    if (artDesc != null && artDesc.trim() != "") {
      /** Wild card search */
      if (artDesc.trim().startsWith("%") && artDesc.trim().endsWith("%")) {
        var descCriteria = artDesc
        val resDescCriteria = descCriteria.replaceAll("%", "")
        artMD.foreach(ele => {
          if (ele.artDesc.trim().toLowerCase.contains(resDescCriteria.trim().toLowerCase)) {
            artResult.append(ele) // add to the list
          }

        })
      } else if (artDesc.trim().startsWith("%")) {
        var descCriteria = artDesc
        val resDescCriteria = descCriteria.replaceAll("%", "")
        artMD.foreach(ele => if (ele.artDesc.trim().toLowerCase.endsWith(resDescCriteria.trim().toLowerCase)) {
          artResult += (ele) // add to the list
        })

      } else if (artDesc.trim().endsWith("%")) {
        var descCriteria = artDesc
        val resDescCriteria = descCriteria.replaceAll("%", "")
        artMD.foreach(ele => if (ele.artDesc.trim().toLowerCase.startsWith(resDescCriteria.trim().toLowerCase)) {
          artResult += (ele) // add to the list
        })

      } else {
        var descCriteria = artDesc
        artMD.foreach(ele => if (ele.artDesc.trim.equalsIgnoreCase(descCriteria.trim())) {
          artResult += (ele) // add to the list
        })
      } // end of else 

    } // end of "artDesc" null check
    artResult
  } //end of getArtBsdOnArtDescSearch

  /** Get the valid articles based on article numbers, search from MD */
  def getArtBsdOnArtNoSearch(artStr: String, artMD: ListBuffer[DSDOrdEntity]): ListBuffer[DSDOrdEntity] = {
    var artResult = ListBuffer[DSDOrdEntity]()

    if (artStr != null && artStr.trim() != "") {
      var arrArtikel: Array[String] = if (artStr.contains(',')) artStr.split(',')
      else Array("")
      if (artStr.contains(',')) {
        arrArtikel = arrArtikel.distinct
        for (x <- arrArtikel) {
          if (UFMUtils.checkIfNumber(x)) {
            artMD.foreach(ele => if (ele.artNr == x.toInt) {
              artResult += (ele) // add to the List
            })
          }
        }
      } else {
        if (UFMUtils.checkIfNumber(artStr)) {
          artMD.foreach(ele => {
            if (ele.artNr == artStr.toInt) {
              artResult += (ele) // add to the List
            }
          })
        }
      }
    }
    artResult
  } //end of getArtBsdOnArtNocSearch
  

  /** Get the valid articles based on article numbers, search from MD */
  def getArtBsdOnArtNoSearchOnMD(artStr: String, artMD: ListBuffer[ArticleInfoEntity]): ListBuffer[ArticleInfoEntity] = {
    var artResult = ListBuffer[ArticleInfoEntity]()

    if (artStr != null && artStr.trim() != "") {
      var arrArtikel: Array[String] = if (artStr.contains(',')) artStr.split(',')
      else Array("")
      if (artStr.contains(',')) {
        arrArtikel = arrArtikel.distinct
        for (x <- arrArtikel) {
          if (UFMUtils.checkIfNumber(x)) {
            artMD.foreach(ele => if (ele.artno == x.toInt) {
              artResult += (ele) // add to the List
            })
          }
        }
      } else {
        if (UFMUtils.checkIfNumber(artStr)) {
          artMD.foreach(ele => {
            if (ele.artno == artStr.toInt) {
              artResult += (ele) // add to the List
            }
          })
        }
      }
    }
    artResult
  } //end of getArtBsdOnArtNocSearch

  /** Get the valid articles based on artikel description, search from MD */
  def getArtBsdOnArtDescSearchOnMD(artDesc: String, artMD: ListBuffer[ArticleInfoEntity]): ListBuffer[ArticleInfoEntity] = {
    var artResult = ListBuffer[ArticleInfoEntity]()

    /** Apply article description filter, on master list */
    if (artDesc != null && artDesc.trim() != "") {
      /** Wild card search */
      if (artDesc.trim().startsWith("%") && artDesc.trim().endsWith("%")) {
        var descCriteria = artDesc
        val resDescCriteria = descCriteria.replaceAll("%", "")
        artMD.foreach(ele => {
          if (ele.articleDescription.trim().toLowerCase.contains(resDescCriteria.trim().toLowerCase)) {
            artResult.append(ele) // add to the list
          }

        })
      } else if (artDesc.trim().startsWith("%")) {
        var descCriteria = artDesc
        val resDescCriteria = descCriteria.replaceAll("%", "")
        artMD.foreach(ele => if (ele.articleDescription.trim().toLowerCase.endsWith(resDescCriteria.trim().toLowerCase)) {
          artResult += (ele) // add to the list
        })

      } else if (artDesc.trim().endsWith("%")) {
        var descCriteria = artDesc
        val resDescCriteria = descCriteria.replaceAll("%", "")
        artMD.foreach(ele => if (ele.articleDescription.trim().toLowerCase.startsWith(resDescCriteria.trim().toLowerCase)) {
          artResult += (ele) // add to the list
        })

      } else {
        var descCriteria = artDesc
        artMD.foreach(ele => if (ele.articleDescription.trim.equalsIgnoreCase(descCriteria.trim())) {
          artResult += (ele) // add to the list
        })
      } // end of else 

    } // end of "artDesc" null check
    artResult
  } //end of getArtBsdOnArtDescSearch
  
  
  
   /** Get the valid articles based on article numbers, search from MD */
  def getArtBsdOnSubsysNoSearch(subsysStr: String, artMD: ListBuffer[DSDOrdEntity]): ListBuffer[DSDOrdEntity] = {
    var artResult = ListBuffer[DSDOrdEntity]()

    if (subsysStr != null && subsysStr.trim() != "") {
      var arrArtikel: Array[String] = if (subsysStr.contains(',')) subsysStr.split(',')
      else Array("")
      if (subsysStr.contains(',')) {
        arrArtikel = arrArtikel.distinct
        for (x <- arrArtikel) {
          if (UFMUtils.checkIfNumber(x)) {
            artMD.foreach(ele => if (ele.subSys == x.toInt) {
              artResult += (ele) // add to the List
            })
          }
        }
      } else {
        if (UFMUtils.checkIfNumber(subsysStr)) {
          artMD.foreach(ele => {
            if (ele.subSys == subsysStr.toInt) {
              artResult += (ele) // add to the List
            }
          })
        }
      }
    }
    artResult
  } //end of getArtBsdOnArtNocSearch
  
  /** Get the valid articles based on article numbers, search from MD */
  def getArtBsdOnSubsysNoSearchOnMD(subsysStr: String, artMD: ListBuffer[ArticleInfoEntity]): ListBuffer[ArticleInfoEntity] = {
    var artResult = ListBuffer[ArticleInfoEntity]()

    if (subsysStr != null && subsysStr.trim() != "") {
      var arrArtikel: Array[String] = if (subsysStr.contains(',')) subsysStr.split(',')
      else Array("")
      if (subsysStr.contains(',')) {
        arrArtikel = arrArtikel.distinct
        for (x <- arrArtikel) {
          if (UFMUtils.checkIfNumber(x)) {
            artMD.foreach(ele => if (ele.subSysNr == x.toInt) {
              artResult += (ele) // add to the List
            })
          }
        }
      } else {
        if (UFMUtils.checkIfNumber(subsysStr)) {
          artMD.foreach(ele => {
            if (ele.subSysNr == subsysStr.toInt) {
              artResult += (ele) // add to the List
            }
          })
        }
      }
    }
    artResult
  } //end of getArtBsdOnArtNocSearch

  /**
   * To get the possible orders list for given filter criteria
   */
  def getPossibleDsdOrdsList(): ListBuffer[String] = {
    val con: Connection = RootApp.datasource.getConnection()
    var ordList = ListBuffer[String]()

    val listQuery = getDsdOrdsListQuery + filterEnty.getDsdOrdsListClause.toString()

    val pStmt = con.prepareStatement(listQuery)
    var rs: java.sql.ResultSet = null
    try {
      log.debug("getPossibleDsdOrdsList:" + listQuery)
      /* set the input values */
	   pStmt.setInt(1, getEksgId(con))
      setStoreHierLfd()
    //  pStmt.setInt(2, filterEnty.vlHierLfd)
      pStmt.setInt(2, filterEnty.stHierLfd)
      pStmt.setDate(3, DateUtil.toSqlDate(filterEnty.delDay))
      pStmt.setInt(4, filterEnty.supNo.toInt)
      pStmt.setString(5, RootAppConstants.DSD_TYP)
      rs = pStmt.executeQuery()
      while (rs.next()) {
         ordList.+=(rs.getLong("ordNo").toString() + " - " + rs.getString("ordStatus")+" - "+DateUtil.dateFormat.format(rs.getDate("OrdDay")))
      } //end of while	
      // end of order loop
    } catch {
      case sqlE: SQLException => {
        log.error("getPossibleDsdOrdsList()  failed:" ,sqlE)
        //throw sqlE
      }
      case e: Exception => {
        log.error("getDsdOrdsListQuery()  failed:" ,e)
        //throw e
      }
    } finally {
      if (pStmt != null) pStmt.close()
      if (rs != null) rs.close()
      if (con != null) con.close()
    } //end of finally
    ordList
  } //end of getPossibleDsdOrdsListQuery

  def getSimpleDsdOrdsList(): ListBuffer[String] = {
    var con: Connection =null
    var pStmt:PreparedStatement=null
    var ordList = ListBuffer[String]()

    var listQuery = getDsdOrdsListSimpleQuery //+ filterEnty.getDsdOrdsListClause.toString()
    
    if (filterEnty.delDay != null && !filterEnty.delDay.toString().trim().equals("")) {
      listQuery = listQuery + " and TRUNC(zb.liefer_dat)=? " 
    }
    listQuery = listQuery + filterEnty.getDsdOrdsListClause.toString()

    
    var rs: java.sql.ResultSet = null
    try {
     con = RootApp.datasource.getConnection()
       pStmt = con.prepareStatement(listQuery)
      log.debug("getPossibleDsdOrdsList:" + listQuery)
      /* set the input values */
      pStmt.setInt(1, getEksgId(con))
      setStoreHierLfd()
      pStmt.setInt(2, filterEnty.vlHierLfd)
      pStmt.setInt(3, filterEnty.stHierLfd)
      pStmt.setString(4, RootAppConstants.DSD_TYP)
      if (filterEnty.delDay != null && !filterEnty.delDay.toString().trim().equals("")) {
        pStmt.setDate(5, DateUtil.toSqlDate(filterEnty.delDay))
      }
      rs = pStmt.executeQuery()
      while (rs.next()) {
       ordList.+=(rs.getLong("ordNo").toString() + " - " + rs.getString("ordStatus")+" - "+DateUtil.dateFormat.format(rs.getDate("OrdDay")))
      } 
    } catch {
      case sqlE: SQLException => {
        log.error("getSimpleDsdOrdsList()  failed:" ,sqlE)
        //throw sqlE
      }
      case e: Exception => {
        log.error("getSimpleDsdOrdsList()  failed:" ,e)
        //throw e
      }
    } finally {
      if (pStmt != null) pStmt.close()
      if (rs != null) rs.close()
      if (con != null) con.close()
    } 
    ordList
  }

  def findIsExpOrder(): Boolean = {
    var isExpStatus = false
    var Status: String = ""

    if (filterEnty.orderNo != null && !filterEnty.orderNo.trim().equals("") && filterEnty.orderNo.toLong != 0) {
      val con = RootApp.datasource.getConnection()
      val pStmt = con.prepareStatement(getDsdOrdStatus)
      var rs: java.sql.ResultSet = null
      try {
        log.debug("findIsExpOrder:" + getDsdOrdStatus)
        /* set the input values */
          pStmt.setLong(1, filterEnty.orderNo.toLong)
        rs = pStmt.executeQuery()
        while (rs.next()) {
          Status = rs.getString("ordStatus")
        } //end of while	
        if (Status != "" && Status.equalsIgnoreCase(RootAppConstants.DSD_ORD_EXPORTED)) isExpStatus = true
      } catch {
        case sqlE: SQLException => {
          log.error("findIsExpOrder()  failed:" ,sqlE)
          //throw sqlE
        }
        case e: Exception => {
          log.error("findIsExpOrder()  failed:" ,e)
          //throw e
        }
      } finally {
        if (pStmt != null) pStmt.close()
        if (rs != null) rs.close()
        if (con != null) con.close()
      }
    }
    isExpStatus
  }
  /**
   * This method validates the SL line. returns true if the sales line is valid otherwise false.
   */
  def validSalesLine(): Boolean = {
    log.info("Validating sale line")
    var isSLValid = false
    var hierLfd:String=""
    var con:Connection=null
    var pStmt:PreparedStatement=null
    if (filterEnty.sl != 0) {      
      var rs: java.sql.ResultSet = null
      try {
        con = RootApp.datasource.getConnection()
        pStmt = con.prepareStatement(findSalesLine)
        pStmt.setInt(1, filterEnty.sl)
        rs = pStmt.executeQuery()
        while (rs.next()) {
         hierLfd =  rs.getString("hierlfd")
         log.info(" Valid sales line hierLfd is "+hierLfd)
         isSLValid = true
        } 
      } catch {
        case sqlE: SQLException => {
          log.error("validSalesLine()  failed:" ,sqlE)
        }
      } finally {
        if (pStmt != null) pStmt.close()
        if (rs != null) rs.close()
        if (con != null) con.close()
      }
    }
    isSLValid
  }
  
  /**
   * This method is to fetch vk_gebi_nr based on article AVG. 
   */
  def getVkGebiNr(artNr:Int, varNr:Int, gebiNr:Int, date:Date, con:Connection) = {
    log.debug("getVkGebiNr called..")
    var pStmt:CallableStatement=null
    var rs: java.sql.ResultSet = null
    var vkGebiNr:Int = 0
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
          log.error("getVkGebiNr()  failed:" , sqlE)
        }
      } finally {
        if (pStmt != null) pStmt.close()
        if (rs != null) rs.close()
      }
    vkGebiNr
  }

  def getTempArtVarGebiSuppQuery(): String = {
    val result = """
  				insert  all into  zb_temp_artvargebi_supp 
				select 
				 ma.art_nr
				,ma.var 
				,ma.gebi_nr 
				,ma.lief_nr
				,ma.sperr_stat
				,ma.hier_lfd 
				,ma.gueltig_ab
				,ma.gueltig_bis
				 from ma_hier_var_gebi_lief_dat ma
				      ,zb_temp_artvargebi zta
				where   1               = 1  
	  			AND  ma.art_nr       = zta.art_nr 
				AND ma.var           = zta.var 
				AND ma.gebi_nr       = zta.gebi_nr 
	  		    AND (  ma.hier_lfd =0 OR  ma.hier_lfd IN (SELECT zv.hier_lfd FROM zb_vl zv WHERE  zv.kz_aktiv =1  ) ) 
	  			AND ma.sperr_stat   <=2
                AND  not exists  (SELECT zl.lief_nr from zb_laeger zl  where zl.lief_nr = ma.lief_nr)
                AND  not exists  (SELECT ats.wert_von  from am_t_steuerung ats  
                                  where to_number(wert_von) = ma.lief_nr
                                    and  upper(dg_name) like '%MDL%'
                                 )
    			"""
    result
  } //end of getTempArtVarGebiSuppQuery

  def getTempAVGSuppQryWhereClause(suppNo: Int) = {
    if (suppNo != 0) "  and to_number(ma.LIEF_NR) in (" + suppNo + ") " else ""
  }

 
  /* 
   * Note: Below commented lines are to check supplier MOQ value in ma_hier_var_ek_gebi_lief_dt while getting suppliers list,
   * but in Legacy this check is not available so in new Screen also this check was removed.
   *  */
  def getArtSuppQryHead(): String = {
    val result =
      """
			SELECT   distinct
			lief.art_nr             AS artNr
			,lief.var               AS varNr 
			,lief.gebi_nr           AS gebiNr
			,li.lief_nr             AS suppNr 
			,upper(li.match_name)   AS suppName
			FROM li_lieferant li,  
			li_allg liallg,  
			ma_var_gebi_lief lief,  
			ma_gebinde gebi,
    	--	ma_hier_var_ek_gebi_lief_dt mhve,
			zb_temp_artvargebi_supp  sperr,  
			zb_temp_artvargebi  zta
			WHERE 1               = 1   
			AND   gebi.art_nr        = lief.art_nr 
			AND gebi.gebi_nr       = lief.gebi_nr 
			AND gebi.kz_ek         = 1 
			
			AND lief.lief_nr       = liallg.lief_nr 
			AND lief.lief_nr       = li.lief_nr 
			AND liallg.loesch_kz   = 0 
			
			AND lief.art_nr        = sperr.art_nr 
			AND lief.var           = sperr.var 
			AND lief.gebi_nr       = sperr.gebi_nr 
			AND lief.lief_nr       = sperr.lief_nr 
	
			AND lief.art_nr        = zta.art_nr 
			AND lief.var           = zta.var 
			AND lief.gebi_nr       = zta.gebi_nr
      
    	--	AND lief.art_nr        = mhve.art_nr 
		--	AND lief.var           = mhve.var 
		--	AND lief.gebi_nr       = mhve.gebi_nr
    	--	AND lief.lief_nr       = mhve.lief_nr
      
    		AND liallg.lief_art not in('I','L')
			
			AND not exists  (SELECT zl.lief_nr from zb_laeger zl  where zl.lief_nr = li.lief_nr)
			AND trunc(sysdate) BETWEEN liallg.gueltig_ab AND liallg.gueltig_bis   ---QC15320
			AND trunc(sysdate) BETWEEN sperr.gueltig_ab AND  sperr.gueltig_bis    ---QC15320
			AND sperr.sperr_stat   <=2
		"""
    result
  } //end of getArtSuppQryHead

  def getArtSuppActQryHead(): String = {
    val result =
      """
			SELECT   distinct
			lief.art_nr             AS artNr
			,lief.var               AS varNr 
			,lief.gebi_nr           AS gebiNr
			,li.lief_nr             AS suppNr 
			,upper(li.match_name)   AS suppName
			FROM li_lieferant li,  
			li_allg liallg,  
			ma_var_gebi_lief lief,  
			ma_gebinde gebi,
    	--	ma_hier_var_ek_gebi_lief_dt mhve,
    		zb_temp_artvargebi_supp  sperr,  
			zb_temp_artvargebi  zta ,
    		zb_ma_nww_aufl_dat aufl
			WHERE 1               = 1   
			AND   gebi.art_nr        = lief.art_nr 
			AND gebi.gebi_nr       = lief.gebi_nr 
			AND gebi.kz_ek         = 1 
			
			AND lief.lief_nr       = liallg.lief_nr 
			AND lief.lief_nr       = li.lief_nr 
			AND liallg.loesch_kz   = 0 
			
			AND lief.art_nr        = sperr.art_nr 
			AND lief.var           = sperr.var 
			AND lief.gebi_nr       = sperr.gebi_nr 
			AND lief.lief_nr       = sperr.lief_nr 
	
			AND lief.art_nr        = zta.art_nr 
			AND lief.var           = zta.var 
			AND lief.gebi_nr       = zta.gebi_nr
      
    		AND aufl.art_nr        = zta.art_nr 
			AND aufl.var           = zta.var 
		--	AND lief.gebi_nr       = mhve.gebi_nr
    	--	AND lief.lief_nr       = mhve.lief_nr
			
			AND not exists  (SELECT zl.lief_nr from zb_laeger zl  where zl.lief_nr = li.lief_nr)
			AND trunc(sysdate) BETWEEN liallg.gueltig_ab AND liallg.gueltig_bis   ---QC15320
			AND trunc(sysdate) BETWEEN sperr.gueltig_ab AND  sperr.gueltig_bis    ---QC15320
			AND sperr.sperr_stat   <=2
    		--article activation code
    		AND aufl.art_nr = sperr.art_nr 
            AND aufl.var =  sperr.var 
            AND aufl.ek_gebi_nr = sperr.gebi_nr
            AND TRUNC(sysdate) BETWEEN aufl.gueltig_ab AND aufl.gueltig_bis
            AND aufl.aktiv_status = 0
            AND aufl.gueltig_kz = 1
            AND (aufl.sperr_stat , aufl.hier_lfd ) =
                    ( SELECT min(sperr_stat), min(hier_lfd) KEEP (dense_rank first ORDER BY sperr_stat) AS min_hier_lfd
                     FROM zb_ma_nww_aufl_dat  a
                     WHERE a.art_nr   = aufl.art_nr 
                     AND a.var        = aufl.var
                     AND a.ek_gebi_nr = aufl.ek_gebi_nr
                     AND TRUNC( sysdate ) BETWEEN a.gueltig_ab AND a.gueltig_bis
                     AND a.aktiv_status = 0
                     AND a.gueltig_kz = 1
    				 AND  a.hier_lfd =aufl.hier_lfd
                     )
           AND aufl.hier_lfd = ? 

		"""
    result
  } //end of getArtDCSuppQryHead

  def getArtSuppSerchQry() = {
    var qry = if (suppNo != 0) getArtSuppQryHeadWhereClause(suppNo) else getArtSuppNameQryHeadWhereClause
    qry + getArtSuppQryGroupClause
  }
  
  def getArtWhitelistSuppSerchQry() = {
    var qry = if (suppNo != 0) getArtWhitelistSuppQryHeadWhereClause(suppNo) else getArtWhitelistSuppNameQryHeadWhereClause
    qry 
  }

  def getArtSuppQryHeadWhereClause(suppNo: Int) = { " and to_number(lief.LIEF_NR) in (" + suppNo + ") " }

  def getArtSuppNameQryHeadWhereClause = { " and li.match_name LIKE '" + filterEnty.supName.trim() + "'" }
  
  def getArtWhitelistSuppQryHeadWhereClause(suppNo: Int) = { " and to_number(lifno.LIEF_NR) in (" + suppNo + ") " }

  def getArtWhitelistSuppNameQryHeadWhereClause = { " and lifno.SUPP_NAME LIKE '" + filterEnty.supName.trim() + "'" }

  def getArtSuppQryGroupClause = { " GROUP By li.lief_nr ,li.match_name,lief.art_nr ,lief.var ,lief.gebi_nr " }

  /**
   * Query tO get MOQ and FACTOR for the  article and Supplier
   */
  val artSuppMOQFactorQuery = """
							   select   nvl(mhve.miab_menge,1) AS moq
								         ,nvl( mhve.vielf_kz,1)  AS isMultiple 
								 from ma_hier_var_ek_gebi_lief_dt mhve
								where 1               = 1      
					  			  and	trunc(sysdate) between trunc(mhve.gueltig_ab) and  trunc(mhve.gueltig_bis) 
					  			  and 	(   mhve.hier_lfd =0 OR  
					  							mhve.hier_lfd IN (SELECT hier_lfd FROM zb_vl WHERE  kz_aktiv =1  ) 
								      		) 
								  and  art_nr  = ?
								  and  var     = ?
								  and  gebi_nr = ?
								  and  lief_nr =  ?
                  ORDER BY mhve.hier_lfd DESC
							"""
  val STORE_STOCKS_FOR_HIER_LFD = """
		SELECT 
		  naba.art_nr art, naba.var, naba.ek_gebi_nr gebi, 
		  NVL(naba.menge_stk, 0) AS openStock
		FROM 
		  NW_ART_BESTAND_AKT naba ,
		  ma_nww_aufl_dat mnad
		WHERE 1 = 1
		and mnad.hier_lfd = ?
		and naba.hier_lfd = ?      
		AND naba.bkz_grp =
		  (SELECT bkz_grp
		    FROM nw_t_hier_gruppe
		  WHERE 1 = 1
		    and hier_lfd = ?
		    AND whoami = (
		      SELECT inhalt_number FROM nw_t_param_wert WHERE name = 'WHOAMI' AND id = 1)
		    AND TRUNC(sysdate) BETWEEN TRUNC(gueltig_ab) AND TRUNC(gueltig_bis)
		    AND rownum =1
		  )
		AND naba.bestand_art_sl =1
		AND naba.art_nr         = mnad.art_nr
		AND naba.var            = mnad.var
		AND naba.ek_gebi_nr     = mnad.ek_gebi_nr
		AND naba.vk_gebi_nr     = mnad.vk_gebi_nr
		AND mnad.sperr_stat     = 0
		AND TRUNC(sysdate) BETWEEN TRUNC(mnad.gueltig_ab) AND TRUNC(mnad.gueltig_bis)
		
		AND (naba.art_nr, naba.var, naba.ek_gebi_nr) in 
  	"""

  /**
   * TO get bubp price
   */
  val tempCalcBUBPQuery = """
  			insert all into  zb_temp_calc_bubp 
			select ma.art_nr
			      ,ma.var 
			      ,ma.lief_nr
			      ,ma.stgrp_eur   
			      ,ma.gueltig_ab
			      ,ma.gueltig_bis
			from  ma_var_lief_dat ma ,zb_temp_artvargebi tmp
			where 1               = 1   
	  		and ma.art_nr       = tmp.art_nr
			and ma.var          = tmp.var 
			--and trunc( sysdate ) between ma.gueltig_ab and ma.gueltig_bis    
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
  /**
   * TO get bubp price
   */
  val bubpPriceQuery = """
					select   mvld.stgrp_eur  as bubpPrice   
					from  li_lts_bewertung_ek_preis ll                                            
				         ,  zb_temp_calc_bubp  mvld  ---ma_var_lief_dat mvld
					where 1              = 1  
	  				and    ll.lief_nr = mvld.lief_nr
				  	and    mvld.art_nr  = ?
				  	and    mvld.var     = ? 
				  	and    mvld.lief_nr = ?
				 	and    trunc( ? ) between trunc(ll.gueltig_ab) and trunc(ll.gueltig_bis)
				  	and    trunc (  decode (ll.bew_bubp, 1, ?
				                                       , 2, ?
				                                          ,?
				                          )      
				                ) 
				        between trunc(mvld.gueltig_ab) and trunc(mvld.gueltig_bis)
					"""

  /**
   * Missing article info from zb_artikel_view table
   */
  val artInfoQry = """
                        select 
						art.art_bez as artDesc 
    					,art.sg_nummer  sgNr
    					,art.gebi content_bundle 
						,art.sorten_text sorttext
			            ,art.groessen_text sizetext
    					,pa.werbe_info as promotion
						from zb_artikel_view  art , ZB_PROJEKTARTIKEL_XD pa
						where  1=1
						and rownum  = 1 
						and art.art_nr  = ?
						and art.var     = ?
						and art.gebi_nr = ?
    					and pa.art_nr = art.art_nr   
            			and pa.var =art.var
            			and pa.gebi_nr=art.gebi_nr
    					and trunc(?) BETWEEN art.maj_gueltig_ab AND art.maj_gueltig_bis
          				and trunc(?) BETWEEN art.mam_gueltig_ab AND art.mam_gueltig_bis
          				and trunc(?) BETWEEN art.max_gueltig_ab AND art.max_gueltig_bis
	  				"""

  /** Query to get the DSD entities */
  val qryForDsdOrdHead = """
						  select 
							 zb.bestell_nr    			as ordNo
    						,null                       as art_bez
		  					,zb.bestell_status 			as ordStatus
							,zb.tid          			as ord_tid
							,zlb.art_nr       			as artNo
							,zlb.var          			as varNo
							,zlb.gebi_nr      			as gebiNr
							,zlb.soll_menge    		    as ordQty
							,zlb.ek_preis 			    as price
							,zlb.projektartikel_xd_id   as projArtId
    						,0							as  moq 
    					    ,zlb.subsys_art_nr			as subSys
    					    ,zlb.MRP 
    					    ,zlb.ststz  as vat
		  					 
						from 
							 zb_bestellung  zb
							,zb_lief_bestellung zlb 
							 
						where 1               = 1 
						AND   zb.tid          = zlb.tid
           
    
    					"""

  val qryForDsdOrdFilterHead = """
						 select        
    						 zb.eksg_xd_id          as eksg_id
              				,zb.hier_lfd            as stHier_lfd
              				,zb.hier_lfd_vl         as vlHier_lfd
              				,zb.lief_nr             as supNo
              				,zb.liefer_dat          as delDay
    					 from 
							 zb_bestellung  zb
												 
						where 1               = 1 
    					and  zb.BESTELL_TYP   = 'DSD'
    
    					"""

  val qryForSupName = """
      				select match_name as name from li_lieferant 
      			    where 1=1
      				and lief_nr = ?
      
      				"""
  
  val qryForDSDProjID = """ AND zb.projekt_xd_id is null"""
    //If we do not filter for orders in EXP, we cannot create a new order.
    //If there are orders which are IWO or Notified, then those orders should be loaded, otherwise, a new order should be created
    val qryForDsdOrdStatus = """ AND upper(zb.bestell_status) <> 'EXP' """
 
  /**
   * To get the possible orders list query
   */
  val getDsdOrdsListQuery = """
    			 select 
      				bestell_nr			as ordNo
      			   ,bestell_status 		as ordStatus
  				   ,bestell_dat 		as OrdDay
      			from
    			 	zb_bestellung 			zb
      			where 
      				zb.eksg_xd_id=?
      			--and zb.hier_lfd_vl=?
    			 	and zb.hier_lfd=?
    			 	and TRUNC(zb.liefer_dat)=?
    			 	and zb.lief_nr=?
      				and zb.bestell_typ=?
            and zb.projekt_xd_id is null
    			 """
  val getDsdOrdList="""
     select 
              bestell_nr      as ordNo
               ,bestell_status    as ordStatus
             ,liefer_dat     as delDay
            from
            zb_bestellung       zb
            WHERE 
            TRUNC(ZB.BESTELL_DAT)=TRUNC(sysdate) 
            and ZB.EKSG_XD_ID=?
            AND ZB.HIER_LFD=?
            and zb.projekt_xd_id is not null
              and zb.bestell_typ='DSD'
    
    """
  
  
  //get DSD Order List only with PUAR, SL, SID
  val getDsdOrdsListSimpleQuery = """
    			 select 
      				bestell_nr			as ordNo
      			   ,bestell_status 		as ordStatus
  				   ,bestell_dat 		as OrdDay
      			from
    			 	zb_bestellung 			zb
      			where 
      				zb.eksg_xd_id=?
      				and zb.hier_lfd_vl=?
    			 	and zb.hier_lfd=?
      				and zb.bestell_typ=?
            and zb.projekt_xd_id is null
    			 """  
    
  val findSalesLine = """
    			    Select
                    distinct sl.hier_lfd  hierlfd
      			   from	rt_vl2 sl
      			  where 
      				sl.vl=?
      				and trunc(sysdate) between sl.gueltig_ab and sl.gueltig_bis
    
    			 """
  val getDsdOrdStatus = """
      			select 
      				zb.bestell_status  as ordStatus
      			from 
							 zb_bestellung  zb
							,zb_lief_bestellung zlb 
							 
				where  
      					ROWNUM < 2 
						and   zb.tid          = zlb.tid
            			and   zb.bestell_typ ='DSD'
            			and   zb.bestell_nr=?
      
      					 """
  	
}//end of DSDOrdGlue