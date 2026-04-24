package net.metrosystems.ufm.suppliercommunication.entity
import java.sql.{PreparedStatement,SQLException,Connection,CallableStatement,ResultSet}
import java.math.{BigDecimal => JBigDecimal,BigInteger => JBigInteger}
import java.util.Date
import scala.annotation.serializable
import scala.collection.mutable.ListBuffer
import net.metrosystems.base.persistence.DBGlue
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.util.DateUtil
import net.metrosystems.base.web.RootAppConstants
import scala.collection.JavaConversions._
import net.metrosystems.ufm.common.util.UFMUtils
import net.metrosystems.base.web.RootApp


@serializable
class SCDSDGlue(filterEnty: SCFilterEntity) extends DBGlue[SCEntity] {

  def defaultMapping = (rs: ResultSet) => SCEntity(rs.getInt("supNo"),
    rs.getString("supName"),
    rs.getString("supEmail"),
    rs.getString("supFaxCode"),
    rs.getString("supFax"),
    rs.getBoolean("supEdi"),
    rs.getString("addressStreet"),
    rs.getString("houseNumber"),
    rs.getString("postalCode"),
    rs.getString("city"),
    rs.getString("supComment"),
    rs.getString("ordNo"),
    rs.getString("dcNo"))

  def load(id: Int) = _load("", List(id)).head
  def save(entitiy: SCEntity) = {}
  def update(entity: SCEntity) = {}
  def loadAll = _load("", Nil)
  
   lazy val getSCHelperGlue = new SCHelperGlue(filterEnty)
  
  /**Get DSD Order Articles from list*/	
  
  def getDsdOrderArticles(orderNumber: String, con: Connection): ListBuffer[OrderArticleEntity] = {
    var pstmt: PreparedStatement = null
    var rs : java.sql.ResultSet = null
    try {
      var orderdArticleData = ListBuffer[OrderArticleEntity]()
      if (orderNumber != null) {
        pstmt = con.prepareStatement(dsdOrderArticles)
        log.debug("GetDsdOrderArticles"+dsdOrderArticles)
        pstmt.setString(1, orderNumber)
        pstmt.setString(2, RootAppConstants.ORDER_TYPE_DSD_ORDER_STRING_UFMPLUS)
        rs = pstmt.executeQuery()
        
        while (rs.next()) {
          val entity: OrderArticleEntity = OrderArticleEntity()
          entity.articleNumber_=(rs.getInt(1))
          entity.variantNumber_=(rs.getInt(2))
          entity.bundleNumber_=(rs.getInt(3))
          entity.supplierNumber_=(rs.getInt(4))
          entity.actualQuantity_=(rs.getBigDecimal(5))
          entity.actualBuyingPrice_=(rs.getBigDecimal(6))
          entity.deliveryDate_=(rs.getDate(7))
          entity.orderDate_=(rs.getDate(8))
          entity.orderNumber_=(rs.getBigDecimal(9))
          entity.orderStatus_=(rs.getString(10))
          entity.hierarchyNumber_=(rs.getInt(11))
          entity.puar_=(rs.getBigDecimal(14).toBigInteger())
          entity.MRPPrice=(rs.getBigDecimal("mrp"))
          entity.VAT=(rs.getBigDecimal("ststz"))
          val hsn=rs.getString("hsn")
          if(hsn !=null && hsn.length > 4)
          entity.HSN=hsn.substring(0,4)
          else
            entity.HSN=hsn
          entity.SGST=(rs.getBigDecimal("sgst"))
          entity.CGST=(rs.getBigDecimal("cgst"))
          entity.IGST=(rs.getBigDecimal("igst"))
          entity.CESS=(rs.getBigDecimal("cess"))
          orderdArticleData.+=(entity)
        }
       orderdArticleData = getSCHelperGlue.findEmptiesForOrderArticles(orderdArticleData, null, con)
       orderdArticleData = getSCHelperGlue.findAdditionalOrderArticleData(orderdArticleData, JBigInteger.valueOf(filterEnty.supNo.toLong), 0, false, filterEnty.ordDate, RootApp.vl_HierLfd, null, filterEnty.deliveryDate, false, null, RootAppConstants.DSD_TYP, con)
      }
      
      if(!orderdArticleData.isEmpty && orderdArticleData.head.deliveryDate != null && !DateUtil.isSameDay(orderdArticleData.head.deliveryDate,filterEnty.deliveryDate )){
        log.info("DSD order delivery date is different from Date saved in Database. Delivery date in SC is " +DateUtil.df.format(filterEnty.deliveryDate) +" Date saved in Database is "+DateUtil.df.format(orderdArticleData.head.deliveryDate) )
        filterEnty.deliveryDate_=(orderdArticleData.head.deliveryDate)
      }
      
      orderdArticleData
    } //end of try
    catch {
      case sqlE: SQLException => {
        log.error("getDsdOrderArticles has failed")
        throw sqlE
      }
      case e: Throwable => {
        log.error("getDsdOrderArticles has failed")
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close()
      if (rs != null) rs.close()
    }

  }
  
  
  /**Get DSD Order Articles from list*/ 
  
  def getDsdOrderArticlesForNewType(suppNums:StringBuffer, proId:String,delDate:Date,storeId:Int, cutOff:Int, con: Connection): ListBuffer[OrderArticleEntity] = {
    var pstmt: PreparedStatement = null
    var rs : java.sql.ResultSet = null
    try {
      var orderdArticleData = ListBuffer[OrderArticleEntity]()
      var dsdOrderArticlesForNewDsd =""
  
      if(filterEnty.isFromPreOrder)  dsdOrderArticlesForNewDsd =getdsdOrderArticlesForNewDsdTypeForPreOrder(suppNums.toString())
      else dsdOrderArticlesForNewDsd=getdsdOrderArticlesForNewDsdType(suppNums.toString())
        pstmt = con.prepareStatement(dsdOrderArticlesForNewDsd)
        log.debug("getdsdOrderArticlesForNewDsdType"+dsdOrderArticlesForNewDsd)
        pstmt.setString(1, proId)
        pstmt.setDate(2, DateUtil.toSqlDate(delDate))
        pstmt.setInt(3, storeId)
        pstmt.setInt(4,cutOff)
        if(filterEnty.isFromPreOrder) pstmt.setInt(5,filterEnty.preOrderID)
        rs = pstmt.executeQuery()
        while (rs.next()) {
          val entity = OrderArticleEntity()
          entity.articleNumber_=(rs.getInt(1))
          entity.variantNumber_=(rs.getInt(2))
          entity.bundleNumber_=(rs.getInt(3))
          entity.supplierNumber_=(rs.getInt(4))
          entity.actualQuantity_=(rs.getBigDecimal(5))
          entity.actualBuyingPrice_=(rs.getBigDecimal(6))
          entity.deliveryDate_=(rs.getDate(7))
          entity.orderDate_=(rs.getDate(8))
          entity.orderNumber_=(rs.getBigDecimal(9))
          entity.orderStatus_=(rs.getString(10))
          entity.hierarchyNumber_=(rs.getInt(11))
          entity.storeNumber_=(rs.getBigDecimal("strlfd").toBigInteger())
          entity.puar_=(rs.getBigDecimal(14).toBigInteger())
          entity.MRPPrice=(rs.getBigDecimal("mrp"))
          entity.VAT=(rs.getBigDecimal("ststz"))
          entity.HSN=(rs.getString("hsn"))
          entity.SGST=(rs.getBigDecimal("sgst"))
          entity.CGST=(rs.getBigDecimal("cgst"))
          entity.IGST=(rs.getBigDecimal("igst"))
          entity.CESS=(rs.getBigDecimal("cess"))
          orderdArticleData.+=(entity)
        }
      orderdArticleData = getSCHelperGlue.findEmptiesForOrderArticles(orderdArticleData, null, con)
       orderdArticleData = getSCHelperGlue.findAdditionalOrderArticleData(orderdArticleData, JBigInteger.valueOf(filterEnty.supNo.toLong), 0, false, filterEnty.ordDate, RootApp.vl_HierLfd, null, filterEnty.deliveryDate, false, null, RootAppConstants.DSD_TYP, con)
      
      
      if(!orderdArticleData.isEmpty && orderdArticleData.head.deliveryDate != null && !DateUtil.isSameDay(orderdArticleData.head.deliveryDate,filterEnty.deliveryDate )){
        log.info("DSD order delivery date is different from Date saved in Database. Delivery date in SC is " +DateUtil.df.format(filterEnty.deliveryDate) +" Date saved in Database is "+DateUtil.df.format(orderdArticleData.head.deliveryDate) )
        filterEnty.deliveryDate_=(orderdArticleData.head.deliveryDate)
      }
      orderdArticleData
    } //end of try
    catch {
      case sqlE: SQLException => {
        log.error("getDsdOrderArticles has failed")
        throw sqlE
      }
      case e: Throwable => {
        log.error("getDsdOrderArticles has failed")
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close()
      if (rs != null) rs.close()
    }

  }
  /**
   * Performs export functionality
   */
  
  def exportDsdOrder(ordNo:Long, con:Connection) = {
    var stmt: CallableStatement = null
    try {
      stmt = con.prepareCall("{? = call ZB150K01.EXPORT_153_DSD(?,?,?,?,?,?)}")
      log.debug(" expDsdOrd: procedure  { ? = call ZB150K01.EXPORT_153_DSD(?,?,?,?,?,?)} ")
      log.debug("Export a DSD order with Order day : " + DateUtil.toSqlDate())
      //set out parameters
      stmt.registerOutParameter(1, java.sql.Types.VARCHAR)
      //set Input parameters
      stmt.setLong(2, ordNo)
      stmt.setDate(3, DateUtil.toSqlDate())
      stmt.setDate(4, DateUtil.toSqlDate(filterEnty.deliveryDate))
      stmt.setInt(5, filterEnty.slNo)
      stmt.setInt(6, filterEnty.storeHierNo)
      stmt.setInt(7, filterEnty.puar)
      // Execute the procedure call 
      stmt.execute()
      val msg = stmt.getString(1)
      msg
    } catch {
      case sqlE: SQLException => {
        log.error("exportDsdOrder() operation isfailed")
        throw sqlE
      }
      case e: Exception => {
        log.error("exportDsdOrder() operation is failed")
        throw e
      }
    } finally {
      if (stmt != null) stmt.close()
    } //end of finally
  } //end of exportDsdOrder
 
  /**Update the  Order Date with current  Date of SCDSDGlue*/
  
  def updateOrderDate(orderNr: JBigInteger, con: Connection) {
    var pstmt: PreparedStatement = null
    try {
      pstmt = con.prepareStatement(updateOrdDateQry)
      pstmt.setDate(1, DateUtil.getCutOffDate)
      pstmt.setString(2, UFMUtils.trim(filterEnty.userID, 12))
      pstmt.setString(3, orderNr.toString())
      pstmt.executeUpdate()
    } catch {
      case e: Exception => log.error("Update Order Date has Failed")
      throw e
    } finally {
      if (pstmt != null) pstmt.close()
    }
  }
  
  /** This method used to update DSD order with new status*/
  
  def updateDSDOrderStatus(ordNum: Long, newStatus: String, con: Connection,isVTOService:Boolean=false) {
    var result = 0
    var pstmt: PreparedStatement = null
    var pstmtChild: PreparedStatement = null
    try {
      pstmt = con.prepareStatement(UpdOrdStatusInZB_BestellungQuery)
      log.debug(" DSDUpdateOrdStatusQuery : " + UpdOrdStatusInZB_BestellungQuery)
      pstmt.setString(1, newStatus) // new Status
      pstmt.setString(2,  UFMUtils.trim(filterEnty.userID,12)) // updated persion
      pstmt.setLong(3, ordNum) // order num
      result = pstmt.executeUpdate()
      if(isVTOService){
        pstmtChild= con.prepareStatement(updDSDChildQuery)
       log.debug(" DSDUpdateOrdStatusQuery for VTO WWS : " + updDSDChildQuery)
      pstmtChild.setString(1, RootAppConstants.STATUS_WWS) // new Status
      pstmtChild.setString(2,  UFMUtils.trim(filterEnty.userID,12)) // updated persion
      pstmtChild.setLong(3, ordNum) // order num
      result = pstmtChild.executeUpdate()
      }
      
    } catch {
      case sqlE: SQLException => {
        log.error("updateDSDOrderStatus() SQL operation is failed")
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("updateDSDOrderStatus() operation is failed")
        result = -1
        throw e
      }
    } finally {
    if (pstmt != null) pstmt.close()
    if (pstmtChild != null) pstmtChild.close()
    } //end of try
    result
  } // End of updateDSDOrderStatus
  
 def getGSTStrSuppRegNos(dsdArt: OrderArticleEntity, suppNo: Int, sId: Int, date: Date,con: Connection):(String,String)= {
     var stmt: CallableStatement = null 
     var strRegNo= new String()
     var suppRegNo= new String()
     try{
          stmt = con.prepareCall("{  call tx900gst.GET_BUYING_GST(?, ?, ?, ?,?, ?, ?, ?,?, ?, ?, ?,?, ?, ?, ?,?,?,?,?)}")
          log.debug(" setGSTExtraArtInfo: procedure  call tx900gst.GET_BUYING_GST(?, ?, ?, ?,?, ?, ?, ?,?, ?, ?, ?,?, ?, ?, ?,?,?,?,?)} ")
          
        /* set the input values */
        stmt.setInt(1, dsdArt.articleNumber)
        stmt.setInt(2, suppNo)
        stmt.setInt(3, sId)
        stmt.setDate(4,DateUtil.toSqlDate(date))
        
        stmt.registerOutParameter(5, java.sql.Types.INTEGER)        
        stmt.registerOutParameter(6, java.sql.Types.INTEGER)
        stmt.registerOutParameter(7, java.sql.Types.INTEGER)
        stmt.registerOutParameter(8, java.sql.Types.INTEGER)
        stmt.registerOutParameter(9, java.sql.Types.INTEGER)
        stmt.registerOutParameter(10, java.sql.Types.INTEGER)
        stmt.registerOutParameter(11, java.sql.Types.INTEGER)        
        stmt.registerOutParameter(12, java.sql.Types.INTEGER)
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
        
        strRegNo= stmt.getString(19)
        suppRegNo = stmt.getString(20)
          
        }catch {
          case sqlE:SQLException => { 
        log.error("setGSTExtraArtInfo() failed:" ,sqlE)
         throw sqlE
          }
          case e:Exception => {
        log.error("setGSTExtraArtInfo() failed:" ,e)
         throw e
          }
        } finally {
          if (stmt != null) stmt.close()
                      
        }//end of finally
        (strRegNo,suppRegNo)
  } 

  
  def getdsdOrderArticlesForNewDsdType(suppNrs: String):String={
    val dsdOrderArticlesForNewDsdType="""SELECT DISTINCT zlb.art_nr,
                        zlb.var, 
                        zlb.gebi_nr,
                        zb.lief_nr,
                        zlb.soll_menge,
                        zlb.ek_preis_eur,
                        zb.liefer_dat,
                        zb.bestell_dat,
                        zb.bestell_nr, 
                        zb.bestell_status,
                        vl.hier_lfd,
                        zb.hier_lfd strlfd, 
                        zlb.projektartikel_xd_id,
                        eksg.eksg_xd_id,
                        eksg.eksg,
                        zlb.mrp,
                        zlb.ststz,
                        zlb.hsn,
                        zlb.cgst,
                        zlb.sgst,
                        zlb.igst,
                        zlb.cess
                         
                      FROM zb_bestellung zb, 
                         zb_lief_bestellung zlb, 
                         zb_projekte_vl_xd proj_vl, 
                         zb_vl vl,zb_projekte_xd proj, 
                         zb_eksg_xd eksg 
                      WHERE
                          vl.vl_id = proj_vl.vl_id
                         AND proj.projekt_xd_id = proj_vl.projekt_xd_id 
                         AND proj.eksg_xd_id = eksg.eksg_xd_id
                         AND zb.eksg_xd_id =  eksg.eksg_xd_id
                         AND zb.BESTELL_DAT=trunc(sysdate) 
                         AND zb.tid = zlb.tid
                         AND zb.bestell_typ = 'DSD'
                         and zb.projekt_xd_id=?
                         and zb.liefer_dat=?
                         and zb.hier_lfd=?
                         and zb.bestell_status in('IWO','RUN','EPR')
                          and zb.erste_zweite_lief_kz=?
                         and zb.lief_nr in (""" + suppNrs + """)
                         AND zlb.soll_menge is not null
                         AND zlb.soll_menge > 0
                      ORDER BY zb.bestell_nr"""
    dsdOrderArticlesForNewDsdType
  }
  
  
  def getdsdOrderArticlesForNewDsdTypeForPreOrder(suppNrs: String):String={
    val dsdOrderArticlesForNewDsdType="""SELECT DISTINCT zlb.art_nr,
                        zlb.var, 
                        zlb.gebi_nr,
                        zb.lief_nr,
                        zlb.soll_menge,
                        zlb.ek_preis_eur,
                        zb.liefer_dat,
                        zb.bestell_dat,
                        zb.bestell_nr, 
                        zb.bestell_status,
                        vl.hier_lfd,
                        zb.hier_lfd strlfd, 
                        zlb.projektartikel_xd_id,
                        eksg.eksg_xd_id,
                        eksg.eksg,
                        zlb.mrp,
                        zlb.ststz,
                        zlb.hsn,
                        zlb.cgst,
                        zlb.sgst,
                        zlb.igst,
                        zlb.cess
                         
                      FROM zb_bestellung zb, 
                         zb_lief_bestellung zlb, 
                         zb_projekte_vl_xd proj_vl, 
                         zb_vl vl,zb_projekte_xd proj, 
                         zb_eksg_xd eksg 
                      WHERE
                          vl.vl_id = proj_vl.vl_id
                         AND proj.projekt_xd_id = proj_vl.projekt_xd_id 
                         AND proj.eksg_xd_id = eksg.eksg_xd_id
                         AND zb.eksg_xd_id =  eksg.eksg_xd_id
                         AND zb.BESTELL_DAT=trunc(sysdate) 
                         AND zb.tid = zlb.tid
                         AND zb.bestell_typ = 'DSD'
                         and zb.projekt_xd_id=?
                         and zb.liefer_dat=?
                         and zb.hier_lfd=?
                         and zb.bestell_status in('IWO','RUN','EPR','NEW')
                          and zb.erste_zweite_lief_kz=?
                          and zb.markt_bestell_xd_id=?
                         and zb.lief_nr in (""" + suppNrs + """)
                         AND zlb.soll_menge is not null
                         AND zlb.soll_menge > 0
                      ORDER BY zb.bestell_nr"""
    dsdOrderArticlesForNewDsdType
  }
  
  val UpdOrdStatusInZB_BestellungQuery = """
    
		  UPDATE zb_bestellung
				  		set bestell_status	 =?, 
				  		aend_pers_nr		 = ? ,
				  		letz_aend_dat		 = sysdate
		  				WHERE bestell_nr IN ( ?)
    """
  val updDSDChildQuery="""
     UPDATE zb_lief_bestellung
				  		set artikel_status	 =?, 
				  		aend_pers_nr		 = ? ,
				  		letz_aend_dat		 = sysdate
		  				WHERE bestell_nr IN ( ?)
						AND soll_menge is not null
		  				and soll_menge>0
    
    """
  val dsdOrderArticles = """ SELECT DISTINCT zlb.art_nr,
  											zlb.var, 
    										zlb.gebi_nr,
    										zb.lief_nr,
    										zlb.soll_menge,
    										zlb.ek_preis_eur,
    										zb.liefer_dat,
    										zb.bestell_dat,
    										zb.bestell_nr, 
  											zb.bestell_status,
    										vl.hier_lfd, 
  											zlb.projektartikel_xd_id,
    										eksg.eksg_xd_id,
  											eksg.eksg,
                        zlb.mrp,
                        zlb.ststz,
                        zlb.hsn,
                        zlb.cgst,
                        zlb.sgst,
                        zlb.igst,
                        zlb.cess
    										 
  										FROM zb_bestellung zb, 
    										 zb_lief_bestellung zlb, 
    										 zb_projekte_vl_xd proj_vl, 
  											 zb_vl vl,zb_projekte_xd proj, 
    										 zb_eksg_xd eksg 
  										WHERE zb.bestell_nr IN (?) 
  											 AND vl.vl_id = proj_vl.vl_id
  											 AND proj.projekt_xd_id = proj_vl.projekt_xd_id 
  											 AND proj.eksg_xd_id = eksg.eksg_xd_id
  											 AND zb.eksg_xd_id =  eksg.eksg_xd_id 
  											 AND zb.tid = zlb.tid
  											 AND zb.bestell_typ = ?
  											 AND zlb.soll_menge is not null
  											 AND zlb.soll_menge > 0
  										ORDER BY zb.bestell_nr 
    					"""

    val updateOrdDateQry = """ update zb_bestellung  
      									set bestell_dat =?, 
      									  aend_pers_nr = ? ,
      									  letz_aend_dat = sysdate 
      								where bestell_nr= ? 
    						"""
  


}//end of SCDSDGlue