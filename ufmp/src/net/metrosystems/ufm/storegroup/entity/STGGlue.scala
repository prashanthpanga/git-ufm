package net.metrosystems.ufm.storegroup.entity

import net.metrosystems.base.persistence.DBGlue
import java.sql.ResultSet
import net.metrosystems.base.web.RootApp
import java.sql.SQLException
import net.metrosystems.base.util.UFMLogger.log
import scala.collection.mutable.ListBuffer
import scala.collection.mutable.HashMap
import java.sql.PreparedStatement

@serializable
class STGGlue(selFLEnty: STGFilterEntity) extends DBGlue[STGFlatEntity] {
  //puar:Int,projId:Int,hierLfd:Int,stgId:Int,StgName:String,stgDeatilsId:Int
  def defaultMapping = (rs: ResultSet) => {
    STGFlatEntity(rs.getInt("eksg_xd_id"),
      rs.getInt("projekt_xd_id"), rs.getInt("hier_lfd"), rs.getInt("group_id"), rs.getString("group_name"), rs.getInt("group_details_id"))
  }

  def load(id: Int) = loadAll.head
  def loadAll = Nil
  def save() = {}
  def update(entity: STGFlatEntity) = {}
  def save(entity: STGFlatEntity) = {}

  lazy val stMDMap = RootApp.proxyMD.getStoreInfoMap().values.map { st => (st.stNr, st.stHierLfd) } toMap
  lazy val eksgId = getEksgId(selFLEnty.puar)

  def getSTGFlatInfo() = {
   var list=List[STGFlatEntity]()
   try{
    val params = (if (selFLEnty.puar != 0) eksgId else 1) :: Nil
    log.info(getSTGInfoQry + params.mkString(","))
    list = _load(getSTGInfoQry, params)
   }catch {
      case sqlE: SQLException => log.error("getSTGFlatInfo() operation is  failed:", sqlE)
      case e: Exception       => log.error("getSTGFlatInfo() operation is  failed:", e)
    }
    list
  } // end of getSTGFlatInfo()
  
   def getSTGFlatInfo4Pre() = {
   var list=List[STGFlatEntity]()
   try{
    val params = (if (selFLEnty.puar != 0) eksgId else 1) :: Nil
    log.info(getSTGInfoQry4Pre + params.mkString(","))
    list = _load(getSTGInfoQry4Pre,Nil)
   }catch {
      case sqlE: SQLException => log.error("getSTGFlatInfo() operation is  failed:", sqlE)
      case e: Exception       => log.error("getSTGFlatInfo() operation is  failed:", e)
    }
    list
  } // end of getSTGFlatInfo()
  
  
  
  

  /**Store entites preparation */
  def prepareStoreEntites(): List[STGStoreEntity] = {
    val stgFlatList = getSTGFlatInfo
    val slGroup = (0, RootApp.vl.toString())
    val groupStoreIdMap = HashMap[Int, Int]()
    val storeGroupList = (stgFlatList.map(ele=> (ele.stgId, ele.StgName)).+:(slGroup)).distinct
    stgFlatList.filter(_.hierLfd != 0).flatMap(ele => groupStoreIdMap.+=(ele.hierLfd -> ele.stgId))

    def createStoreEntity(stInfo: (Int, Int)): STGStoreEntity = {
      val stEnty = STGStoreEntity(stInfo._1, stInfo._2)
      val enabledGroup = checkGroupEnabled(stInfo._2, groupStoreIdMap)
      stEnty.stGroupList.++=(prepareGroupEntites(enabledGroup, storeGroupList))
      stEnty._selectedSGId = enabledGroup._2;stEnty.prevSelectedSGId = enabledGroup._2
      stEnty
    } // end of createStoreEntity()
    stMDMap.map(ele => { createStoreEntity(ele) }).toList.sortBy(_.sid)
  } // end of prepareStoreEntites()
  
  
  def checkGroupEnabled(stHierLfd: Int, groupStoreIdMap: HashMap[Int, Int]) = { (stHierLfd, groupStoreIdMap.getOrElse(stHierLfd, 0)) } // end of checkGroupEnabled()
  def prepareGroupEntites(storeInfo: (Int, Int), storeGroupList: List[(Int, String)]): List[StoreGroupEntity] = {
    storeGroupList match {
      case head :: tail => StoreGroupEntity(head._1, head._2, (storeInfo._2 == head._1)) :: prepareGroupEntites(storeInfo, tail)
      case Nil          => Nil
    }

  } // end of prepareGroupEntites()
  
  
  def saveGroupEntites(stgList:ListBuffer[STGStoreEntity]):Int={
    val con = RootApp.datasource.getConnection
    val delStoreList = stgList.filter(_.prevSelectedSGId != 0)
    var pstmtIns:PreparedStatement = null
    var pstmtDel:PreparedStatement = null
    var result = 0
    try{
      pstmtIns = con.prepareStatement(insStoreQry)
      pstmtDel = con.prepareStatement(delStoreQry)
      delStoreList.foreach(ele=> {
        pstmtDel.setInt(1,ele.prevSelectedSGId)
        pstmtDel.setInt(2,ele.hierLfd)
        pstmtDel.addBatch()
        
      })
     if(delStoreList.size > 0) pstmtDel.executeBatch()
     
     stgList.filter(_.selectedSGId != 0).foreach(ele=> {
        pstmtIns.setInt(1,ele.selectedSGId)
        pstmtIns.setInt(2,ele.hierLfd)
        pstmtIns.setString(3,selFLEnty.userId)
        pstmtIns.setString(4,selFLEnty.userId)
        pstmtIns.addBatch()
        
      })
      if(stgList.size>0) pstmtIns.executeBatch()
      result = 1
    }catch{
      case sqlEx:SQLException => log.error("saveGroupEntites() operation is  failed:", sqlEx);throw sqlEx
      case ex:Exception => log.error("saveGroupEntites() operation is  failed:", ex); throw ex
    }finally{
      if(pstmtIns != null) pstmtIns.close
      if(pstmtDel != null) pstmtDel.close
      if(con != null) con.close
    }
    result
    
  }
  
  def deleteStoreGroupEntites(stgList:ListBuffer[StoreGroupEntity]):Int={
    val con = RootApp.datasource.getConnection
    var pstmtDelParent:PreparedStatement = null
    var pstmtDelChild:PreparedStatement = null
    var result = 0
    try{
      pstmtDelChild = con.prepareStatement("delete from zb_price_group_details where group_id=?")
      pstmtDelParent = con.prepareStatement("delete from zb_price_group where group_id= ?")
      stgList.foreach(ele=> {
        pstmtDelChild.setInt(1,ele.groupId)
        pstmtDelChild.addBatch()
        
      })
     if(stgList.size > 0) pstmtDelChild.executeBatch()
     
     stgList.foreach(ele=> {
        pstmtDelParent.setInt(1,ele.groupId)
        pstmtDelParent.addBatch()
        
      })
      if(stgList.size>0) pstmtDelParent.executeBatch()
      result = 1
    }catch{
      case sqlEx:SQLException => log.error("deleteStoreGroupEntites() operation is  failed:", sqlEx);throw sqlEx
      case ex:Exception => log.error("deleteStoreGroupEntites() operation is  failed:", ex); throw ex
    }finally{
      if(pstmtDelChild != null) pstmtDelChild.close
      if(pstmtDelParent != null) pstmtDelParent.close
      if(con != null) con.close
    }
    result
    
  }

  /** To fetch the store groups information to show in the VKPM screen*/
  def getAllGroupsinfo(): List[(Int, Int, String)] = {
    var groupInfoList =  List[(Int, Int, String)]()
    try {
      val params = eksgId :: Nil
      log.info(getSTGInfoQry + params.mkString(","))
      val list = _load(getSTGInfoQry4VKPM, params)
     groupInfoList =list.map(ele => (ele.projId, ele.stgId, ele.StgName)).distinct
    } catch {
      case sqlE: SQLException => log.error("getAllGroupsinfo() operation is  failed:", sqlE)
      case e: Exception       => log.error("getAllGroupsinfo() operation is  failed:", e)
    }
    groupInfoList
  }
  
  
  
  
  
  
  /** To fetch the store groups information to show in the VKPM screen*/
  def getAllGroupsinfo4PRE(): List[(Int, Int, String)] = {
    var groupInfoList =  List[(Int, Int, String)]()
    try {
      val params = eksgId :: Nil
      log.info(getSTGInfoQry4VPRE + params.mkString(","))
      val list = _load(getSTGInfoQry4VPRE, params)
     groupInfoList =list.map(ele => (ele.projId, ele.stgId, ele.StgName)).distinct
    } catch {
      case sqlE: SQLException => log.error("getAllGroupsinfo() operation is  failed:", sqlE)
      case e: Exception       => log.error("getAllGroupsinfo() operation is  failed:", e)
    }
    groupInfoList
  }
  
  
  

  /**Get EksgId by using puar */
  def getEksgId(puar: Int): Int = {
    val con = RootApp.datasource.getConnection
    val pStmt = con.prepareStatement("select eksg_xd_id from zb_eksg_xd where eksg = ?")
    var rs: ResultSet = null
    var eksgId = 0
    try {
      log.debug("getEksgId() : select eksg_xd_id from zb_eksg_xd where eksg =?")

      pStmt.setInt(1, puar)
      rs = pStmt.executeQuery()
      while (rs.next()) {
        eksgId = rs.getInt("eksg_xd_id")
      } //end of while  
    } catch {
      case sqlE: SQLException => {
        log.error("getEksgId() operation is  failed:", sqlE)
      }
      case e: Exception => {
        log.error("getEksgId() operation is failed:", e)
      }
    } finally {
      if (pStmt != null) pStmt.close()
      if (rs != null) rs.close()
      if (con != null) con.close
    } //end of finally
    eksgId
  } //end of getEksgId

  /**Adding New Storegroup in DB */
  def addNewStoreGroup(stgrpName: String) = {
    var result = 0
    var rs: ResultSet = null
    var prst: PreparedStatement = null
    val con = RootApp.datasource.getConnection
    try {
      con.setAutoCommit(false)
      prst = con.prepareStatement("insert into zb_price_group(group_id, group_name, projekt_xd_id, eksg_xd_id, erst_pers_nr, erst_dat, aend_pers_nr, letz_aend_dat,type) values( ZB_PRICE_GROUP_ID_SEQ.nextval,?,?,?,?,sysdate,?,sysdate,?)")
      prst.setString(1, stgrpName)
      prst.setInt(2, selFLEnty.projektID)
      prst.setInt(3, eksgId)
      prst.setString(4, selFLEnty.userId)
      prst.setString(5, selFLEnty.userId)
      prst.setString(6, selFLEnty.OrdType)
      result = prst.executeUpdate()
      con.commit()
      
    } catch {
      case sqlE: SQLException => {
        log.error("addNewStoreGroup() operation is  failed:", sqlE)
      }
      case e: Exception => {
        log.error("addNewStoreGroup() operation is failed:", e)
      }
    } finally {
      if (prst != null) prst.close()
      if (rs != null) rs.close()
      if (con != null) con.close
    } // end of finally
    result
  } // end of addNewStoreGroup()

  /**Delete Selected Storegroup in DB */
  def deleteStoreGroup() = {}
  
  val insStoreQry = """ Insert into zb_price_group_details (GROUP_DETAILS_ID,GROUP_ID,HIER_LFD,ERST_PERS_NR,ERST_DAT,AEND_PERS_NR,LETZ_AEND_DAT) 
values (ZB_PRICE_GROUP_DETAILS_ID_SEQ.nextval,?,?,?,sysdate,?,sysdate) """
  val delStoreQry = """ delete from zb_price_group_details where group_id= ? and hier_lfd = ? """

  val getSTGInfoQry = """
  SELECT g.eksg_xd_id,g.projekt_xd_id,g.group_id, g.group_name, gd.group_details_id, gd.hier_lfd 
  FROM zb_price_group g, zb_price_group_details gd 
  WHERE g.group_id = gd.group_id(+)
    """ + selFLEnty.getFilterQry
    
     val getSTGInfoQry4Pre = """
  SELECT g.eksg_xd_id,g.projekt_xd_id,g.group_id, g.group_name, gd.group_details_id, gd.hier_lfd 
  FROM zb_price_group g, zb_price_group_details gd 
  WHERE g.group_id = gd.group_id(+)
    """ 
    
   val getSTGInfoQry4VKPM = """
  SELECT g.eksg_xd_id,g.projekt_xd_id,g.group_id, g.group_name, gd.group_details_id, gd.hier_lfd 
  FROM zb_price_group g, zb_price_group_details gd 
  WHERE g.group_id = gd.group_id(+)
  and g.eksg_xd_id =?
  and nvl(g.type,'Price') = 'Price'
    """
   
   
   val getSTGInfoQry4VPRE =  """
     SELECT g.eksg_xd_id,g.projekt_xd_id,g.group_id, g.group_name, gd.group_details_id, gd.hier_lfd 
  FROM zb_price_group g, zb_price_group_details gd 
  WHERE g.group_id = gd.group_id(+)
  and g.eksg_xd_id =?
  and nvl(g.type,'Price') = 'Pre-Order'
  """


}