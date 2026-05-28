package net.metrosystems.ufm.sendmessage.entity

import net.metrosystems.ufm.sendmessage.SendMessageScreen
import net.metrosystems.base.persistence.DBGlue
import java.sql.PreparedStatement
import java.sql.ResultSet
import java.sql.SQLException
import net.metrosystems.base.web.RootApp
import net.metrosystems.base.util.DateUtil
import net.metrosystems.base.util.UFMLogger.log
import scala.collection.mutable.ListBuffer
import scala.collection.mutable.ArrayBuffer
import com.google.gson.Gson
import scala.collection.JavaConversions._
import scala.concurrent._
import ExecutionContext.Implicits.global
import net.metrosystems.base.web.session.RootSession
import java.sql.Connection
import net.metrosystems.base.web.welcome.entity.RecieveMessageEntity
import net.metrosystems.base.web.welcome.entity.UserPreferedData
import net.metrosystems.base.web.RootAppConstants
import net.metrosystems.ufm.common.util.UFMUtils
import java.util.Date
import java.sql.CallableStatement

@serializable
class SendMessageGlue(userData:UserPreferedData) extends DBGlue[MessageEntity] {
  
  def defaultMapping = (rs: ResultSet) => MessageEntity(
    new ArrayBuffer[String](),
  Set[Int](),
    rs.getString("To"),
    false,
    false,
    rs.getString("selStids"),
    new ListBuffer[Int](),
    rs.getString("hier_lfd"),
    rs.getDate("date"),
     rs.getString("headLine"),
    rs.getString("mesage"))

  def load(id: Int) = _load("", List(id)).head
  def save(entitiy: MessageEntity) = {}
  def update(entity: MessageEntity) = {}
  def loadAll = _load("", Nil)

  
  
  def saveMessage(selectedEntity:JsonMessageEntity,json:String):Int={
    
   val con = RootApp.datasource.getConnection()
    var result = 0
    var rs: ResultSet = null
    var pstmt: PreparedStatement = null
    var messageId=0
    try {
      
      pstmt = con.prepareStatement(InserMessageQuery)
       pstmt.setInt(1, selectedEntity.messageId)
      pstmt.setString(2, selectedEntity.headLine)
      pstmt.setString(3,json )
      pstmt.setString(4,userData.fromUser )
       pstmt.setInt(5, selectedEntity.priority.toInt)
      pstmt.setDate(6,DateUtil.toSqlDate(DateUtil.today))
      pstmt.setDate(7,DateUtil.toSqlDate(selectedEntity.relaventDate) )
      pstmt.setString(8, UFMUtils.trim(userData.userId, 12))
      pstmt.setTimestamp(9, DateUtil.utilDateToSqlTimestamp(new Date())) //START_DAT
      result = pstmt.executeUpdate()
    } catch {
      case sqlE: SQLException => {
        log.error("saveMessage failed for the parms user ID ", sqlE)
result = -1
      }
      case e: Throwable => {
        log.error("saveMessage failed for the parms", e)
result = -1
      }
    } finally {
      if (rs != null) rs.close()
      if (pstmt != null) pstmt.close()
      if (con != null) con.close()
    } //end of try       
    result
  }
  
  
  
  
  
  
  def getSeqValue():Int={
    val con = RootApp.datasource.getConnection()
    var result = 0
    var rs: ResultSet = null
    var pstmt: PreparedStatement = null
    var messageId=0
    try {
      rs = con.prepareStatement(getStoreRecordIDQry).executeQuery()
      if(rs.next){
       messageId= rs.getInt(1)
      }}
    catch {
      case sqlE: SQLException => {
        log.error("saveMessage failed for the parms[ user ID ", sqlE)

      }
      case e: Throwable => {
        log.error("saveMessage failed for the parms", e)

      }
    } finally {
      if (rs != null) rs.close()
      if (pstmt != null) pstmt.close()
      if (con != null) con.close()
    } //end of try       
    messageId
  }

  def getRecentMessages(): ListBuffer[RecieveMessageEntity] = {
    val con = RootApp.datasource.getConnection()
    var pstmt: PreparedStatement = null
    var lbEntities = new ListBuffer[RecieveMessageEntity]()
    var rs: ResultSet = null
    try {
      pstmt = con.prepareStatement(adminMessageQuery)
      rs = pstmt.executeQuery()
      while (rs.next()) {
        val oiGenEnty = RecieveMessageEntity(
          /**prio,message, id, subject, sender*/
          rs.getInt("id"),
          rs.getInt("prio"),
          rs.getString("sender"),
          rs.getString("subject"),
          rs.getString("message"),
     new Date( rs.getTimestamp("erst_dat").getTime)
          )
             
        lbEntities.append(oiGenEnty)
      }
      lbEntities = lbEntities.sortWith((a, b) => (if (a.id>b.id)true else false))
    } catch {
      case sqlE: SQLException => {
        log.error("  unable to load the getRecentMessages   due to sql exception", sqlE)
      }
      case e: Throwable => {
        log.error(" failed to load the getRecentMessages", e)
      }
    } finally {
      if (rs != null) rs.close();
      if (pstmt != null) pstmt.close()
      if (con != null) con.close()
    } //end of try       
    lbEntities
  }
  
  
  /**
   * To update the message read status based on ID
   * */
  def updateReadStatus(id: Int) = future{
    val con = RootApp.datasource.getConnection()
    var pstmt: PreparedStatement = null
    var stmt: CallableStatement = null
    var jsonMessage: String = ""
    var rs: ResultSet = null
    var gson = new Gson
    try {
      pstmt = con.prepareStatement(getMessageForUpdate)
      pstmt.setInt(1, id)
      rs = pstmt.executeQuery()
      if (rs.next) {
        jsonMessage = rs.getString("message")
      }

      if (!jsonMessage.isEmpty()) {
        try {
          val messageEntity = gson.fromJson(jsonMessage, classOf[JsonMessageEntity])
          if (userData.userRole == RootAppConstants.ONLY_STORE_USER)
            messageEntity.storesList.map(ele => { if (userData.storesList.contains(ele.sid.toInt)) ele.isread = "true" else "" })
          if (userData.userRole == RootAppConstants.ONLY_CB_USER)
            messageEntity.puarList.map(ele => { if (userData.puarList.contains(ele.puar.toInt)) ele.isread = "true" else "" })

          val updatedJsonMessage = gson.toJson(messageEntity)
          stmt = con.prepareCall("{? = call ZB480K01.zb_update_notif(?, ?)}")
          stmt.registerOutParameter(1, java.sql.Types.NUMERIC)
          stmt.setInt(2, id)
          stmt.setString(3, updatedJsonMessage)
          stmt.execute()
          val returnVal = stmt.getInt(1)
          returnVal match {
            case 0 => log.error("unable from/to convert from Json to entity")
            case 1 => log.info("message read status updated successfully")
          }
          // pstmt = con.prepareStatement(updateMessageQuery)
          /* pstmt.setString(1, updatedJsonMessage)
          pstmt.setInt(2, id)
          val updatedStatus = pstmt.executeUpdate()*/
          // log.info("message read status updated successfully: " + updatedStatus)
        } catch {
          case e: Exception => log.error("unable from/to convert from Json to entity", e)
        }
      }

    } catch {
      case sqlE: SQLException => {
        log.error("  unable to update Read Status  due to sql exception", sqlE)
      }
      case e: Throwable => {
        log.error(" failed to update Read Status ", e)
      }
    } finally {
      if (rs != null) rs.close();
      if (pstmt != null) pstmt.close()
      if (con != null) con.close()
    } //end of try       
  }// end updateReadStatus

  
  

  
    def getMessageEntities(isUnReadOnly:Boolean):List[RecieveMessageEntity]={  
    var con:Connection =null 
    var rs: ResultSet = null
    var pstmt:PreparedStatement=null
    var lbEntities = new ListBuffer[RecieveMessageEntity]()
    try{
      val messageQry = getNotificationMessageQry(isUnReadOnly)
      log.debug("getNotificationMessageQry : "+ messageQry)
      if(!messageQry.isEmpty()){
      con = RootApp.datasource.getConnection() 
      pstmt=con.prepareStatement(messageQry)    
      rs=pstmt.executeQuery()   
      while(rs.next()){
         val oiGenEnty = RecieveMessageEntity(
          /**prio,message, id, subject, sender*/
        rs.getInt("id"),
           rs.getInt("prio"),
           rs.getString("sender"),
           rs.getString("subject"),
           rs.getString("message"),
          rs.getDate("erst_dat")
            )
            lbEntities.append(oiGenEnty)     
      }   
      lbEntities=lbEntities.sortBy(ele => (ele.createdDate)).reverse
      lbEntities=lbEntities.sortBy(ele => ( - ele.colorCheck, - ele.id))
      }
    }catch {
      case e: Exception => {
     log.debug("sql exception"+e.printStackTrace())
      }
    } finally {     
      if (rs != null) rs.close()
      if(pstmt!=null)pstmt.close()  
      if (con != null) con.close()
    }
  lbEntities.toList
}
  
def getNotificationMessageQry(onlyUnRead:Boolean) = {
      userData.userRole match {
        case RootAppConstants.ADMIN_USER => adminMessageQuery
        case RootAppConstants.ONLY_CB_USER => puarMessageQuery + puarMesgWhereClause(userData.puarList,onlyUnRead)
        case RootAppConstants.ONLY_STORE_USER=> stMessageQuery + stMesgWhereClause(userData.storesList,onlyUnRead)
        case _ => ""
      }
      
    }
  

  
   val puarMessageQuery="""
     select distinct prio,message, id, subject, sender, erst_dat from (
      SELECT jt.* ,m.id, m.erst_dat
  FROM zb_notification_xd m,
       json_table(message, '$'
         COLUMNS (
           prio VARCHAR2(32 CHAR) PATH '$.priority',
          --  id VARCHAR2(32 CHAR) PATH '$.messageId',
             message VARCHAR2(4000 CHAR) PATH '$.message',
              subject VARCHAR2(500 CHAR) PATH '$.headLine',
              sender VARCHAR2(32 CHAR) PATH '$.from',
                      --ID VARCHAR2(32 CHAR) PATH '$.messageId',
          NESTED                      PATH '$.puarList[*]'
             COLUMNS (puar number PATH '$.puar',
                      val  VARCHAR2(20 CHAR) PATH '$.isread') ,                      
            NESTED                      PATH '$.targetPuars[*]'
             COLUMNS ( targetPuar Number path '$.targetPuar'  )                     
         )) AS "JT"
         where trunc(sysdate) between m.gueltig_ab and m.gueltig_bis
       )
                      where 1=1
                      and puar is not null
                     
                      """
  
  val stMessageQuery="""
    select distinct prio,message, id, subject, sender , erst_dat from (
      SELECT jt.* ,m.id , m.erst_dat
  FROM zb_notification_xd m,
       json_table(message, '$'
         COLUMNS (
           prio VARCHAR2(32 CHAR) PATH '$.priority',
         --   id VARCHAR2(32 CHAR) PATH '$.messageId',
             message VARCHAR2(4000 CHAR) PATH '$.message',
              subject VARCHAR2(500 CHAR) PATH '$.headLine',
              sender VARCHAR2(32 CHAR) PATH '$.from',
                      --ID VARCHAR2(32 CHAR) PATH '$.messageId',
         /* NESTED                      PATH '$.puarList[*]'
             COLUMNS (puar number PATH '$.puar',
                      val  VARCHAR2(20 CHAR) PATH '$.isread') */ 
                      
            NESTED                      PATH '$.storesList[*]'
             COLUMNS (bkz number PATH '$.sid',
                      val  VARCHAR2(20 CHAR) PATH '$.isread'
                      )
                      ,                      
            NESTED                      PATH '$.targetPuars[*]'
             COLUMNS ( targetPuar Number path '$.targetPuar'  )                      
         )) AS "JT"
         where trunc(sysdate) between m.gueltig_ab and m.gueltig_bis
       )
                      where 1=1
                       and bkz is not null
                   
                      """
  val adminMessageQuery = """
                       select distinct prio,message, id, subject, sender,erst_dat from (
      SELECT jt.* ,m.id, m.erst_dat
  FROM zb_notification_xd m,
       json_table(message, '$'
         COLUMNS (
           prio VARCHAR2(32 CHAR) PATH '$.priority',         
             message VARCHAR2(4000 CHAR) PATH '$.message',
              subject VARCHAR2(500 CHAR) PATH '$.headLine',
              sender VARCHAR2(32 CHAR) PATH '$.from'
              ,                      
            NESTED                      PATH '$.targetPuars[*]'
             COLUMNS ( targetPuar Number path '$.targetPuar'  ) 
                                         
         )) AS "JT"
      --   and trunc(sysdate) between m.gueltig_ab and m.gueltig_bis
      where trunc(sysdate) between m.gueltig_ab and m.gueltig_bis
       ) 
    """
  def puarMesgWhereClause(puarList:List[Int],onlyUnRead:Boolean)={
      var resultQuery = new StringBuffer()
      resultQuery.append(" AND puar IN( " + puarList.mkString(",")  + ")")
      onlyUnRead match {case true => resultQuery.append("and val = 'false'") ; case false => resultQuery.append("and val = 'true'")}
      resultQuery
    }
    
    def stMesgWhereClause(sidList:List[Int],onlyUnRead:Boolean)={
      var resultQuery = new StringBuffer()
      resultQuery.append(" AND bkz IN( " + sidList.mkString(",")  + ")")
      onlyUnRead match {case true => resultQuery.append("and val = 'false'") ; case false => resultQuery.append("and val = 'true'")}
      resultQuery
    }
    

  var updateQry = """
update zb_notification_xd set message = ?
  where id = ? and trunc(sysdate) between gueltig_ab and gueltig_bis """
  val getMessageForUpdate = """
    SELECT message  FROM zb_notification_xd where id = ? and trunc(sysdate) between gueltig_ab and gueltig_bis
    """

  
var updateMessageQuery="""
   update zb_notification_xd set message=? where id=?
   """
  
  var InserMessageQuery="""
     INSERT INTO zb_notification_xd(id,subject,message,sender,priority,gueltig_ab,gueltig_bis,erst_pers_nr,erst_dat) values(?,?,?,?,?,?,?,?,?)
    """
  
   val getStoreRecordIDQry = """SELECT zb_notification_seq.NEXTVAL FROM DUAL"""
  var getMessages="""
    select id ,priority as prio , sender,subject, message ,erst_dat from zb_notification_xd
    """

}