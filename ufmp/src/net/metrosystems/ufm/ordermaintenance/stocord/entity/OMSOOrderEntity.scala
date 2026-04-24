package net.metrosystems.ufm.ordermaintenance.stocord.entity

import java.util.Date
import scala.collection.mutable.HashMap
import net.metrosystems.base.util.StateChange
import net.metrosystems.base.util.StateChangeType
import net.metrosystems.ufm.common.calc.ArtVarGeb
import scala.collection.mutable.ListBuffer
import net.metrosystems.base.web.RootAppConstants._
import net.metrosystems.base.util.DateUtil.{isHistoryDate}
import net.metrosystems.base.util.DateUtil

/**
 * An entity which holds order information.
 */
@serializable
case class OMSOOrderEntity (   var ordNo: Int,
                             var ordType: String,  
                             var ordDay: Date,
                             var delDay: Date,
                             var suppNo: Int,
                             var suppName:String,
                             var dcNo: Int,
                             var tid: Int,
                             var projectId: Long,
                             var ordStatus: String,
                             var isSelected: Boolean = false
		                     ) extends StateChange {
		
  var readGlue = new OMSOReadGlue(None)
  var oldDelDay: Date = null
  var orgDelDay: Date = null
  var isGIExists :Boolean = false
  var liDistStatus = ListBuffer[String]()
  var liDistDelDay = new ListBuffer[Date]
  var saveChanges:Boolean=false
  var statusWWS:Int=0
  var isDeleteDist : Boolean =false
  var vorbest_id = 0l
  var linkedOrdnrs  = ListBuffer[Long]()
  var linkedOrds  = ListBuffer[OMSOOrderEntity]()
  var isOrdExistInList = false
  
  
  /* Get the articles and set the selected dc no */
  lazy val _articles  = {
    val arts = readGlue.getArticles(tid)
    arts.foreach(_.selDc_=(Option(dcNo)))
    arts
  }
  
  def articles = _articles
  def articles_=(lb: ListBuffer[OMSOArticleEntity]): Unit = {  
    _articles.clear()
    _articles.appendAll(lb)
    _articles.foreach(_.selDc_=(Option(dcNo)))
  }
  
  def reloadArticles():Unit = {
    _articles.clear()
    _articles.appendAll(readGlue.getArticles(tid))
    _articles.foreach(_.selDc_=(Option(dcNo)))
  }
   
  /**
   * Filter the articles based on the given istate change and return the list
   */
  
  def getArticles(changeType:StateChangeType.Value):ListBuffer[OMSOArticleEntity] = articles.filter(_.getChangeType == changeType)

  /**
   * To know whether order can be deleted or not
   * @return true - if delete, false otherwise.
   *
   */
  def canDelete() : Boolean = !(articles.filterNot(ele=>ele.artStatus != null && !ele.artStatus.equals("") && (ele.artStatus.equalsIgnoreCase(STATUS_PRE_DEL) || ele.artStatus.equalsIgnoreCase(STATUS_DEL))).filterNot(_.getChangeType == StateChangeType.DELETE).size> 0)
  
  def isDELStatus() : Boolean = (ordStatus != null && (ordStatus.equalsIgnoreCase(STATUS_PRE_DEL) || ordStatus.equalsIgnoreCase(STATUS_DEL)))
  
  val liReqStatus = List(STATUS_PRE_DEL, STATUS_PR_UPD, STATUS_QU_UPD, STATUS_ADD, STATUS_PR_QU_UPD,STATUS_NOTIFY,STATUS_NOTIFY_ADD,STATUS_NOTIFY_DEL)
    //UFM-531 supplier Exchange for OMSO for new generated stock orders
  def isChanged() : Boolean = (articles.filter(ele => liReqStatus.contains(ele.artStatus)).headOption != None) || (delDay != orgDelDay) ||(ordStatus.equalsIgnoreCase(STATUS_DAT_UPD))||(articles.filter { aEle => aEle.suppNo>0 && aEle.artStatus.equalsIgnoreCase(STATUS_EXP)}).headOption != None
  def isGREArtExists() : Boolean = articles.filter(_.isGRExists).headOption != None
  def isWWSExists:Boolean = articles.filter(_.artStatus=="WWS").size>0 || ordStatus.equalsIgnoreCase(STATUS_WWS)
  def isDelDayEnabled:Boolean = (!ordStatus.equalsIgnoreCase(STATUS_DEL) && !isGREArtExists && !isWWSExists)
  def isDelDateUpdated:Boolean  = (delDay != null && orgDelDay != null &&  !DateUtil.isSameDay(delDay, orgDelDay))
  def isArticleStausChanged() : Boolean = (articles.filter(ele => liReqStatus.contains(ele.artStatus)).headOption != None)
  def isOnlyDelDateUpdated:Boolean  = (isDelDayEnabled && !isArticleStausChanged  && (delDay != orgDelDay))
  //lazy val isHistory:Boolean = isHistoryDate(delDay)
}