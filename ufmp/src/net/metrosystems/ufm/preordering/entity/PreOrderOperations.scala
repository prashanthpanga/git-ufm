package net.metrosystems.ufm.preordering.entity

import java.util.Date
import scala.math.{ceil, round}
import scala.collection.mutable.HashMap
import scala.annotation.serializable
import scala.collection.mutable.ListBuffer
import scala.math.BigDecimal.int2bigDecimal
import scala.util.control.Breaks.break
import scala.util.control.Breaks.breakable

import org.apache.wicket.ajax.AjaxRequestTarget

import net.metrosystems.base.util.DateUtil
import net.metrosystems.base.util.DateUtil.getLogDuration
import net.metrosystems.base.util.DateUtil.getLogTime
import net.metrosystems.base.util.StateChangeType
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.ufm.preordering.PreOrderingScreen
import net.metrosystems.ufm.project.ProjectScreen
@serializable
class PreOrderOperations(ms: PreOrderingScreen) {

  /** Responds to the button panel NEW button action */
  def doAddNewProject(target: AjaxRequestTarget): Unit = {
    log.debug("doAddNewProject() called......")
    log.info("Start: Project Add New Project  clicked"); val startTime = getLogTime
    ms.removeMsg(target)
    try {
      val result = ms.callSelProject(target, "NEW")
      log.info("End: Project Add New Project clicked" + getLogDuration(startTime))
    } catch {
      case e: Exception => {
        log.error(" doAddNewProject()  failed ", e)
        ms.showErrorMsg("Add NewProject Operation Aborted ", target)
      }
    }
  } //end of doAddNewProject
  
  def getRounded2MOQ(dist: Float, moq: Float, moqFlag: Boolean) = {
    var tDist = dist
    if(moqFlag) {
      val rem = getOneDicimal(dist % moq)
      if(rem != 0) tDist = tDist - rem + moq
    } else {
      val rem = getOneDicimal(dist % 1f)
      if(rem != 0) tDist = tDist - rem + 1f          
    }
    tDist
  }
  def getOneDicimal(value: Float) = {
    round(value*10000).toFloat / 10000
  } 
  
  def doAddNewArticles(target: AjaxRequestTarget): Unit = {
    log.debug("doAddNewArticles() called......")
    log.info("Start: Project Add New Project  clicked"); val startTime = getLogTime
    ms.removeMsg(target)
    try {
       val ErrorEntityMap = HashMap[(Int,Int,Int,Float), Float]()
    val artList = ms.storePnl.masterList.filter { ele => (ele.ArtStatus == "NEW") || (ele.ArtStatus == "ADD") || (ele.getChangeType == StateChangeType.UPDATE) }
    artList.foreach(ele=>{
      if(ele.maxCheck == true && ele.targetQty.toFloat!=0f){
     val moqfactor =  ms.preGlue.getMoqFactor(ele.artNo, ele.varNo, ele.gebiNo)
     if(moqfactor.isEmpty){
       moqfactor.+=(1.0f->0)
     }
     moqfactor.foreach(elem=>{
       if(elem._2 == 1){
         val moqround = getRounded2MOQ(ele.targetQty.toFloat,elem._1,true)
         if(ele.targetQty.toFloat!=moqround){
           ele.targetQty_=(moqround)
           ErrorEntityMap.+= ((ele.artNo, ele.varNo, ele.gebiNo,elem._1) -> (moqround))
         }
       }
     })
      }
      if(ele.maxCheck == true && ele.targetQty.toFloat==0f){
        ele.maxCheck_=(false)
      }
    })
    if(!ErrorEntityMap.isEmpty){
          ErrorEntityMap.foreach(ele=>{
            ms.showInfoMsg("Adjusted the Tar Qty for AVG :"+ele._1._1 +"|"+ele._1._2+"|"+ele._1._3+ " To "+ele._2+ " as moq is : "+ele._1._4, target)
          })
        }
    
      ms.storePnl.masterList.filter { ele => ele.ArtStatus == "NEW" }.foreach {
        ele =>
          ms.preGlue.insertChild_AVG_Record(ele)
      }
      var updMasterList = ms.storePnl.masterList.filter(ele => ele.getChangeType == StateChangeType.UPDATE && !(ele.ArtStatus == "NEW"))
      updMasterList.foreach {
        ele =>
          {
            var ref = new ListBuffer[PreOrderArticleEntity]()
            ms.getpreOrdertGlue.updatePreOrderPriQtyRecords(ms.storePnl.masterList.filter { ele => ele.ArtStatus == "ADD" }, ms.selFLEnty)
          }
      }

      log.info("End: Project Add New Project clicked" + getLogDuration(startTime))
    } catch {
      case e: Exception => {
        log.error(" doAddNewArticles()  failed ", e)
        ms.showErrorMsg("doAddNewArticles Operation Aborted ", target)
      }
    }

  }

  /** Responds to the button panel EDIT button action */
  def doSaveProject(target: AjaxRequestTarget): Unit = {
    log.debug("doSaveProject() called......")
      ms.removeMsg(target)
    if (ms.ordPanel.masterList != null) {
      try {
        var masterList = ms.ordPanel.masterList.toList.filter(_.getChangeType == StateChangeType.UPDATE)

        val list = masterList.map(ele => (ele, ms.validate.isExisits(ele)))

        var list4Save = list.filter(ele => ele._2).map(ele => ele._1)

        var list4NotSave = list.filter(ele => !ele._2).map(ele => ele._1.preOrderId)
        val msg = ms.getKeyVal("ProjectExists") + list4NotSave.mkString(",")
        if (!list4NotSave.isEmpty)
          ms.showErrorMsg(msg, target)

        ms.preGlue.updatePreorderIds(list4Save)
      } catch {
        case e: Exception => {
          log.error(" doEditProject() failed ", e)
          ms.showErrorMsg("doSaveProject Operation Aborted " + e, target)
        }
      }
    } else ms.showInfoMsg(ms.getKeyVal("ProjectSelMandtory"), target)
  } //end of doEditProject

  def doUpdateArticles(target: AjaxRequestTarget): Unit = {
    log.debug("doEditProject() called......")
    ms.removeMsg(target)
    if (ms.storePnl.masterList != null) {
      try {
        ms.getpreOrdertGlue.updatePreOrderPriQtyRecords(ms.storePnl.masterList, ms.selFLEnty)

      } catch {
        case e: Exception => {
          log.error(" doEditProject() failed ", e)
          ms.showErrorMsg("EditProject Operation Aborted " + e, target)
        }
      }
    } else ms.showInfoMsg(ms.getKeyVal("ProjectSelMandtory"), target)
  } //end of doEditProject

  def doRefresh(target: AjaxRequestTarget, isRefresh: Boolean = false, isEdit: Boolean = false) = {
    log.debug("Project doRefresh() called......")
    log.info("Start: Project doRefresh clicked"); val startTime = getLogTime
    val lstBfrClear = ms.lbProjectList.size
    ms.lbProjectList.clear()
    //update with database data.
    ms.lbProjectList.++=(ms.getpreOrdertGlue.findProjectList())
    val lstAftrClear = ms.lbProjectList.size
    target.add(ms.buttonPanel.wmc)
    if (!ms.lbProjectList.isEmpty && ms.ordPanel != null) {

      ms.ordPanel.masterList.clear
      ms.ordPanel.masterList.++=(ms.lbProjectList)
      /** Update the Project panel before that apply sorting*/

      target.add(ms.ordPanel.mainwmc)

      target.add(ms.btnPanel.wmc)

      log.info("End: Project doRefresh clicked" + getLogDuration(startTime))
    } else if (lstBfrClear != lstAftrClear) {
      log.info("submitparameter In Assortment Overview Refresh functionality " + ms.pageParameters)
      ms.setResponsePage(classOf[ProjectScreen], ms.pageParameters)
    }
  } //end of doRefresh

  /** Responds to the button panel EDIT button action */
  def doRefreshProject(target: AjaxRequestTarget): Unit = {
    log.debug("Project doRefresh() called......")
    log.info("Start: Project doRefresh clicked"); val startTime = getLogTime
    val lstBfrClear = ms.lbProjectList.size
    ms.lbProjectList.clear()
    //update with database data.
    ms.lbProjectList.++=(ms.getpreOrdertGlue.findProjectList())
    val lstAftrClear = ms.lbProjectList.size
    target.add(ms.buttonPanel.wmc)
    if (!ms.lbProjectList.isEmpty && ms.ordPanel != null) {
      ms.ordPanel.masterList.clear()
      ms.ordPanel.masterList.++=(ms.lbProjectList)
      /** Update the Project panel before that apply sorting*/
      target.add(ms.ordPanel.stockDcDataView)
      target.add(ms.ordPanel.mainwmc)
      target.add(ms.btnPanel.wmc)

      log.info("End: Project doRefresh clicked" + getLogDuration(startTime))
    } else if (lstBfrClear != lstAftrClear) {
      log.info("submitparameter In Assortment Overview Refresh functionality " + ms.pageParameters)
      ms.setResponsePage(classOf[ProjectScreen], ms.pageParameters)
    }
  } //end of doEditProject

  /** Responds to the button panel EDIT button action */
  def doDeleteProject(target: AjaxRequestTarget): Unit = {
    log.debug("doDeleteProject() called......")
    ms.removeMsg(target)
    if (ms.ordPanel.masterList != null) {
      try {
        var preOrderIds = ms.ordPanel.masterList.filter { _.selected }.map(_.preOrderId)
        preOrderIds.foreach { ele =>
          {
            val articles = ms.preGlue.findAVGProjectLisByPro_Idt(ele)
            if (articles.size > 0) {
              var articlesIds = articles.map(_.pro_avg_id).mkString(",")
              var lbProjectList = ms.preGlue.deleteAVGProject(articlesIds)
            }
          }
        }

        var str = ms.ordPanel.masterList.filter { _.selected }.map(_.preOrderId).mkString(",")
        var lbProjectList = ms.preGlue.deleteProject(str)
      } catch {
        case e: Exception => {
          log.error(" doDeleteProject() failed ", e)
          ms.showErrorMsg("doDeleteProject Operation Aborted " + e, target)
        }
      }
    } else ms.showInfoMsg(ms.getKeyVal("ProjectSelMandtory"), target)
  } //end of doEditProject

  def doDeleteArticles(target: AjaxRequestTarget): Unit = {
    log.debug("doDeleteArticles() called......")
    ms.removeMsg(target)

    try {

      var strpro_id = ms.storePnl.masterList.filter { _.selected }.map(_.pro_avg_id).mkString(",")
      var lbProjectList = ms.preGlue.deleteAVGProject(strpro_id) //deleteProject(str)
    } catch {
      case e: Exception => {
        log.error(" doDeleteArticles() failed ", e)
        ms.showErrorMsg("doDeleteArticles Operation Aborted " + e, target)
      }
    }

  }
  
  def isValidDate(supRsltEnty:PreOrderEntity):Boolean={
  var flag=   if(supRsltEnty.store_capture_to.before(new Date)) {
          if (!DateUtil.isSameDay(supRsltEnty.store_capture_to, new Date))
           true
          else
          {
           if( DateUtil.isCotTimeReached4xportDSD(supRsltEnty.cot)){
             true
           }
           else{
            false
             
           }
          
          }        
        } else false
    ! flag
    
  }

  def doPublishProOrderss(target: AjaxRequestTarget): Unit = {
    log.debug("doPublishProOrderss() called......")
    ms.removeMsg(target)
    try {
      var result=0
      val msgList4OS = new ListBuffer[Int]()
      val msgList4FIXED = new ListBuffer[Int]()
      var strpro_id = if (!ms.showArtView) ms.ordPanel.masterList.filter { ele => ele.selected && ele.status.equals("PREP") && ele.del_day_calc_type.equals("OS") && isValidDate(ele) }.toList else List(ms.storePnl.projEntity).filter { ele => ele.status.equals("PREP") && ele.del_day_calc_type.equals("OS")  && isValidDate(ele)}
      strpro_id.foreach { ele =>
        val articles = ms.getpreOrdertGlue.findAVGProjectLisByPro_Idt(ele.preOrderId)
        val preOrdAvgIds = articles.map(_.pro_avg_id).mkString(",")
        val delDateEntryAlreadyExits = ms.getpreOrdertGlue.findDelDateEntryAlreadyExists(preOrdAvgIds)
        if (!articles.isEmpty && !delDateEntryAlreadyExits) {
          articles.foreach { art =>
            var articlesDays = ms.getpreOrdertGlue.getDates(art, ele.store_sales_from, ele.store_sales_to) 
            var dates = DateUtil.getDatesBetweenDates(ele.store_sales_from, ele.store_sales_to)
            var days = articlesDays.split(",").map(ele => DateUtil.getDate(ele))
            val list = dates.zip(days)
            var validayStoreDeldays = list.map { ele =>
              if (ele._2.after(ele._1)) {
                (ele._1, ele._2)    //UFM-1155
              } else
                ele
            }
             result = ms.getpreOrdertGlue.insertFixedDelDays(art, validayStoreDeldays)
            msgList4OS.append(result)
          }
          if(result==0 && !delDateEntryAlreadyExits){
            try{
           ms.getpreOrdertGlue.updateStoreList(articles.toList)        
             ms.getpreOrdertGlue.updatePreorderIdsStatus(List(ele))
        val succMsg = ms.getKeyVal("PreSuccMsg") + (List(ele).map(ele => ele.preOrderId).mkString(","))
        ms.showInfoMsg(succMsg, target)
            }catch{
              
              case e: Exception => {
        log.error(" doPublishProOrderss() failed  for OS ", e)
        ms.showErrorMsg("doPublishProOrderss() failed  for OS " + e, target)
      }                         
            }
          }
        } else {
          msgList4OS.+=(-1)
          var errorMsg =""
          if(delDateEntryAlreadyExits) errorMsg = ms.getKeyVal("IDareadyPublished") + ele.preOrderId
          else errorMsg = ms.getKeyVal("NoArticleToPublish") + ele.preOrderId
          ms.showErrorMsg(errorMsg, target)
        }
      }  
      var fixedIds = if (!ms.showArtView) ms.ordPanel.masterList.filter { ele => ele.selected && ele.status.equals("PREP") && ele.del_day_calc_type.equals("FIXED")  && isValidDate(ele) }.toList.map(_.preOrderId) else List(ms.storePnl.projEntity).filter { ele => ele.status.equals("PREP") && ele.del_day_calc_type.equals("FIXED") && isValidDate(ele) }.map(_.preOrderId)
      val list4Art=update(fixedIds, target)
     val validIds= list4Art.filter(ele=>ele._2 ==0).map(ele=>ele._1)
     val delDateEntryExistsIds = list4Art.filter(ele=>ele._2 ==(-2)).map(ele=>ele._1)
     
      var fixedStores = if (!ms.showArtView) ms.ordPanel.masterList.filter { ele => ele.selected && ele.status.equals("PREP") && ele.del_day_calc_type.equals("FIXED")  && isValidDate(ele)} else List(ms.storePnl.projEntity).filter { ele => ele.status.equals("PREP") && ele.del_day_calc_type.equals("FIXED")  && isValidDate(ele)}
      if (!validIds.isEmpty ) {
        ms.getpreOrdertGlue.updatePreorderIdsStatus(fixedStores.toList.filter(ele=>validIds.contains(ele.preOrderId)))
        val succMsg = ms.getKeyVal("PreSuccMsg") + (fixedStores.toList.filter(ele=>validIds.contains(ele.preOrderId)).toList.map(ele => ele.preOrderId).mkString(","))
        ms.showInfoMsg(succMsg, target)
      }
      if (!delDateEntryExistsIds.isEmpty ) {
       val  errorMsg = ms.getKeyVal("IDareadyPublished") + delDateEntryExistsIds.mkString(",")
       ms.showErrorMsg(errorMsg, target)
      }
    } catch {
      case e: Exception => {
        log.error(" doPublishProOrderss() failed ", e)
        ms.showErrorMsg("doPublishProOrderss Operation Aborted " + e, target)
      }
    }

  }
  def update(preOrd_id: List[Long], target: AjaxRequestTarget):ListBuffer[(Long,Int)]  = {
    var   noOfArticlesPublish = new ListBuffer[(Long,Int)]()
    var query = 0
    preOrd_id.foreach(ele => {
      val (deliveryDays, flag) = ms.preGlue.loadFixedDeliverDays(ele)
      if (flag) {
        testList(deliveryDays)
        var filalFixeddates = new ListBuffer[Date]()
        val keySet = deliveryDays.groupBy(ele => (ele.salesDay_from, ele.salesDay_to))
        val salesDay = keySet.foreach(ele => {
          val dates = DateUtil.getDatesBetweenDates(ele._1._1, ele._1._2)
          ele._2.foreach(ele1 => {
            val stLst = ele1.fixedstoreDelDays.split(",").map(ele => DateUtil.getDate(ele)).min
            filalFixeddates.clear()
            dates.foreach(ele => {
              if (ele.after(stLst)) {
                filalFixeddates.append(ele)
              }
            })
            ele1.setSalesDaysList_=(filalFixeddates)
          })
        })
        val preOrdAvgIds = deliveryDays.map(_.preOrd_avg_id).mkString(",")
        val delDateEntryAlreadyExits = ms.getpreOrdertGlue.findDelDateEntryAlreadyExists(preOrdAvgIds)
        if(!delDateEntryAlreadyExits){
        query = ms.preGlue.insertFixedDelDays4Fixed(deliveryDays)
        query = ms.preGlue.updateStoreList4FixedArticles(deliveryDays.toList)
        var d=(ele,query)
        noOfArticlesPublish.+=(d)
        }
        else 
        {
          query = -2
          var d=(ele,query)
          noOfArticlesPublish.+=(d)
        }
      } else {
        query = -1
var d=(ele,query)
noOfArticlesPublish.+=(d)
        val errorMsg = ms.getKeyVal("NoArticleToPublish") + ele
        ms.showErrorMsg(errorMsg, target)
      }

    })
    noOfArticlesPublish
  }

  /* To get the combinations of Store and Dc Delivery Days */
  def testList(deliveryDays: ListBuffer[PreOrderPublishEntity]) {
    var buffer = ListBuffer[(Date, Date)]()
    deliveryDays.foreach(ele => {
      val st = ele.fixedstoreDelDays.split(",").map(ele => DateUtil.getDate(ele)).toList
      val dc = ele.fixedPlatformDeldays.split(",").map(ele => DateUtil.getDate(ele)).toList
      st.sorted.reverse.distinct.foreach(stele => {
        breakable {
          dc.sorted.reverse.foreach { dele =>
            if (dele.before(stele)) {
              buffer.+=((stele, dele))
              break
            }
          }
        }
        var delDayListSorting = buffer.sortWith((a, b) => a._1.after(b._1))
        ele.setStoreDCDeldayList_=(delDayListSorting)
      })
    })
  }

  /**Before notify or send order this method check any unsaved data is exist or not*/
  def isValidSave(artList: ListBuffer[PreOrderEntity]): Boolean = if (!artList.filter(_.getChangeType == StateChangeType.UPDATE).isEmpty) true else false
  /**Before notify or send order this method check order quantities are exist or not*/
  def isValidOperation(artList: ListBuffer[PreOrderArticleEntity]): Boolean = artList.exists(x => x.buyingPrice > 0 || x.specialPrice > 0 || x.targetQty > 0 || (x.comment != "" && x.comment != null))

}