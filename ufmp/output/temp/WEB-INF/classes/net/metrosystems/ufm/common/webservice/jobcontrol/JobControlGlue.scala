package net.metrosystems.ufm.common.webservice.jobcontrol

import net.metrosystems.base.persistence.DBGlue
import java.sql.ResultSet
import scala.collection.mutable.ListBuffer
import java.sql.SQLException
import net.metrosystems.base.util.UFMLogger._
import net.metrosystems.base.web.RootApp
import net.metrosystems.ufm.orderinfo.entity.OrderInfoEntity
import net.metrosystems.base.util.DateUtil
import java.util.Date
import java.util.Calendar
import java.sql.PreparedStatement

@serializable
class JobControlGlue() extends DBGlue[JobStatusEntity] {

  def defaultMapping = (rs: ResultSet) => new JobStatusEntity(rs.getString("type"),
    rs.getString("run_at"),
    rs.getString("time_delay_min"))
  def load(id: Int) = _load("", List(id)).head
  def loadAll = _load("", Nil)

  /*To get all jobs status*/
  def getAllRemainingJobStatus(): ListBuffer[RemainingJobStatusEntity] = {
    var import_job_Status = ListBuffer[RemainingJobStatusEntity]()
   val con = RootApp.datasource.getConnection()
   var pstmt: PreparedStatement = null
   var rs: java.sql.ResultSet = null
   try {
      log.debug("To get all jobs status query is: " + allJobsStatusQry)
       pstmt = con.prepareStatement(allJobsStatusQry)
      val rs: ResultSet = pstmt.executeQuery()
      while (rs.next()) {
        import_job_Status.append(new RemainingJobStatusEntity(
          rs.getString("job_name"),
          rs.getString("last_run"),
          rs.getString("first_run_inAday")))
      } // end of while loop
      if (rs != null) {
        rs.close()
      }
    } catch {
      case sqlE: SQLException => {
        log.error("getAllRemainingJobStatus()Insert operation is failed:", sqlE)
      }
      case e: Throwable => {
        log.error("getAllRemainingJobStatus()Insert operation is failed:", e)
      }
    } finally {
      /* do finally operations */
      if(pstmt !=null)pstmt.close()
      if (con != null) con.close()
    } //end of try
    import_job_Status
  } //end of getImportJobStatus
  /*To get import status*/
  def getImportJobStatus(): ListBuffer[JobStatusEntity] = {
    var import_job_Status = ListBuffer[JobStatusEntity]()
    try {
      log.debug("To get import status query is: " + import_job_Qry)
      log.info("To get import status query start:" + System.currentTimeMillis())
      import_job_Status ++= _load(import_job_Qry, List.empty)
      log.info("To get import status query end:" + System.currentTimeMillis())
    } catch {
      case sqlE: SQLException => log.error("getImportJobStatus() failed due to: ", sqlE)
      case e: Throwable       => log.error("getImportJobStatus() failed due to: ", e)
    }
    import_job_Status
  } //end of getImportJobStatus
  /*To get store Exports status*/
  def getStoreExportJobStatus(): ListBuffer[JobStatusEntity] = {
    var store_export_job_Status = ListBuffer[JobStatusEntity]()
    try {
      log.debug("To get store Export jobs status query is: " + store_export_job_Qry)
      log.info("To get store Export jobs status query start:" + System.currentTimeMillis())
      store_export_job_Status ++= _load(store_export_job_Qry, List.empty)
      log.info("To get store Export jobs status query end:" + System.currentTimeMillis())
    } catch {
      case sqlE: SQLException => log.error("getStoreExportJobStatus() failed due to: ", sqlE)
      case e: Throwable       => log.error("getStoreExportJobStatus() failed due to: ", e)
    }
    store_export_job_Status
  } //end of getStoreExportJobStatus
  /*To get MDLS Exports status*/
  def getMdlsExportJobStatus(): ListBuffer[JobStatusEntity] = {
    var mdls_export_job_Status = ListBuffer[JobStatusEntity]()
    try {
      log.debug("To get MDLS Exoprts jobs status query is: " + mdls_export_job_Qry)
      log.info("To get MDLS Exoprts jobs status query start:" + System.currentTimeMillis())
      mdls_export_job_Status ++= _load(mdls_export_job_Qry, List.empty)
      log.info("To get MDLS Exoprts jobs status query end:" + System.currentTimeMillis())
    } catch {
      case sqlE: SQLException => log.error("getMdlsExportJobStatus() failed due to: ", sqlE)
      case e: Throwable       => log.error("getMdlsExportJobStatus() failed due to: ", e)
    }
    mdls_export_job_Status
  } //end of getMdlsExportJobStatus
  def getNRJobStatus(days: Int): ListBuffer[NRJobStatusEntity] = {
    var listOfNRJobStatus = ListBuffer[NRJobStatusEntity]()
    val con = RootApp.datasource.getConnection()
     var pstmt: PreparedStatement = null
    try {
      log.debug("To get Night Run job status query is: " + nrJobStatusQry + nrJobStatusWhereQry + nrJobStatusQryEnd)
      log.info("To get Night Run job status query start:" + System.currentTimeMillis())

      pstmt = con.prepareStatement(nrJobStatusQry + nrJobStatusWhereQry + nrJobStatusQryEnd)
      pstmt.setInt(1, days)
      pstmt.setInt(2, days - 1)
      val rs: ResultSet = pstmt.executeQuery()
      while (rs.next()) {
        listOfNRJobStatus.append(new NRJobStatusEntity("Night Run",
          rs.getString("start_dat"),
          rs.getString("end_dat"),
          rs.getString("total_time")))
      } // end of while loop
      if (rs != null) {
        rs.close()
      }
    } catch {
      case sqlE: SQLException => {
        log.error("getNRJobStatus()Insert operation is failed: for article: Query:", sqlE)
      }
      case e: Throwable => {
        log.error("getNRJobStatus()Insert operation is failed: for article: Query:", e)
      }
    } finally {
      /* do finally operations */
      if(pstmt!=null)pstmt.close()
      if (con != null) con.close()
    } //end of try
    listOfNRJobStatus
  } //getNRJobStatus
  def getImportStatus(days: Int): ListBuffer[ImportStatusEntity] = {
    var listOfImportJobStatus = ListBuffer[ImportStatusEntity]()
    val con = RootApp.datasource.getConnection()
     var pstmt: PreparedStatement = null
    try {
      log.debug("To get Import job status query is: " + importJobStatusQry + importJobStatusWhereQry + importJobStatusQryEnd)
      log.info("To get Import job status query start:" + System.currentTimeMillis())
      val sql =importJobStatusQry + importJobStatusWhereQry + importJobStatusQryEnd
      pstmt = con.prepareStatement(sql)
      pstmt.setInt(1, days)
      val rs: ResultSet = pstmt.executeQuery()
       log.info("To get Import job status query end:" + System.currentTimeMillis())
      while (rs.next()) {
        listOfImportJobStatus.append(new ImportStatusEntity(
          rs.getDate("bestell_dat"),
          rs.getString("status"),
          rs.getDate("run_day"),
          rs.getInt("store_count"),
          rs.getString("start_time"),
          rs.getString("end_time"),
          rs.getInt("pos_count")))
      } // end of while loop
      if (rs != null) {
        rs.close()
      }
    } catch {
      case sqlE: SQLException => {
        log.error("getImportStatus()Insert operation is failed: for article: Query:", sqlE)
      }
      case e: Throwable => {
        log.error("getImportStatus()Insert operation is failed: for article: Query:", e)
      }
    } finally {
      /* do finally operations */
      if(pstmt!= null)pstmt.close()
      if (con != null) con.close()
    } //end of try
    listOfImportJobStatus
  } //getImportStatus

  val importJobStatusQry = """
     select m.BESTELL_DAT,m.status,trunc(ma.erst_dat) run_day, count(distinct m.hier_lfd) store_count, min(ma.letz_aend_dat) start_time, max(ma.letz_aend_dat) end_time,
count(ma.markt_best_temp_art_xd_id) pos_count
  from zb_t_markt_best_temp_xd m, zb_t_markt_best_temp_art_xd ma
where 1 = 1
   and m.markt_best_temp_xd_id = ma.markt_best_temp_xd_id"""
 
  val importJobStatusWhereQry = """ and trunc(m.bestell_dat) >= trunc(sysdate-?) """
 
  val importJobStatusQryEnd = """group by m.BESTELL_DAT,m.status,trunc(ma.erst_dat)"""

  val nrJobStatusQry = """
     select start_dat,end_dat,round((end_dat-start_dat)*24*60 ,2) total_time
from (
SELECT min(mld_dat) start_dat,max(mld_dat) end_dat
FROM zb_t_meldungen """

  val nrJobStatusWhereQry = """WHERE  mld_dat between trunc(sysdate-?)+4/24 and trunc(sysdate-?)+4/24"""

  val nrJobStatusQryEnd = """AND TYPE LIKE '%INIT%' and type!= 'NIGHT_INIT_VALIDATE')"""
 
  val import_job_Qry = """SELECT * FROM (
select 'STORE_IMPORT_2UFM' as type ,mld_dat run_at
,round((mld_dat-lag(mld_dat) over (order by mld_dat))*60*24,2) time_delay_min 
from zb_t_meldungen
where type = 'IMP_FROM_TD' 
and trunc(mld_dat) = trunc(sysdate)
) a where a.time_delay_min>10  """

  val mdls_export_job_Qry = """SELECT * FROM (
select 'MDLS_EXP_105' as type ,mld_dat run_at
,round((mld_dat-lag(mld_dat) over (order by mld_dat))*60*24,2) time_delay_min 
from zb_t_meldungen
where type = 'EXP_TO_TD 105' 
and trunc(mld_dat) = trunc(sysdate)
) a where a.time_delay_min>15"""

  val store_export_job_Qry = """SELECT * FROM (
select  'STORE_EXP_153' as type, mld_dat as run_at
,round((mld_dat-lag(mld_dat) over (order by mld_dat))*60*24,2) time_delay_min 
from zb_t_meldungen
where type = 'EXP_TO_TD 153' 
and trunc(mld_dat) = trunc(sysdate)
) a where a.time_delay_min>15"""

  val allJobsStatusQry =
    """ 
select lst.job_name as job_name, mld.last_run as last_run, mld.first_run_inAday as first_run_inAday
from 
(SELECT distinct type as job_name, max(mld_dat) last_run,min(mld_dat) first_run_inAday 
FROM zb_t_meldungen 
where trunc(mld_dat) >=trunc(sysdate)---30/1440
and type in (
'EXP_105_PREORDER'    ,
'EXP_152_ORDERSCHEME' ,
'EXP_TO_TD 153'       ,
'UFM_DELETE'          ,
'AUTOMATIC_BC_UPDATE' ,
'IMP_FROM_MDLS'       ,
'CLEANUP_MOQ'         ,
'DEALLOW_UNEXP_STK'   ,
'IMP_FROM_TD'         ,
'AUTOMATIC_EXPORT'    ,
'EXP_105_RUSH_PRED'   ,
'EXP_TO_TD 152'       ,
'cleanupExport'       ,
'ART_EX_SUPP_ASS'     ,
'AUTO_EXPORT'         ,
'EXP_TO_TD 105'       ,
'JOB_SCHEDULE'        ,
'UFO_ATTRIBUTES'      
       )
       group by type) mld,
(SELECT distinct type as job_name  
FROM zb_t_meldungen 
where type in (
'EXP_105_PREORDER'    ,
'EXP_152_ORDERSCHEME' ,
'EXP_TO_TD 153'       ,
'UFM_DELETE'          ,
'AUTOMATIC_BC_UPDATE' ,
'IMP_FROM_MDLS'       ,
'CLEANUP_MOQ'         ,
'DEALLOW_UNEXP_STK'   ,
'IMP_FROM_TD'         ,
'AUTOMATIC_EXPORT'    ,
'EXP_105_RUSH_PRED'   ,
'EXP_TO_TD 152'       ,
'cleanupExport'       ,
'ART_EX_SUPP_ASS'     ,
'AUTO_EXPORT'         ,
'EXP_TO_TD 105'       ,
'JOB_SCHEDULE'        ,
'UFO_ATTRIBUTES'      
       )) lst
       where lst.job_name = mld.job_name(+)
       order by 1 
"""

}