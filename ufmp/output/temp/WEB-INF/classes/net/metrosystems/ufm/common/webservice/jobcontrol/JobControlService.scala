package net.metrosystems.ufm.common.webservice.jobcontrol

import javax.ws.rs.Path
import javax.ws.rs.Produces
import javax.ws.rs.GET
import javax.ws.rs.core.Response
import javax.ws.rs.core.MediaType
import org.apache.wicket.request.mapper.parameter.PageParameters
import net.metrosystems.base.web.RootWebpage
import org.apache.wicket.markup.html.panel.Panel
import net.metrosystems.base.web.component.EmptyPanel
import java.util.Date
import javax.ws.rs.PathParam

@Path("/ufmjobs")
class JobControlService {

  var nrdata = new StringBuilder()
  var import_data = new StringBuilder()
  var import_job_data = new StringBuilder()
  var store_import_job_data = new StringBuilder()
  var mdls_export_job_data = new StringBuilder()
  var remaining_job_data = new StringBuilder()
  def getallResponceData(days: Int): String = {
    val nrJob = new JobControlGlue().getNRJobStatus(days)
    val importJob = new JobControlGlue().getImportStatus(days)
    val allRemainingJobsList = new JobControlGlue().getAllRemainingJobStatus()
    val importJobList = new JobControlGlue().getImportJobStatus()
    val storeExportJobList = new JobControlGlue().getStoreExportJobStatus()
    val MdlsExportJobList = new JobControlGlue().getMdlsExportJobStatus()
    val nrheader = "<tr><th>Job Type</th><th>Start Date</th><th>End Date</th><th>Total Time</th></tr>"
    if (!nrJob.isEmpty) {
      nrJob.foreach { nr =>
        {
          var row = "<tr><td>" + nr.title + "</td>"
          if (nr.start_dat == null)
            row = row + "<td style='background-color: red;'>" + nr.start_dat + "</td>"
          else row = row + "<td>" + nr.start_dat + "</td>"
          if (nr.end_dat == null)
            row = row + "<td style='background-color: red;'>" + nr.end_dat + "</td>"
          else row = row + "<td>" + nr.end_dat + "</td>"
          if (nr.total_time == null)
            row = row + "<td style='background-color: red;'>" + nr.total_time + "</td>"
          else row = row + "<td>" + nr.total_time + "</td>"
          nrdata.append(row)
        }
      }
    }
    val importheader = "<tr><th>Order Date</th><th>status</th><th>Run Date</th><th>Store Count</th><th>Start Time</th><th>End Time</th><th>POS Count</th></tr>"
    if (!importJob.isEmpty) {
      importJob.foreach { imports =>
        {
          val row = "<tr><td>" + imports.bestell_dat + "</td><td>" + imports.status + "</td><td>" + imports.run_day + "</td><td>" + imports.store_count + "</td><td>" + imports.start_time + "</td><td>" + imports.end_time + "</td><td>" + imports.pos_count + "</td></tr>"
          import_data.append(row)
        }
      }
    }
    val remaingJobsheader = "<tr><th>Job Type</th><th>Last Run</th><th>First Run(inaday)</th></tr>"
    if (!allRemainingJobsList.isEmpty) {
      allRemainingJobsList.foreach { remainingJobs =>
        {
          var row = "<tr><td>" + remainingJobs.job_type + "</td>"
          if (remainingJobs.last_run == null)
            row = row + "<td style='background-color: red;'>" + remainingJobs.last_run + "</td>"
          else row = row + "<td>" + remainingJobs.last_run + "</td>"
          if (remainingJobs.first_run_inAday == null)
            row = row + "<td style='background-color: red;'>" + remainingJobs.first_run_inAday + "</td></tr>"
          else row = row + "<td>" + remainingJobs.first_run_inAday + "</td></tr>"
          remaining_job_data.append(row)
        }
      }
    }

    val importJobheader = "<tr><th>Job Type</th><th>Run at Date</th><th>Time Delay(Min)</th></tr>"
    if (!importJobList.isEmpty) {
      importJobList.foreach { importJob =>
        {
          val row = "<tr><td>" + importJob.job_type + "</td><td>" + importJob.run_at + "</td><td>" + importJob.time_delay_min + "</td></tr>"
          import_job_data.append(row)
        }
      }
    }
    if (!storeExportJobList.isEmpty) {
      storeExportJobList.foreach { storeImportJob =>
        {
          val row = "<tr><td>" + storeImportJob.job_type + "</td><td>" + storeImportJob.run_at + "</td><td>" + storeImportJob.time_delay_min + "</td></tr>"
          store_import_job_data.append(row)
        }
      }
    }
    if (!MdlsExportJobList.isEmpty) {
      MdlsExportJobList.foreach { mdlsImportJob =>
        {
          val row = "<tr><td>" + mdlsImportJob.job_type + "</td><td>" + mdlsImportJob.run_at + "</td><td>" + mdlsImportJob.time_delay_min + "</td></tr>"
          mdls_export_job_data.append(row)
        }
      }
    }
    var output = "<html><body><head><style>table, th, td{border: 1px solid black;border-collapse: collapse;}th, td{padding: 15px;}" +
      "table {background-color: #f1f1c1;}</style></head>" +
      "<h2 style='color: #2e6c80;'>Support Dashboard Information</h2>"
    if (!nrdata.isEmpty) {
      output = output + "<table>" + nrheader + nrdata + "</table>"
    }
    if (!import_data.isEmpty) {
      output = output + "<h2 style='color: #2e6c80;'>Imports Information</h2><table>" + importheader + import_data + "</table>"
    }
    if (!remaining_job_data.isEmpty) {
      output = output + "<br><table>" + remaingJobsheader + remaining_job_data + "</table>"
    }
    if (!import_job_data.isEmpty) {
      output = output + "<br><table>" + importJobheader + import_job_data + "</table>"
    } else {
      output = output + "<h4>No Delay in Store Imports.</h4>"
    }
    if (!store_import_job_data.isEmpty) {
      output = output + "<br><table>" + importJobheader + store_import_job_data + "</table>"
    } else {
      output = output + "<h4>No Delay in Store Exports.</h4>"
    }
    if (!mdls_export_job_data.isEmpty) {
      output = output + "<br><table>" + importJobheader + mdls_export_job_data + "</table>"
    } else {
      output = output + "<h4>No Delay in MDLS Exports.</h4>"
    }
    val outputEnd = "</body></html>"
    output + outputEnd
  }
  @GET
  @Path("{days}")
  def getUserById(@PathParam("days") days: Int): Response = {
    Response.status(Response.Status.ACCEPTED)
      .entity(getallResponceData(days)).build()
  }

  @GET // @Path("/")
  @Produces(Array(MediaType.TEXT_HTML))
  def getOrderstextResponse(): Response = {
    Response.status(Response.Status.ACCEPTED).entity(getallResponceData(1)).build()
  }

}