package net.metrosystems.ufm.common.webservice.jobcontrol

import java.util.Date

@serializable
//case class JobControlEntity(typeOfJob: String, date: Date)
case class NRJobStatusEntity(title:String,start_dat: String,end_dat: String,total_time:String)
case class ImportStatusEntity(bestell_dat:Date,status:String,run_day: Date,store_count: Int,start_time:String,end_time:String,pos_count:Int)
case class JobStatusEntity(job_type:String,run_at: String,time_delay_min: String)
case class RemainingJobStatusEntity(job_type:String,last_run: String,first_run_inAday: String)