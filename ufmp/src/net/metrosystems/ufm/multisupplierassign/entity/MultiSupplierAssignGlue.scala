package net.metrosystems.ufm.multisupplierassign.entity

import java.sql.Connection
import java.sql.PreparedStatement
import java.sql.ResultSet
import java.sql.SQLException
import scala.annotation.serializable
import scala.collection.mutable.HashMap
import scala.collection.mutable.ListBuffer
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.RootApp
import net.metrosystems.ufm.common.calc.ArtVarGeb
import net.metrosystems.ufm.common.masterdata.ArtDCStoreTreeEntity
import net.metrosystems.ufm.common.masterdata.ArticleInfoEntity
import net.metrosystems.base.util.DateUtil
import net.metrosystems.ufm.common.util.UFMUtils
import net.metrosystems.ufm.common.masterdata.AssortmentEntity



@serializable
class MultiSupplierAssignGlue() {
  
  //** method to load all the article dc supplier data based on the filter panel selection */
  
  def doLoadAllArtSuppDc(params:MultiSupplierAssignSelFilterEntity,  proId:Int,filtertedassrtdbList: List[AssortmentEntity]):ListBuffer[MultiSupplierAssignEntity]=
  {
    var hmResults = new scala.collection.mutable.HashMap[(Int,Int,Int,Int), MultiSupplierAssignEntity]()
    var articleMD = new scala.collection.immutable.HashMap[ArtVarGeb, ArticleInfoEntity]()
    var suppAssignEntyList=ListBuffer[MultiSupplierAssignEntity]()
    var filtertedListWithDc= HashMap[Int, List[ArtDCStoreTreeEntity]]()
    var assrtdbList=  List[AssortmentEntity]()
    var filteredArtDcList=List[(Int,Int,Int,Int)]()
   // var allSuppliersList= List[Int]()
    var assrtList= ListBuffer[Int]()
    var suppInfo= HashMap[Int, String]()
    var prst: PreparedStatement = null
    var prstIns: PreparedStatement = null
    var rs: ResultSet = null
    var con:Connection = null
    try
    {
     /*Get DB connection*/ 
      con = RootApp.datasource.getConnection()
       con.setAutoCommit(false)
      /*
       * Get the In Memory Article Information
       */
      try {
         log.info("doLoadAllArtSuppDc process started ")
         log.info("Start of executeBatch for inmemory and filtering and dc getti g...Call=>" + System.currentTimeMillis())
         articleMD = RootApp.proxyMD.getArticleInfoMap(DateUtil.getNextDayDate())
         assrtdbList=assrtdbList ++ filtertedassrtdbList
         
          if(proId!= 0 && !proId.equals(""))   assrtdbList= assrtdbList.filter(ele => (ele.projektID== proId))
          
          val assrtList=assrtdbList.map(_.projektID)
          
          /* for (assortment <- filtertedassrtdbList) {
            assrtList.+=(assortment.projektID)
           } //end of assortment list 
*/
         filteredArtDcList = RootApp.proxyMD.getArtDCStoreInfoMap(DateUtil.getNextDayDate()).filter(ele=> assrtList.contains(ele.projId.toInt)).map(ele=> (ele.avg.artNo,ele.avg.varNo,ele.avg.gebNo,ele.dcId)).distinct
      
      } catch {
        case e: Exception => {
          throw new Exception("  In memory data not loaded.Please contact Administrator...")
        }
      }
    log.info("end of execute for inmemory and filtering and dc getti g...Call=>" + System.currentTimeMillis())  
    prstIns = con.prepareStatement("insert into ZB_TEMP_ARTVARGEBI_SUPP  ( ART_NR, VAR, GEBI_NR, LIEF_NR) values( ?,?,?,? )")
      /**
       * Inserting filtered artikels into temp table and
       * joining with the artikel supplier master data tables
       */
      filteredArtDcList.foreach(ele => {
        val artNr = ele._1
        val varNr = ele._2
        val gebiNr = ele._3
        val dcNo = ele._4

        prstIns.setInt(1, artNr)
        prstIns.setInt(2, varNr)
        prstIns.setInt(3, gebiNr)
        prstIns.setInt(4, dcNo)
        prstIns.addBatch()
      }) //end of foreach

      log.debug("Start  executeBatch for ZB_TEMP_ARTVARGEBI_SUPP...Call=>" + System.currentTimeMillis())
      prstIns.executeBatch() // insert  art var gebi into  temp table ZB_TEMP_ARTVARGEBI_SUPP
      log.debug("End  executeBatch for  ZB_TEMP_ARTVARGEBI_SUPP ...Call=>" + System.currentTimeMillis())
    
      log.info("NEW NEW Start of Art Dc supp list with updated percentages Preparation =>" + System.currentTimeMillis()) 
      val qryToExcute=qryForGetSuppArtDC+ params.getWhereClause()
    
      prst = con.prepareStatement(qryToExcute)
      prst.setInt(1,RootApp.vl)
         
         log.info("Start  qryForGetSuppArtDC ...Call=>" + System.currentTimeMillis())
          
         rs = prst.executeQuery()
         while(rs.next()){
            val suppNo= rs.getInt("lief_nr")
            val artNo= rs.getInt("ART_NR")
            val varNo= rs.getInt("VAR")
            val gebiNo= rs.getInt("gebi_nr")
            val dcNo= rs.getInt("dc_nr")
            val letz_aend_dat= rs.getDate("letz_aend_dat")
            val multi_supplier_id= rs.getInt("multi_supplier_id")
            val supplier_perc= rs.getInt("supplier_perc")
            val redist_status= rs.getInt("redist_status")
            val suppName = rs.getString("suppname")
            
            var suppList= ListBuffer[MultiSupplierEntity]()
             if( hmResults.contains(artNo,varNo,gebiNo,dcNo))
           {
             val suppEnty= new MultiSupplierEntity(multi_supplier_id,suppNo,suppName,supplier_perc,false)
             
             val suppList= hmResults.get(artNo,varNo,gebiNo,dcNo).get.suppList
             if(redist_status==2) hmResults.get(artNo,varNo,gebiNo,dcNo).get.reDiststatusCheck=2
             suppList+=suppEnty
           }
             else
             {
                val suppAssinEnty= new MultiSupplierAssignEntity(multi_supplier_id,artNo,"",varNo,gebiNo,dcNo,suppList,false, false)
                suppAssinEnty.reDiststatusCheck=redist_status
                val suppEnty= new MultiSupplierEntity(multi_supplier_id,suppNo,suppName,supplier_perc,false)
             
                suppAssinEnty.suppList+=suppEnty
              hmResults += ((artNo,varNo,gebiNo,dcNo) -> suppAssinEnty)
             }
            
          }
     if(hmResults.nonEmpty) suppAssignEntyList++=(hmResults.valuesIterator.toList)
    log.info("NEW NEW End of Art Dc supp list with updated percentages Preparation =>" + System.currentTimeMillis()) 
   
   log.info("Start of Article additonal info and filtering =>" + System.currentTimeMillis()) 
   // With Multiple suppliers check from filter selection
    if(params.multiSuppCheck==true) suppAssignEntyList= suppAssignEntyList.filter(ele =>  ele.suppList.filter(ele1 => ele1.supNo!=0).size >= 1) 
   
    suppAssignEntyList.foreach(ele =>if(articleMD.contains(ele.avg)){
         ele.artDesc = (articleMD.get(ele.avg).get.articleDescription)
        //allSuppliersList ++=ele.suppList.groupBy { ele => ele.supNo }.keys.toList
        ele.setTotalPercentage()
           })
           
   if(params.artDescription!= null && !params.artDescription.equals(""))   suppAssignEntyList= params.getArtBsdOnArtDescSearch(params.artDescription, suppAssignEntyList)        
           
           
    // Only zero check from filter selection       
   if(params.zeroQtyCheck==true)suppAssignEntyList= suppAssignEntyList.filter(ele =>  ele.totalPercentVal == 0) 
  
   // Setting Supplier Name for the supplier
  // if(!allSuppliersList.isEmpty) suppInfo= getSuppNameInfo(allSuppliersList)  
     
   suppAssignEntyList.foreach(ele => if(articleMD.contains(ele.avg))
     {
     ele.suppList= ele.suppList.sortWith((x, y) => x.percentage > y.percentage)
      
      
     })
     log.info("end of Article additonal info and filtering =>" + System.currentTimeMillis())
    
    con.commit()
    }
    catch {
      case sqlE: SQLException => {
        log.error("doLoadAllArtSuppDc () falied :", sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("doLoadAllArtSuppDc() failed:", e)
        throw e
      }
    } finally {
      if (rs != null) rs.close()
      if (prst != null) prst.close()
      if (prstIns != null) prstIns.close()
      if(con!=null) con.close()
    } //end of try

  
   suppAssignEntyList
   
  }

 
  /* Method to get all saved multi supplier data **/
    def doLoadSavedArtDCSuppData(con:Connection): HashMap[(Int,Int,Int,Int), MultiSupplierAssignEntity] = {
      
    val SavedsuppAssignEntyList=ListBuffer[MultiSupplierAssignEntity]()
    var hmResults = new scala.collection.mutable.HashMap[(Int,Int,Int,Int), MultiSupplierAssignEntity]
 
    var prst: PreparedStatement = null
    var prstIns: PreparedStatement = null
    var rs: ResultSet = null
   
    try{
      /*Get DB connection*/
      
       prstIns = con.prepareStatement(qryGetAllSavedMultiSupplieData)
        log.debug("qryGetAllSavedMultiSupplieData query" + qryGetAllSavedMultiSupplieData.toString())
       log.info("doLoadSavedArtDCSuppData method excution started")
       rs=prstIns.executeQuery()
       while(rs.next()){
         val multiSuppId= rs.getInt("multi_supplier_id")
         val artNo= rs.getInt("ART_NR")
         val varNo= rs.getInt("VAR")
         val gebiNo= rs.getInt("gebi_nr")
         val dcNo= rs.getInt("dc_nr")
         val suppNo= rs.getInt("lief_nr")
         val suppPercentage= rs.getInt("supplier_perc")
         val letz_aend_dat= rs.getDate("letz_aend_dat") 
         val redist_status= rs.getInt("redist_status")
       if( hmResults.contains(artNo,varNo,gebiNo,dcNo))
           {
            val suppList= hmResults.get(artNo,varNo,gebiNo,dcNo).get.suppList
            val suppEnty= new MultiSupplierEntity(multiSuppId,suppNo,"",suppPercentage,false)
            suppList+=suppEnty
           }
           else
           {
             var suppList= ListBuffer[MultiSupplierEntity]()
             val suppAssinEnty= new MultiSupplierAssignEntity(multiSuppId,artNo,"",varNo,gebiNo,dcNo,suppList,false,false)
             suppAssinEnty.reDiststatusCheck=redist_status
             val suppEnty= new MultiSupplierEntity(multiSuppId,suppNo,"",suppPercentage,false)
             suppAssinEnty.suppList+=suppEnty
             
             hmResults += ((artNo,varNo,gebiNo,dcNo) -> suppAssinEnty)
           }
       }
      }
    
      catch {
      case sqlE: SQLException => {
        log.error("doLoadSavedArtDCSuppData () falied :", sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("doLoadSavedArtDCSuppData() failed:", e)
        throw e
      }
    } finally {
      if (rs != null) rs.close()
      if (prst != null) prst.close()
      if (prstIns != null) prstIns.close()
      
    } //end of try
    hmResults
   }
 
 /** Method to save/ update the multi supplier % data in the Db tables*/   
    
  def doSaveOrUpdate(filteredList:ListBuffer[MultiSupplierAssignEntity],  userId:String):Int={
    var result=0
    var prst: PreparedStatement = null
    var prstIns: PreparedStatement = null
    var rs: ResultSet = null
    var con:Connection = null
    var updateChildSuppEntityList= ListBuffer[MultiSupplierEntity]()
    var insertChildSuppEntityList= ListBuffer[MultiSupplierEntity]()
     val filteredMap=filteredList.groupBy(ele=>(ele.artNr,ele.varNr,ele.gebiNr,ele.dcNr))
     try{
        /*Get DB connection*/
       con = RootApp.datasource.getConnection()
       con.setAutoCommit(false)
       log.info("doSaveOrUpdate method excution started")
       prstIns = con.prepareStatement("insert into ZB_TEMP_ARTVARGEBI_SUPP  ( ART_NR, VAR, GEBI_NR, LIEF_NR) values( ?,?,?,? )")
      /**
       * Inserting filtered artikels into temp table and
       * joining with the artikel supplier master data tables
       */
      filteredMap.foreach(ele => {
        val artNr = ele._1._1
        val varNr = ele._1._2
        val gebiNr =  ele._1._3
        val dcNr= ele._1._4
      
        prstIns.setInt(1, artNr)
        prstIns.setInt(2, varNr)
        prstIns.setInt(3, gebiNr)
         prstIns.setInt(4, dcNr)
        prstIns.addBatch()
      }) //end of foreach

      log.debug("Start  executeBatch for ZB_TEMP_ARTVARGEBI...Call=>" + System.currentTimeMillis())
      prstIns.executeBatch() // insert  art var gebi into  temp table ZB_TEMP_ARTVARGEBI
      log.debug("End  executeBatch for  ZB_TEMP_ARTVARGEBI ...Call=>" + System.currentTimeMillis())

       val savedMultiSuppData = doLoadSavedArtDCSuppData(con) 
       
       filteredMap.foreach( ele =>{
         savedMultiSuppData.contains(ele._1) match {
          case true => {
            
            val suppListFrmScr = filteredMap.get(ele._1).get.head.suppList.filter(ele=>ele.updateStatus==true)
            val  suppDBList = savedMultiSuppData.get(ele._1).get.suppList
            
            suppListFrmScr.foreach ( suppele => {
                
              suppDBList.groupBy(_.supNo).contains(suppele.supNo) match {
                case true => updateChildSuppEntityList+=suppele
                case false =>  
                  {
                    suppele.multiSuppID=savedMultiSuppData.get(ele._1).get.multiSuppID
                   insertChildSuppEntityList += suppele 
                  }
              }
              })
            
          }
          case false => result= insertParentChildRecordSuppEnty(ele._2.head, userId, con) 
       }
       })
     if(updateChildSuppEntityList.nonEmpty) result=updateChildRecordSuppEnty(updateChildSuppEntityList, userId, con)
     if(insertChildSuppEntityList.nonEmpty) result=insertChildRecordSuppEnty(insertChildSuppEntityList,userId,0 , con)
     if(updateChildSuppEntityList.nonEmpty)result=updateParentRecordReDistStatus(updateChildSuppEntityList,userId, con)
       con.commit()
      
      }
     catch {
      case sqlE: SQLException => {
        result= -1
        log.error("doLoadSavedArtDCSuppData () falied :", sqlE)
        throw sqlE
      }
      case e: Throwable => {
        result= -1
        log.error("doLoadSavedArtDCSuppData() failed:", e)
        throw e
      }
    } finally {
      if (rs != null) rs.close()
      if (prst != null) prst.close()
      if (prstIns != null) prstIns.close()
      if(con!=null) con.close()
    } //end of try
     result
  }  
  
  /*method to update Child Record in the multisuppliers detail table*/
  
  def updateChildRecordSuppEnty(suppEntyList: ListBuffer[MultiSupplierEntity], userId: String, con: Connection): Int = {
    var result = 0
    var pstmt: PreparedStatement = null
    pstmt = con.prepareStatement(qryUpdateMultiSupplierDetails)
       
    try {
      log.debug(" UpdateMultiSupplierDetailsQuery => " + qryUpdateMultiSupplierDetails)
      suppEntyList.foreach(suppEle => {
       
        /** updating percentage in multisuppliers table */
        pstmt.setInt(1, suppEle.percentage) 
        pstmt.setString(2, userId)
        
         pstmt.setInt(3, suppEle.multiSuppID ) 
          pstmt.setInt(4, suppEle.supNo ) 
        /** To set the auditing fields */
        //pstmt.setString(4, userId)
        
        pstmt.addBatch()
      }) // end of article loop
      pstmt.executeBatch()
      log.debug(" updateChildRecordSuppEnty successfully done ")
    } catch {
      case sqlE: SQLException => {
        log.error("updateChildRecordSuppEnty() SQL operation is failed:", sqlE)
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("updateChildRecordSuppEnty() operation is failed:", e)
        result = -1
        throw e
      }
    } finally {
      /** do finally operations */
      if (pstmt != null) pstmt.close()
    } //end of try

    result
  } //end of updateChildRecordSuppEnty
  
  
  
   /*method to update redist status to 1 for parent Record in the multisuppliers  table*/
  
  def updateParentRecordReDistStatus(suppEntyList: ListBuffer[MultiSupplierEntity], userId: String, con: Connection): Int = {
    var result = 0
    var pstmtent: PreparedStatement = null
    
    pstmtent = con.prepareStatement(qryUpdateMultiSupplierReDistStatus)
    val multiSuppIdList=suppEntyList.groupBy { ele => ele.multiSuppID }.keys.toList
    
    try {
      log.debug(" updateParentRecordReDistStatus => " + qryUpdateMultiSupplierReDistStatus)
      multiSuppIdList.foreach(ele => {
        pstmtent.setString(1, userId)
        pstmtent.setInt(2, ele )
        pstmtent.addBatch()
        
      }) // end of article loop
      pstmtent.executeBatch()
      
      log.debug(" updateParentRecordReDistStatus successfully done ")
    } catch {
      case sqlE: SQLException => {
        log.error("updateParentRecordReDistStatus() SQL operation is failed:", sqlE)
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("updateParentRecordReDistStatus() operation is failed:", e)
        result = -1
        throw e
      }
    } finally {
      /** do finally operations */
      if (pstmtent != null) pstmtent.close()
    } //end of try

    result
  } //end of updateParentRecordReDistStatus
  
  
  /*method to insert Record in the multisuppliers  table*/
  
  def insertChildRecordSuppEnty(suppEntyList: ListBuffer[MultiSupplierEntity], userId: String,Multi_Supplier_Id:Int=0, con: Connection): Int = {
    var result = 0
    var pstmt: PreparedStatement = null
    pstmt = con.prepareStatement(qryInsertMultiSupplierDetails)
    try {
      log.debug(" InsertMultiSupplierDetailsQuery=> " + qryInsertMultiSupplierDetails)
   
      suppEntyList.filter(ele=>ele.updateStatus==true).foreach(suppEle => {
        /** updating price in zb_lief_bestellung */
          pstmt.setInt(1, getMulti_Supplier_Details_Id(con))
          pstmt.setInt(2,  if(Multi_Supplier_Id!=0)  Multi_Supplier_Id else suppEle.multiSuppID)
          pstmt.setInt(3, suppEle.supNo ) 
          pstmt.setInt(4, suppEle.percentage) 
          pstmt.setString(5, userId)
          pstmt.setDate(6, DateUtil.getCurrentDate())
          pstmt.setString(7, userId)
          pstmt.setDate(8, DateUtil.getCurrentDate())
          pstmt.setInt(9, 1)
         
       pstmt.addBatch()
      }) // end of supplier loop
      pstmt.executeBatch()

      log.debug(" updateChildRecordSuppEnty successfully done ")
    } catch {
      case sqlE: SQLException => {
        log.error("updateChildRecordSuppEnty() SQL operation is failed:", sqlE)
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("updateChildRecordSuppEnty() operation is failed:", e)
        result = -1
        throw e
      }
    } finally {
      /** do finally operations */
      if (pstmt != null) pstmt.close()
    } //end of try

    result
  } //end of updateChildRecordSuppEnty
  
  /*method to insert/update Child Record in the multisuppliers  tables*/
  
  def insertParentChildRecordSuppEnty(suppAssignEnty:MultiSupplierAssignEntity, userId: String, con: Connection): Int = {
    var result = 0
    var pstmt: PreparedStatement = null
    pstmt = con.prepareStatement(qryInsertParentMultiSupplier)
    try {
      log.debug(" InsertParentMultiSupplierQuery=> " + qryInsertParentMultiSupplier)
    
        /** updating price in zb_lief_bestellung */
        val Multi_Supplier_Id =getMulti_Supplier_Id(con)
         pstmt.setLong(1, Multi_Supplier_Id ) 
          pstmt.setInt(2, suppAssignEnty.artNr ) 
          pstmt.setInt(3, suppAssignEnty.varNr) 
          pstmt.setInt(4, suppAssignEnty.gebiNr ) 
          pstmt.setInt(5, suppAssignEnty.dcNr) 
          pstmt.setString(6, userId)
          pstmt.setDate(7, DateUtil.getCurrentDate())
          pstmt.setString(8, userId)
          pstmt.setDate(9, DateUtil.getCurrentDate())
          pstmt.setInt(10, 1)
         
          pstmt.executeUpdate()
          
         insertChildRecordSuppEnty(suppAssignEnty.suppList,userId: String,Multi_Supplier_Id,con)

      log.debug(" updateChildRecordSuppEnty successfully done ")
    } catch {
      case sqlE: SQLException => {
        log.error("updateChildRecordSuppEnty() SQL operation is failed:", sqlE)
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("updateChildRecordSuppEnty() operation is failed:", e)
        result = -1
        throw e
      }
    } finally {
      /** do finally operations */
      if (pstmt != null) pstmt.close()
    } //end of try

    result
  } //end of updateChildRecordSuppEnty
  
  
  
   /*method to delete parent and Child Record in the multisuppliers  tables*/
  
  def deleteParentChildRecordSuppEnty(suppEnty: MultiSupplierAssignEntity, userId: String): Int = {
    var result = 0
    var pstmt: PreparedStatement = null
    var pstmtment: PreparedStatement = null
    var prestmt: PreparedStatement = null
    var con:Connection=null
    var rs:ResultSet =null
    var multiSuppId= 0
    try {
      log.debug(" qryTOGetMultiSupplierDetails => " + qryTOGetMultiSupplierDetails)
         /*Get DB connection*/
      con = RootApp.datasource.getConnection()
     pstmt = con.prepareStatement(qryTOGetMultiSupplierDetails)
   
        /** updating price in zb_lief_bestellung */
        pstmt.setFloat(1, suppEnty.artNr) 
        pstmt.setInt(2, suppEnty.varNr ) 
        pstmt.setInt(3, suppEnty.gebiNr ) 
        pstmt.setInt(4, suppEnty.dcNr ) 
        rs=pstmt.executeQuery()
        while(rs.next())
        {
          multiSuppId=  rs.getInt("multi_supplier_id")
        }
      
       pstmtment = con.prepareStatement(qryToDelMultiSuppChildRec)
       pstmtment.setInt(1, multiSuppId) 
       prestmt = con.prepareStatement(qryToDelMultiSuppParentRec)
       prestmt.setInt(1, multiSuppId) 
       pstmtment.executeUpdate()
       prestmt.executeUpdate()
   
      log.info(" deleteParentChildRecordSuppEnty successfully done ")
    } catch {
      case sqlE: SQLException => {
        log.error("deleteParentChildRecordSuppEnty() SQL operation is failed:", sqlE)
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("deleteParentChildRecordSuppEnty() operation is failed:", e)
        result = -1
        throw e
      }
    } finally {
      /** do finally operations */
      if (pstmt != null) pstmt.close()
      if (pstmtment != null) pstmt.close()
      if (prestmt != null) pstmt.close()
      if(rs!=null ) rs.close()
      if(con!=null ) con.close()
    } //end of try

    result
  } //end of deleteParentChildRecordSuppEnty
  
  
   /*Generate sequence ID  for the table zb_multi_supplier table from the sequence  ZB_MULTI_SUPP_ID_SEQ  */
  def getMulti_Supplier_Id(con: Connection): Int = {
    var seq: Int = -1;
    var pstmt: PreparedStatement = null
    try {
      pstmt = con.prepareStatement(query4Multi_Supplier_Id)
      log.debug(" query4Multi_Supplier_Id =>" + query4Multi_Supplier_Id)
      if (con != null) {
        var rs = pstmt.executeQuery()
        if (rs.next()) seq = rs.getInt("multi_supplier_id")
        if (rs != null) rs.close()
      }
    } catch {
      case sqlE: SQLException => {
        log.error(" SupplierAssignGlue() => query4Multi_Supplier_Id() is failed:" ,sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("SupplierAssignGlue() => query4Multi_Supplier_Id() is failed:" ,e)
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close()
    } //end of try
    seq
  } //end of getMulti_Supplier_Id 
  
    
   /*Generate sequence ID  for the table zb_multi_supplier_details table from the sequence  ZB_MULTI_SUPP_DET_ID_SEQ  */
  def getMulti_Supplier_Details_Id(con: Connection): Int = {
    var seq: Int = -1;
    var pstmt: PreparedStatement = null
    try {
      pstmt = con.prepareStatement(query4Multi_Supplier_details_Id)
      log.debug(" query4Multi_Supplier_details_Id =>" + query4Multi_Supplier_details_Id)
      if (con != null) {
        var rs = pstmt.executeQuery()
        if (rs.next()) seq = rs.getInt("multi_supplier_detail_id")
        if (rs != null) rs.close()
      }
    } catch {
      case sqlE: SQLException => {
        log.error(" SupplierAssignGlue() => getMulti_Supplier_Details_Id() is failed:" ,sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("SupplierAssignGlue() => getMulti_Supplier_Details_Id() is failed:" ,e)
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close()
    } //end of try
    seq
  } //end of getMulti_Supplier_Details_Id 
 
  
 
  
  
  
  val qryForGetSuppArtDC= """
      select 
distinct a.art_nr, a.var, a.gebi_nr, a.dc_nr,a.lief_nr,a.letz_aend_dat, nvl(b.multi_supplier_id,0) multi_supplier_id
,nvl( b.supplier_perc, 0) supplier_perc,nvl( b.redist_status ,1)redist_status,a.suppname
from (
SELECT DISTINCT avgdc.art_nr, avgdc.var, avgdc.gebi_nr, avgdc.LIEF_NR dc_nr, a.lief_nr ,c.letz_aend_dat,a.suppname
           FROM (SELECT DISTINCT li.lief_nr, lief.art_nr, lief.var, lief.gebi_nr,li.match_name as suppname
                   FROM li_lieferant li,
                        li_allg liallg,
                        ma_var_gebi_lief lief,
                        (SELECT art_nr, var, gebi_nr, lief_nr,
                                sperr2.hier_lfd,
                                NVL (sperr_stat_vl,
                                     sperr_stat_vl0) sperr_stat
                           FROM (SELECT ma.art_nr, ma.var, ma.gebi_nr,
                                        ma.lief_nr, ma.hier_lfd,
                                        ma.sperr_stat sperr_stat_vl0,
                                        LEAD (ma.sperr_stat, 1) OVER (PARTITION BY ma.art_nr, ma.var, ma.gebi_nr, ma.lief_nr ORDER BY ma.hier_lfd,
                                         ma.gueltig_ab) sperr_stat_vl,
                                        LAG (ma.hier_lfd, 1) OVER (PARTITION BY ma.art_nr, ma.var, ma.gebi_nr, ma.lief_nr ORDER BY ma.hier_lfd DESC,
                                         ma.gueltig_ab) previous_vl,
                                        LEAD (ma.hier_lfd, 1) OVER (PARTITION BY ma.art_nr, ma.var, ma.gebi_nr, ma.lief_nr ORDER BY ma.hier_lfd,
                                         ma.gueltig_ab) next_vl
                                   FROM ma_hier_var_gebi_lief_dat ma,
                                        rt_vl2 vl
                                  WHERE 1 = 1
                                    AND ma.hier_lfd IN (0, vl.hier_lfd)

                                    AND TRUNC (SYSDATE+1) BETWEEN ma.gueltig_ab
                                                            AND ma.gueltig_bis
                                    AND TRUNC (SYSDATE+1) BETWEEN vl.gueltig_ab
                                                            AND vl.gueltig_bis
                                    AND vl = ? -- VL Technical ID
                                    AND NOT EXISTS (
                                         SELECT ats.wert_von
                                           FROM am_t_steuerung ats
                                          WHERE TO_NUMBER (wert_von) =
                                                        TO_NUMBER (ma.lief_nr)
                                            AND UPPER (dg_name) LIKE '%MDL%')) sperr2,
                                rt_vl2 vl2
                          WHERE 1 = 1
                            AND (   sperr2.hier_lfd = 0
                                 OR sperr2.hier_lfd = vl2.hier_lfd
                                )
                            AND previous_vl IS NULL) sperr
                  WHERE lief.art_nr = sperr.art_nr
                    AND lief.var = sperr.var
                    AND lief.gebi_nr = sperr.gebi_nr
                    AND lief.lief_nr = liallg.lief_nr
                    AND lief.lief_nr = li.lief_nr
                    AND lief.lief_nr = sperr.lief_nr
                    AND sperr.sperr_stat = 0
                    AND liallg.loesch_kz = 0
                    AND liallg.lief_art != ( select zb020k01.get_lief_kz from dual where 1=1 and rownum < 2) 
                    AND TRUNC (SYSDATE + 1) BETWEEN liallg.gueltig_ab
                                                AND liallg.gueltig_bis) a,
                zb_projektartikel_xd c
          ,ZB_TEMP_ARTVARGEBI_SUPP avgdc
WHERE           1 = 1
            AND a.art_nr = c.art_nr
            AND a.gebi_nr = c.gebi_nr
            AND a.var = c.var
            AND avgdc.art_nr = c.art_nr
            AND avgdc.var = c.var
            AND avgdc.gebi_nr = c.gebi_nr
           AND trunc(sysdate+1) between c.gueltig_ab and c.gueltig_bis
) a

LEFT OUTER JOIN (
  select m1.art_nr,m1.var,m1.gebi_nr,m1.lager_lief_nr dc_nr ,m2.lief_nr ,m1.letz_aend_dat ,m2.multi_supplier_id 
      ,m2.supplier_perc ,
       m1.redist_status   from zb_multi_supplier m1,zb_multi_supplier_details m2 ,ZB_TEMP_ARTVARGEBI_SUPP artdc
      where m1.multi_supplier_id=m2.multi_supplier_id
      and m1.art_nr= artdc.art_nr
      and m1.var= artdc.var
      and m1.gebi_nr = artdc.gebi_nr
      and m1.lager_lief_nr =artdc.LIEF_NR
       ) b
      
      
     on 
       b.art_nr= a.art_nr 
      and b.var= a.var
      and b.gebi_nr = a.gebi_nr
      and b.LIEF_NR =a.LIEF_NR
      and b.dc_nr = a.dc_nr	  

"""
  
              
    /* Query to load all the multi supplier data from zb_multi_supplier and  zb_multi_supplier_details table*/ 
   
           
    val qryGetAllSavedMultiSupplieData= """
      select m1.multi_supplier_id,m1.art_nr,m1.var,m1.gebi_nr,m1.lager_lief_nr dc_nr,m2.lief_nr,supplier_perc,
      m1.letz_aend_dat , m1.redist_status from zb_multi_supplier m1,zb_multi_supplier_details m2 ,ZB_TEMP_ARTVARGEBI_SUPP artDc
      where m1.multi_supplier_id=m2.multi_supplier_id
      and m1.art_nr= artdc.art_nr
      and m1.var= artdc.var
      and m1.gebi_nr = artdc.gebi_nr
      and m1.lager_lief_nr =artdc.LIEF_NR
      """
    
    

    /* Query to insert the multi_supplier data into zb_multi_supplier table*/
    val qryInsertParentMultiSupplier ="""
      insert into zb_multi_supplier (
      multi_supplier_id,art_nr,var,gebi_nr,lager_lief_nr,erst_pers_nr,erst_dat,aend_pers_nr,letz_aend_dat,redist_status) values(?,?,?,?,?, ?,?,?,?,?)
      """          
    
    /* Query to update the percentage data into zb_multi_supplier_details table*/ 
      
    val qryUpdateMultiSupplierDetails = """ update zb_multi_supplier_details set supplier_perc =?,erst_pers_nr=?,active_status=1  where multi_supplier_id=? and lief_nr=? """
    
    /* Query to update the redistactivestatus data into zb_multi_supplier table*/ 
      
    val qryUpdateMultiSupplierReDistStatus = """ update zb_multi_supplier set redist_status =1,erst_pers_nr=? where multi_supplier_id=?  """
   
   
    /* Query to insert the multi_supplier data into zb_multi_supplier_details table*/
    val qryInsertMultiSupplierDetails ="""  insert into zb_multi_supplier_details (id,multi_supplier_id,lief_nr,supplier_perc,erst_pers_nr,
      erst_dat,aend_pers_nr,letz_aend_dat,active_status) values(?,?,?,?,?,?,?,?,?)      
      """
      /* Query to get the multi_supplier_id of zb_multi_supplier table*/
     val query4Multi_Supplier_Id = "SELECT ZB_MULTI_SUPP_ID_SEQ.NEXTVAL as multi_supplier_id FROM dual"      
     
       /* Query to get the multi_supplier_detail_id of zb_multi_supplier_details table*/
     val query4Multi_Supplier_details_Id = "SELECT ZB_MULTI_SUPP_DET_ID_SEQ.NEXTVAL as multi_supplier_detail_id FROM dual" 
     
     
  val  qryTOGetMultiSupplierDetails="""select multi_supplier_id from zb_multi_supplier where art_nr=? and var=? and gebi_nr=? and lager_lief_nr=?"""
  
  val qryToDelMultiSuppParentRec =""" delete from  zb_multi_supplier where multi_supplier_id=?"""
  val qryToDelMultiSuppChildRec =""" delete from zb_multi_supplier_details where multi_supplier_id=?"""
  
  
  

}