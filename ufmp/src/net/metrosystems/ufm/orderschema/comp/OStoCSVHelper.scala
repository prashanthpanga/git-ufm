package net.metrosystems.ufm.orderschema.comp

import java.sql.Date
import scala.annotation.serializable
import org.apache.wicket.request.{ IRequestCycle, IRequestHandler }
import javax.servlet.http.HttpServletResponse
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.RootWebpage
import net.metrosystems.ufm.orderschema.entity.OSGlue
import net.metrosystems.ufm.orderschema.entity.OSStoreEntity
import net.metrosystems.ufm.orderschema.entity.OSGroupDefEntity
import net.metrosystems.ufm.orderschema.entity.OSGroupEntity
import scala.collection.mutable.ListBuffer
import net.metrosystems.base.util.reporting.Row
import net.metrosystems.base.util.reporting.Cell
import net.metrosystems.base.util.reporting.XMLReport
import net.metrosystems.base.web.RootAppConstants
import net.metrosystems.ufm.orderschema.entity.OSGroupEntity

object OStoCSVHelper {
  /*
        		 * BOM in this case is the representation of Byte Order Mark
        		 * the 3 bytes contained in the array are representing the byte value of 'BOM'
        		 * BOM is needed at the start of the csv in order for excel to recognise the file being encoded in UTF-8
        		 * Using this prefix the .csv file will be correctly opened by excel.
        		 */
  val bom = Array(239.toByte, 187.toByte, 191.toByte)
        		
  def sgToCsv(sg: List[OSGroupDefEntity], stores: List[OSStoreEntity], base: RootWebpage){
    var s = ""
    def storeConv(o: OSGroupDefEntity):String={
      val stList = for(st <- stores.sortBy((a) => a.bkz)) 
        yield{
        var str = ""
        val opt = o.grpStores.find(innerStore => innerStore.bkz.getOrElse(-1) == st.bkz.getOrElse(-2))
        
        opt match{
          case Some(x) => if(x.isSelected) str = "X"
          case None =>
        }
        str
      }
      stList.mkString(";")
    }
    val finList = for(e <- sg.sortBy(e => e.groupID))yield (e.groupID.getOrElse("0") + ";" + e.groupName + ";" + storeConv(e))
    s = ";;" + (for(st <- stores.sortBy(a => a.bkz))yield st.bkz.getOrElse(0) + " - " + st.bkz_desc).mkString(";") + "\n" 
    s += finList.mkString("\n")
    base.getRequestCycle().scheduleRequestHandlerAfterCurrent(new IRequestHandler() {
    	 
        override def detach(requestCycle: IRequestCycle) {}

        override def respond(requestCycle: IRequestCycle) {
        	try {
        		
	            val httpResponse = requestCycle.getResponse().getContainerResponse().asInstanceOf[HttpServletResponse]
	            httpResponse.setContentType("text/csv; charset=UTF-8")
	            httpResponse.setCharacterEncoding("UTF-8")
	            val filename = "StoreGroup_Report.csv"
	            httpResponse.setHeader("Content-disposition", "attachment; filename=" + filename)
	            val res = httpResponse.getOutputStream()
	            res.write(bom);
	            res.write(s.getBytes("UTF-8"))
	         } catch {
	            case e: IllegalStateException => log.error("")
	            case _:Throwable => log.error("")
	         }
        }
     })
  }
    def osToCsv(puar: String, os: OSGroupEntity, base: RootWebpage) = {
	  var s = ""
	    
	  // Init OS Text
	  s += base.getI18n("puar") + ";" + puar + "\n"
	  s += base.getI18n("orderSchema") + ";" + os._id.getOrElse("-") + ";" + os._name + "\n\n"
	  
	  // os Definitions
	  
	  for(osd <- os._lbDefs){
	    
		s += base.getI18n("osgDefinition") + ";" + osd.rowId + ";" + osd._comment + "\n"
	    s += base.getI18n("osgDefValidFrom") + ";" + osd._validFrom + "\n"
	    s += base.getI18n("osgDefValidTill") + ";" + (if(osd._validTill != null){osd._validTill} else {" "}) + "\n\n"
	    
	    s += ";;;"
	    s += base.getI18n("monday") + ";" + base.getI18n("exception") + ";"
	    s += base.getI18n("tuesday") + ";" + base.getI18n("exception") + ";"
	    s += base.getI18n("wednesday") + ";" + base.getI18n("exception") + ";"
	    s += base.getI18n("thursday") + ";" + base.getI18n("exception") + ";"
	    s += base.getI18n("friday") + ";" + base.getI18n("exception") + ";"
	    s += base.getI18n("saturday") + ";" + base.getI18n("exception") + ";"
	    s += base.getI18n("sunday") + ";" + base.getI18n("exception") + ";\n"
	    var k = ""
	    for(store <- osd._osStores){
	      var t = ""
	      t += base.getI18n("lSID") + ": " + store.bkz.getOrElse("-") + ";"
	      t += base.getI18n("leadTime1") + ";"
	      t += store._LT1.getOrElse("-") + ";"
	      t += (if(store.bestelltag_Mo){"X"} else {" "}) + ";" + store.lieferzeit1_Mo.getOrElse("") + ";"
	      t += (if(store.bestelltag_Di){"X"} else {" "}) + ";" + store.lieferzeit1_Di.getOrElse("") + ";"
	      t += (if(store.bestelltag_Mi){"X"} else {" "}) + ";" + store.lieferzeit1_Mi.getOrElse("") + ";"
	      t += (if(store.bestelltag_Do){"X"} else {" "}) + ";" + store.lieferzeit1_Do.getOrElse("") + ";"
	      t += (if(store.bestelltag_Fr){"X"} else {" "}) + ";" + store.lieferzeit1_Fr.getOrElse("") + ";"
	      t += (if(store.bestelltag_Sa){"X"} else {" "}) + ";" + store.lieferzeit1_Sa.getOrElse("") + ";"
	      t += (if(store.bestelltag_So){"X"} else {" "}) + ";" + store.lieferzeit1_So.getOrElse("") + ";\n;"
	      t += base.getI18n("leadTime2") + ";" + store._LT2.getOrElse("-") + ";"
	      t += (if(store.zweitelief_Mo){"X"} else {" "}) + ";" + store.lieferzeit2_Mo.getOrElse("") + ";"
	      t += (if(store.zweitelief_Di){"X"} else {" "}) + ";" + store.lieferzeit2_Di.getOrElse("") + ";"
	      t += (if(store.zweitelief_Mi){"X"} else {" "}) + ";" + store.lieferzeit2_Mi.getOrElse("") + ";"
	      t += (if(store.zweitelief_Do){"X"} else {" "}) + ";" + store.lieferzeit2_Do.getOrElse("") + ";"
	      t += (if(store.zweitelief_Fr){"X"} else {" "}) + ";" + store.lieferzeit2_Fr.getOrElse("") + ";"
	      t += (if(store.zweitelief_Sa){"X"} else {" "}) + ";" + store.lieferzeit2_Sa.getOrElse("") + ";"
	      
	      t += "\n"
	      store.bkz match {
	        case Some(x) => 
	          k += t
	        case None =>
	          s += t
	      }
	    }
	    s += k
	    s += "\n--------;--------;--------;--------;--------;--------;--------;--------;--------;--------;--------;--------;--------;--------;--------;--------;--------\n\n\n"
	  }

      base.getRequestCycle().scheduleRequestHandlerAfterCurrent(new IRequestHandler() {

        override def detach(requestCycle: IRequestCycle) {}

        override def respond(requestCycle: IRequestCycle) {
          try {
            val httpResponse = requestCycle.getResponse().getContainerResponse().asInstanceOf[HttpServletResponse]
            httpResponse.setContentType("text/csv")
            val filename = "PUAR_" + puar + "_OS_" + os._id.getOrElse(0) + ".csv"
            httpResponse.setHeader("Content-disposition", "attachment; filename=" + filename)
            val res = httpResponse.getOutputStream()
            res.write(bom)
            res.write(s.getBytes("UTF-8"))
          } catch {
            case e: IllegalStateException => log.error("")
            case _:Throwable => log.error("")
          }
        }
      });
  }
  
  def osToXml(puar: String, os: OSGroupEntity, base: RootWebpage) = {
    log.info(s"${RootAppConstants.TRANS_BEGIN} OS TO XML process started")
	  var s = ""
	  /*
	   * See the package base.util.reporting for the classes used for xml reporting
	   */
	   // generating the base header
	  val report = new XMLReport
	  // Init OS Text
	  //generating a Row
	  val puarRow = new Row
	  // Example of cells, containg values and getting applied a style id.
	  puarRow.addCell(new Cell(base.getI18n("puar"), styleID = Some("s23")))
	  puarRow.addCell(new Cell(puar.toInt, styleID = Some("s23")))
	  puarRow.addCell(new Cell(""))
	  puarRow.addCell(new Cell("", mergeAcross = Some(1), styleID=Some("m155534224")))
	  report.addRows(puarRow)
	  val osRow = new Row
	  osRow.addCell(new Cell(base.getI18n("orderSchema"), styleID = Some("s21")))
	  osRow.addCell(new Cell(os._id.getOrElse("-"), styleID = Some("s21")))
	  osRow.addCell(new Cell(os._name, mergeAcross=Some(2), styleID = Some("m155534204")))
	  report.addRows(osRow)
	  report.addRows(new Row)
	  report.addRows(new Row)
	  // os Definitions
	  val tempList = new ListBuffer[Row]
	  // since the report takes both a single row or a list of rows you can also first create some rows and than 
	  // add them to the report.
	  // There is no need to directly add a new row
	  for(osd <- os._lbDefs){
	    val osdRow = new Row
	    osdRow.addCell(new Cell(base.getI18n("osgDefinition"),mergeAcross = Some(1), styleID = Some("s29")))
	    osdRow.addCell(new Cell(osd.rowId, styleID = Some("s33")))
	    osdRow.addCell(new Cell(osd._comment,mergeAcross = Some(1), styleID = Some("m155534224")))
		report.addRows(osdRow)
	    val osdFrom = new Row
	    osdFrom.addCell(new Cell("", styleID = Some("s38")))
	    osdFrom.addCell(new Cell(base.getI18n("osgDefValidFrom"), styleID = Some("s39")))
	    osdFrom.addCell(new Cell(osd._validFrom, styleID = Some("s40")))
	    osdFrom.addCell(new Cell("", styleID = Some("s39")))
	    osdFrom.addCell(new Cell("", styleID = Some("s41")))
	    report.addRows(osdFrom)
	    val osdTill = new Row
	    osdTill.addCell(new Cell("", styleID = Some("s43")))
	    osdTill.addCell(new Cell(base.getI18n("osgDefValidTill"), styleID = Some("s44")))
	    osdTill.addCell(new Cell((if(osd._validTill != null){osd._validTill} else {" "}), styleID = Some("s45")))
	    osdTill.addCell(new Cell("", styleID = Some("s44")))
	    osdTill.addCell(new Cell("", styleID = Some("s46")))
	    report.addRows(osdTill)
	    
	    val tableHead = new Row
	    tableHead.addCell(new Cell("", styleID = Some("s47")))
	    tableHead.addCell(new Cell("", styleID = Some("s39")))
	    tableHead.addCell(new Cell("", styleID = Some("s39")))
	    tableHead.addCell(new Cell(base.getI18n("monday"), styleID = Some("s48")))
	    tableHead.addCell(new Cell(base.getI18n("tuesday"), styleID = Some("s49")))
	    tableHead.addCell(new Cell(base.getI18n("wednesday"), styleID = Some("s49")))
	    tableHead.addCell(new Cell(base.getI18n("thursday"), styleID = Some("s49")))
	    tableHead.addCell(new Cell(base.getI18n("friday"), styleID = Some("s49")))
	    tableHead.addCell(new Cell(base.getI18n("saturday"), styleID = Some("s49")))
	    tableHead.addCell(new Cell(base.getI18n("sunday"), styleID = Some("s50")))
	    tableHead.addCell(new Cell("", styleID = Some("s38")))
	    report.addRows(tableHead)
	    
	    for(store <- osd._osStores.sortWith((x,y) => x.bkz.getOrElse(0) < y.bkz.getOrElse(0))){
	      var t = ""
	      // an example of how to create a table with the different cell types and styles 
	      // it's a use of match case to determine which cells should be generated
	      def getCell(deliver: Boolean, exception :Option[Int], sndRow: Boolean):Cell={
	        if(deliver){
	          exception match{
	            case Some(x) =>
	              	(sndRow) match{
	              	  case (true) => new Cell(x, styleID = Some("s67"))
	              	  case (false) => new Cell(x, styleID = Some("s68"))
	              	} 
	            case None =>
	              (sndRow) match{
	              	  case (true) => new Cell("x", styleID = Some("s62"))
	              	  case (false) => new Cell("x", styleID = Some("s55"))
	              	} 
	          }
	        }else{
	         (sndRow) match{
	              	  case (true) => new Cell("", styleID = Some("s59"))
	              	  case (false) => new Cell("", styleID = Some("s56"))
	              	}  
	        }
	      }
	        
	      val store1 = new Row()
	      store1.addCell(new Cell(base.getI18n("lSID") + ": " + store.bkz.getOrElse("-"), styleID = Some("s64")))
	      store1.addCell(new Cell(base.getI18n("leadTime1"), styleID = Some("s53")))
	      store1.addCell(new Cell(store._LT1.getOrElse("-"), styleID = Some("s54")))
	      store1.addCell(getCell(store.bestelltag_Mo, store.lieferzeit1_Mo, false))
	      store1.addCell(getCell(store.bestelltag_Di, store.lieferzeit1_Di, false))
	      store1.addCell(getCell(store.bestelltag_Mi, store.lieferzeit1_Mi, false))
	      store1.addCell(getCell(store.bestelltag_Do, store.lieferzeit1_Do, false))
	      store1.addCell(getCell(store.bestelltag_Fr, store.lieferzeit1_Fr, false))
	      store1.addCell(getCell(store.bestelltag_Sa, store.lieferzeit1_Sa, false))
	      store1.addCell(getCell(store.bestelltag_So, store.lieferzeit1_So, false))
	      store1.addCell(new Cell("", styleID = Some("s38")))
	      
	      val store2 = new Row()
	      store2.addCell(new Cell("", styleID = Some("s58")))
	      store2.addCell(new Cell(base.getI18n("leadTime2"), styleID = Some("s59")))
	      store2.addCell(new Cell(store._LT2.getOrElse("-"), styleID = Some("s60")))
	      store2.addCell(getCell(store.zweitelief_Mo, store.lieferzeit2_Mo, true))
	      store2.addCell(getCell(store.zweitelief_Di, store.lieferzeit2_Di, true))
	      store2.addCell(getCell(store.zweitelief_Mi, store.lieferzeit2_Mi, true))
	      store2.addCell(getCell(store.zweitelief_Do, store.lieferzeit2_Do, true))
	      store2.addCell(getCell(store.zweitelief_Fr, store.lieferzeit2_Fr, true))
	      store2.addCell(getCell(store.zweitelief_Sa, store.lieferzeit2_Sa, true))
	      store2.addCell(getCell(store.zweitelief_So, store.lieferzeit2_So, true))
	     store2.addCell(new Cell("", styleID = Some("s38")))
	      
	      store.bkz match {
	        case Some(x) => 
	          tempList.append(store1)
	          tempList.append(store2)
	        case None =>
	          report.addRows(store1)
	          report.addRows(store2)
	      }
	    }
	    report.addRows(tempList.toList) 
	    tempList.clear() /* QC_18182 fix */
	    val placeholder = new Row
	    for(i <-1 to 10){
	      placeholder.addCell(new Cell("", styleID = Some("s33")))
	    }
	    report.addRows(placeholder)
	    val placeholder2 = new Row
	    for(i <-1 to 10){
	      placeholder2.addCell(new Cell(""))
	    }
	    report.addRows(placeholder2)
	    
	    report.addRows(new Row)
	  }
	  // the output of the xml file is similar to a .csv report
	  // Only difference: No Byte order mark need to be put in front since xml itself contains the UTF-8 Info.
      base.getRequestCycle().scheduleRequestHandlerAfterCurrent(new IRequestHandler() {

        override def detach(requestCycle: IRequestCycle) {}

        override def respond(requestCycle: IRequestCycle) {
          try {
            val httpResponse = requestCycle.getResponse().getContainerResponse().asInstanceOf[HttpServletResponse]
            httpResponse.setContentType("text/csv")
            val filename = "PUAR_" + puar + "_OS_" + os._id.getOrElse(0) + ".xml"
            httpResponse.setHeader("Content-disposition", "attachment; filename=" + filename)
            val res = httpResponse.getOutputStream()
            res.write(report.xml.getBytes("UTF-8"))
          } catch {
            case e: IllegalStateException => log.error("")
            case _:Throwable => log.error("")
          }
        }
      });
      log.info(s"${RootAppConstants.TRANS_END} OS TO XML process Ended")
  }
}