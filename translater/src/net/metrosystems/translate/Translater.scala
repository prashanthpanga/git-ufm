package net.metrosystems.translate

import java.io.File
import java.io.FileInputStream
import java.io.FileOutputStream
import java.util.Properties
import scala.collection.JavaConversions._
import scala.collection.mutable.HashMap
import scala.collection.mutable.Map
import org.apache.commons.cli.CommandLine
import org.apache.commons.cli.CommandLineParser
import org.apache.commons.cli.HelpFormatter
import org.apache.commons.cli.OptionBuilder
import org.apache.commons.cli.Options
import org.apache.commons.cli.ParseException
import org.apache.commons.cli.PosixParser
import org.apache.poi.hssf.usermodel.HSSFRichTextString
import org.apache.poi.hssf.usermodel.HSSFRow
import org.apache.poi.hssf.usermodel.HSSFSheet
import org.apache.poi.hssf.usermodel.HSSFWorkbook
import org.apache.poi.hssf.util.HSSFColor
import org.apache.poi.ss.usermodel.CellStyle
import java.io.OutputStreamWriter
import java.io.BufferedWriter
import scala.collection.mutable.ListBuffer
import scala.collection.mutable.ListMap
import java.io.InputStreamReader
import java.io.BufferedReader
import java.util.Properties
import org.apache.poi.hssf.record.cf.PatternFormatting
import java.io.FilenameFilter

object Translater {
	private var path = ""
	private var resource = ""
	
	def main(args: Array[String]) = {
		
		/* package: net.metrosystems.ufm.common.translate
		   
		   Types of calls		   
		   1) properties --> ExcelFile	 
						Example: -X -D H:/UFM_Uebersetzungen/neu -R reports -T ru_RU -S en_US
		               	 -X -D H:/UFM/temp_test/property_test -R reports -T pl_PL -S pl_PL
		               	 
		   2) ExcelFile --> properties
						Example:  -F -D H:/UFM_Uebersetzungen/neu -R common -T tr_TR -S tr_TR start 
		                  -F -D H:/UFM/temp_test/property_test -R reports -T pl_PL -S pl_PL    */  
		  		 
		/* create the command line parser */
		var parser: CommandLineParser  = new PosixParser()

		/* create the Options */
		var options = new Options()		
		options.addOption("S","source-lang",true,"Country code of the source properties; eg. de_DE Default: de_DE");
		options.addOption("T","target-lang",true,"Country code of the target properties; eg. en_US Default: en_US");
		options.addOption("D","drive",true,"Drive name; eg. c:/ Default: c:/");
		options.addOption("X","to-xls",false,"Creates a XLS-File from properties");
		options.addOption("F","to-prop",false,"Creates properties from XLS");
						
		OptionBuilder.withLongOpt("res-name")		
		OptionBuilder.withDescription("Name of the resource, eg. error_msg; will use the error_msg_de_DE.properties")
		OptionBuilder.withValueSeparator('=')
		OptionBuilder.hasArg(true)		
		options.addOption(OptionBuilder.create("R"))		
				
		var  translate = false;
		var path = "c:/";
		var srcLang = "de_DE";
		var targetLang = "en_US";
		var resource = "resources";
				
		try {
			var line: CommandLine = parser.parse(options, args);
			var ok = true;
			
			if(line.hasOption("S")) srcLang = line.getOptionValue( "S" );		    
			if(line.hasOption("D")) path = line.getOptionValue( "D" ) + "/";		    
			if(line.hasOption( "T" )) targetLang = line.getOptionValue( "T" );
			
		  if( line.hasOption("R")) {
		    resource = line.getOptionValue("R");
		  } else {
				ok = false;
			}

			if(line.hasOption("X")) translate = true;
			else if (line.hasOption("F")) translate = false;		
			
			if(line.hasOption("X") && line.hasOption("F")) ok = false;			
			if (!ok) {
				var formatter  = new HelpFormatter();
				formatter.printHelp( "Translater", options );
				System.exit(10);
			}						
		} catch {
			case pe: ParseException => {
				pe.printStackTrace();
				var formatter = new HelpFormatter();
				formatter.printHelp( "Translater", options );
				System.exit(11);
			}
			
			case e:Exception => {
				println("This exception is not handled:" + e.printStackTrace())
			}
		}//end of try
		
		var langs  = targetLang.split(",");
		var srcFileName    = path + resource + "_" + srcLang    + ".properties";
		var targetFileName = path + resource + "_" + targetLang + ".properties";
		var xlsFileName    = path + resource + "_" + targetLang + ".xls";
		
		println("Using Translater with:");
		println("  SourceFile  : " + srcFileName);
		println("  TargetFile  : " + targetFileName);
		println("  XLS-File    : " + xlsFileName);
		
		var strAppender = ""
		if(translate) strAppender = " from Properties to xls" else strAppender = "from XLS to Properties"		
		println("  Direction   : " + strAppender);
		
		/* Print the languages */
		if (langs.length > 1) {
			for (l <- langs) { println("Language: " + l) }
		}
		
		/* Set path and resource, resource like common/reports */
		Translater.setPath(path);
		Translater.setResource(resource);
		
		try {
			if (translate) {
				val fileDir = new File(path)
				val fileList = fileDir.list()
				// check for the source language files (language code given by -S for legacy 
				// and it is always the default one without code for the UFMPlus
				val sourceFileList = fileList.filter((f: String) => (f.endsWith("properties")) && ((f.indexOf("_") == -1) || (f.contains(srcLang))))

				for (resourceNameFull <- sourceFileList) {
				  println("FULL Resource Name: "+resourceNameFull)
				  var resourceName : String = ""
				  // to get the resource file name without locale, utf8-string and .properties-string
				  // we check for the first _ or . and do a substr until this index.
				  if ((resourceNameFull.indexOf("_") != -1 && (resourceNameFull.indexOf("_")) < resourceNameFull.indexOf("."))) 
				    resourceName=resourceNameFull.substring(0,resourceNameFull.indexOf("_")) 
				  else resourceName=resourceNameFull.substring(0,resourceNameFull.indexOf("."))
				  println("SHORTEND Resource name: "+resourceName)
				  Translater.translate(resourceName, srcLang)
				}
			} else {
				Translater.retranslate();
			}
		} catch {
			case e: RuntimeException => {			
				e.printStackTrace();
				System.exit(20);
			}
		}//end of translate check.
	}//end of main
	
	/**
	 *  To translate from property file to xls file
	 */	 
	private def translate(resource: String ,  srcLang: String ): Unit = {		
		var fwr:OutputStreamWriter = null;
		var bufWr:BufferedWriter  =  null;
		
		var targetFileName: String = "";		
		var sourceFileName: String = "";
		
		var foreignLocales = scala.collection.mutable.MutableList[String]()
		var ufmpFile : Boolean = false
		
		var wb: HSSFWorkbook = null;		
		
		var colpos: Int  = 2;
		
		val fileDir = new File(path)
		val fileList = fileDir.list()
		// get a file list of the work directory 
		// and return only those which start with the resource name and end with .properties
		val filteredFileList = fileList.filter((f: String) => (f.startsWith(resource) && f.endsWith(".properties")))
		
		for (file <- filteredFileList) { 
		  val firstIndex = file.indexOf("_")
		  val secondIndex = file.indexOf(".")
		  if (firstIndex == -1) {
		    // there is no _so it is the default resource file
		    //default language file for UFMP (equals en_US!) so set it as source file
			sourceFileName = getPath()+file
			println(sourceFileName)
			// is it a ufmp file? 
			 ufmpFile = file.contains("utf8")
		  } else {
		    // collect the target locales
		    val foreignCode = file.substring(firstIndex+1,secondIndex)
		  	foreignLocales += foreignCode
		  	// check if the language code is the source language code. If so set the sourceFileName
		  	if (foreignCode.equals(srcLang)) {
		  	  println(foreignCode)
   			 // is it a ufmp file? 
			 ufmpFile = file.contains("utf8")
			 // set sourceFileName
			 sourceFileName = getPath()+file
		  	}
		  	
		  }
		}
		
		for (loc <- foreignLocales) {
//	  		var  xlsFile = new File(xlsFileName);
		    var  xlsFile = if (ufmpFile) new File(path + resource + "_" + loc + ".utf8"+".xls") else new File(path + resource + "_" + loc + ".xls")
	  		if (xlsFile.exists()){
			try {
				var fis = new FileInputStream(xlsFile);
				wb = new HSSFWorkbook(fis);
				fis.close();
			} catch {
				case e: Exception => wb = new HSSFWorkbook()
			}			
	  		} else {
	  			wb = new HSSFWorkbook();
	  		}

		  
			targetFileName = getPath() + resource + "_" + loc.trim() + (if (ufmpFile) ".utf8" else "") +".properties";
			println(targetFileName)
			
			exportBundle(wb, resource, sourceFileName,  targetFileName, colpos.shortValue(), loc, srcLang);
//			colpos = (colpos + 1)
			
			try {
			var fos = new FileOutputStream(xlsFile);
			wb.write(fos);
			fos.flush();
			fos.close();
			} catch {
				case e: Exception => throw new RuntimeException(e);
			} 		
		}
		
		
	}//end of translate
	
	/**
	 *  To translate from xls to property file
	 */	 
	private def retranslate() : Unit = {		
		try {
			var folder = new File(Translater.getPath);			
			var files = folder.listFiles()
			var xlsFiles = files.filter((f: File) => (f.isFile && f.getName.endsWith(".xls")))
			
			xlsFiles.foreach(xlsFile => {
				println("Processing XLS File:" + xlsFile)
				var fis = new FileInputStream(xlsFile);
				var wb = new HSSFWorkbook(fis);
				println("target: "+xlsFile.getName().replace(".xls",".properties"))
				importBundle(wb,xlsFile.getName().replace(".xls",".properties"));
			})			
		} catch {
			case e: Exception => throw new RuntimeException(e);
		}
	}//end of retranslate
	
	/**
	 * To read the data from xls.
	 */
	def importBundle(wb: HSSFWorkbook, targetFileName : String): Unit = {
		var fwr:OutputStreamWriter = null;
		var bufWr:BufferedWriter  =  null;
		
		var sheet = wb.getSheetAt(0);
		var langs = getLangsFromSheet(sheet);
	
		println("Languages:" + langs)
		
		var count = 1
		var tarFileNames = new ListBuffer[String]
		var tarProperties  = new ListBuffer[OrderedProps] 
		for(entry <- langs) {
			println("Entry:" + entry)
			var fullTargetFileName = getPath() + targetFileName
			tarFileNames.append(fullTargetFileName)
			
			var destFile = new File(fullTargetFileName);		
			if (!destFile.exists()) {
				if(!destFile.createNewFile())
					throw new RuntimeException("Destination File '" + fullTargetFileName + "' ist nicht vorhanden!");
			}//end of existence check.
			
			var tarProperty:OrderedProps = null;		
			try {
				tarProperty = new OrderedProps();
				var fis = new FileInputStream(destFile);
				tarProperty.load(fis); 
				
				tarProperties.append(tarProperty)
			} catch {
				case e: Exception => throw new RuntimeException(e);
			} 			
		}//end of for
		
		println("File Names:" + tarFileNames)
		println("Property Size:" + tarProperties.size)

		for(i <- 1 until sheet.getPhysicalNumberOfRows()) {		
			var row = sheet.getRow(i);			
			//key
			var cellKey = row.getCell(0.shortValue());
			
			for(jAt <- 1 until (tarProperties.size + 1)) {
				var cellForeign = row.getCell(jAt.shortValue());	
				if (cellKey == null) {
					println("Schlüssel ist null - "  + cellForeign);				
				} else {
					var property = tarProperties(jAt - 1)
					if(cellForeign != null) {
						property.put(cellKey.toString(), cellForeign.toString())
					} else {
						println("Deutsche Resource zu " + cellKey + " ist nicht vorhanden!");
					}
				}				
			}//end of properties loop						
		}//end of xls file reading
		
		try {									
			for(iAt <- 1 until tarProperties.size) {
				fwr   = new OutputStreamWriter(new FileOutputStream(tarFileNames(iAt)), "utf-8");
				bufWr = new BufferedWriter(fwr );
			    bufWr.write("#Generated by Translater: [Datum]")
			   // bufWr.write("#"+new Date().toString)
			    val  p = tarProperties(iAt).names
			    val plen = p.length
			    for(jAt <- 0 until plen) {
					bufWr.newLine()
					if (tarProperties(iAt).get(p.get(jAt)) == null ||tarProperties(iAt).get(p.get(jAt)).equals("")) {
						// no foreign language maintained. 
						// Thus take the source language (should normally be english )
						// This way the key is available and at least filled with the english term
					    bufWr.write(p.get(jAt)+"="+tarProperties(iAt-1).get(p.get(jAt)))
					} else {
						bufWr.write(p.get(jAt)+"="+tarProperties(iAt).get(p.get(jAt)))				  
					}
			    }
				/* Target file creation */

				bufWr.flush();
				bufWr.close();
			}//end of destination file creation							
		} catch {
			case e: Exception => throw new RuntimeException(e);
		}//end of try.		
	}//end of importBundle
		
	/**
	 * To write the data to an xls file
	 */
	private def exportBundle(wb: HSSFWorkbook, sheetName: String, srcFileName: String, targetFileName: String, targetCol: Short, foreignLocale: String, srcLang: String): Unit = {		
		var srcFile = new File(srcFileName);
		var destFile = new File(targetFileName);
		
		if (!srcFile.exists()){
			throw new RuntimeException("Source File '"+srcFileName+"' ist nicht vorhanden!");
		}
		
		var targetExist = (destFile.exists());
		var sheet: HSSFSheet = null;
		
		sheet = wb.getSheet("ErrorMsg");
		if (sheet == null){
			sheet = wb.createSheet("ErrorMsg");
		}
		
		var m = getLangsFromSheet(sheet);
		var row = sheet.createRow(0);
		
		var wrappedStyle = wb.createCellStyle();
		wrappedStyle.setWrapText(true);
		var headerStyle = wb.createCellStyle();
		headerStyle.setAlignment(CellStyle.ALIGN_CENTER);
		headerStyle.setBorderBottom(CellStyle.BORDER_MEDIUM);
		
		var cn:Short = 0;		
		var cell = row.createCell(cn);
		
		cell.setCellValue( new HSSFRichTextString("Key (nicht ändern)"));
		cell.setCellStyle(headerStyle);
		
		cn = (cn + 1).shortValue() 
		cell = row.createCell(cn);
		
		cell.setCellValue( new HSSFRichTextString(srcLang));
		cell.setCellStyle(headerStyle);
		
		cell = row.createCell(targetCol);
		
		cell.setCellValue( new HSSFRichTextString(foreignLocale));
		cell.setCellStyle(headerStyle);
		
		sheet.setColumnWidth(0.shortValue(), 20000.shortValue());
		sheet.setColumnWidth(1.shortValue(), 40000.shortValue());
		sheet.setColumnWidth(targetCol, 40000.shortValue());
		sheet.createFreezePane(1, 1);
		
		var p = new OrderedProps();
		var targetProps:OrderedProps = null;
		if (targetExist) {
			try {
				targetProps = new OrderedProps();
				var fis = new InputStreamReader(new FileInputStream(destFile), "utf-8");
				targetProps.load(fis);
			} catch {
				case e: Exception => throw new RuntimeException(e);
			}		
		}		
		
		try {			
			var fre   = new InputStreamReader(new FileInputStream(srcFile), "utf-8");
		  var bufWr = new BufferedReader(fre );
		  p.load(fre)
		} catch {
			case e: Exception => throw new RuntimeException(e);
		}		 
		
		var s = p.entrySet()
		var rownum = 1;
		for ( entry <- s) {
			// find or create row
			try {
				row = findRowByKey(sheet, entry.getKey().asInstanceOf[String]);
			} catch {
				case e: Exception => { row =  sheet.createRow(sheet.getLastRowNum() + 1 ) }
			}
			
			// Write Key
			cn = 0;			
			cell = row.createCell(cn);			
			cell.setCellValue( new HSSFRichTextString(entry.getKey().asInstanceOf[String]));
			
			// Write German
			cn = (cn + 1).toShort;			
			cell = row.createCell(cn);			
			cell.setCellValue( new HSSFRichTextString(entry.getValue().asInstanceOf[String]));
			cell.setCellStyle(wrappedStyle);
			
			// Write foreign lang 
			if ( targetExist ){				
				var value = targetProps.get(entry.getKey()).asInstanceOf[String]				
				cn = targetCol;
				cell = row.createCell(cn);
				
				cell.setCellValue( new HSSFRichTextString(value));
//				println(entry.getValue().asInstanceOf[String].equals(value))
//				println("value'"+value+"'")
//				println(value.equals(""))
				if (value == null || value.equals("") || (entry.getValue().asInstanceOf[String].equals(value))) {
				  var fs = wb.createCellStyle();
				  fs.setFillForegroundColor(HSSFColor.YELLOW.index);
				  fs.setFillPattern(PatternFormatting.SOLID_FOREGROUND);
//				  .setFillBackgroundColor(HSSFColor.AQUA.index)
					cell.setCellStyle(fs);
				} else {
					cell.setCellStyle(wrappedStyle);
				}
			}			
			rownum = (rownum + 1);			
		}//end of for
	}//end of exportBundle
		
	/**
	 * To get the excel row by giving the key.
	 */
	private  def findRowByKey(sheet: HSSFSheet , key: String ):HSSFRow = {
		var rows = sheet.getPhysicalNumberOfRows();
		var row: HSSFRow = null;
		for (i <- 0 until rows) {
			row = sheet.getRow(i);
			var cell = row.getCell(0.shortValue());  
			if (key.trim().equalsIgnoreCase(cell.toString().trim())) {
				return row;
			}
		}
		throw new Exception("Key not found");
	}//end of findRowByKey	
	
	/**
	 * To get the languages from the given sheet.
	 */
	private def getLangsFromSheet(sheet: HSSFSheet ): ListBuffer[String] = {
		var result = new ListBuffer[String]();		
		var row = sheet.getRow(0);
		if (row != null) {								
			for (i <- 1 until row.getPhysicalNumberOfCells()) {			
				result.append(row.getCell(i.shortValue()).toString().trim());
			}
		}//end of null check.
		
		return result;
	}//end of getLangsFromSheet

	/** To get the defined path */
	def getPath():  String = {
		path
	}

	/** To set the path */
	def setPath(path: String):Unit = {
		this.path = path
	}

	/** To get the defined resource */
	def getResource():String = {
		resource;
	}

	/** To set the resource */
	def setResource(resource: String):Unit = {
		this.resource = resource;
	}
} //end of class.


class OrderedProps extends Properties {
  var names: scala.collection.mutable.ListBuffer[java.lang.Object] = scala.collection.mutable.ListBuffer()
  //     def getNames() = scala.collection.mutable.ListBuffer{
  //	   names.clone()
  //	 }

  override def remove(k: java.lang.Object) = {
    names -= k
    super.remove(k)
  }

  override def put(k: java.lang.Object, v: java.lang.Object) = {
    //  println("putting "+k)

    names -= k
    names += k
    //  println(names)
    super.put(k, v)

  }

}
