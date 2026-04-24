package de.comet.translate;

import java.io.File;
import java.io.FileInputStream;

import java.io.FileOutputStream;

import java.util.HashMap;
import java.util.HashSet;
import java.util.Map;
import java.util.Properties;
import java.util.Set;
import java.util.Map.Entry;

import org.apache.commons.cli.CommandLine;
import org.apache.commons.cli.CommandLineParser;
import org.apache.commons.cli.HelpFormatter;
import org.apache.commons.cli.OptionBuilder;
import org.apache.commons.cli.Options;
import org.apache.commons.cli.ParseException;
import org.apache.commons.cli.PosixParser;
import org.apache.poi.hssf.usermodel.HSSFCell;
import org.apache.poi.hssf.usermodel.HSSFCellStyle;
import org.apache.poi.hssf.usermodel.HSSFRichTextString;
import org.apache.poi.hssf.usermodel.HSSFRow;
import org.apache.poi.hssf.usermodel.HSSFSheet;
import org.apache.poi.hssf.usermodel.HSSFWorkbook;




public class Translater {

	
	private  String path;
	private  String resource;
	
	/**
	 * @param args
	 */
	@SuppressWarnings("all")
	public static void main(String[] args) {
		//1.) properties --> Excelsheet
		//Bsp.: -X -D H:/UFM_Uebersetzungen/neu -R reports -T ru_RU -S en_US
		
		//2.) Excelsheet --> properties
		//Bsp.: (Rückübersetzung):  -F -D H:/UFM_Uebersetzungen/neu -R common -T tr_TR -S tr_TR start

		// create the command line parser
		CommandLineParser parser = new PosixParser();

		// create the Options
		Options options = new Options();
		
		options.addOption("S","source-lang",true,"Country code of the source properties; eg. de_DE Default: de_DE");
		options.addOption("T","target-lang",true,"Country code of the target properties; eg. en_US Default: en_US");
		options.addOption("D","drive",true,"Drive name; eg. c:/ Default: c:/");
		options.addOption("X","to-xls",false,"Creates a XLS-File from properties");
		options.addOption("F","to-prop",false,"Creates properties from XLS");
		
		options.addOption( OptionBuilder.withLongOpt( "res-name" )
		                                .withDescription( "Name of the resource, eg. error_msg; will use the error_msg_de_DE.properties" )
		                                .withValueSeparator( '=' )
		                                .hasArg(true)
		                                .create("R") );

		boolean translate = false;
		String path = "c:/";
		String srcLang = "de_DE";
		String targetLang = "en_US";
		String resource = "resources";
		
		
		
		try {
			CommandLine line = parser.parse(options, args);
			boolean ok = true;
			
			if( line.hasOption( "S" ) ) {
		        srcLang = line.getOptionValue( "S" );
		    }
			
			if( line.hasOption( "D" ) ) {
		        path = line.getOptionValue( "D" ) + "/";
		    }
			
			if( line.hasOption( "T" ) ) {
		        targetLang = line.getOptionValue( "T" );
		    }
			
			
			if( line.hasOption( "R" ) ) {
		        resource = line.getOptionValue( "R" );
		    }
			else {
				ok = false;
			}
			
			if ( line.hasOption("X")){
				translate = true;
			}
			else if (line.hasOption("F")){
				translate = false;
			}
			if ( line.hasOption("X") && line.hasOption("F") ){
				ok = false;
			}
			
			
			if (!ok){
				HelpFormatter formatter = new HelpFormatter();
				formatter.printHelp( "Translater", options );
				System.exit(10);
			}

			
						
		} catch (ParseException e) {
			e.printStackTrace();
			HelpFormatter formatter = new HelpFormatter();
			formatter.printHelp( "Translater", options );
			System.exit(11);
		}

		
		
		
		String[] langs = targetLang.split(",");
			
		
		
		String srcFileName = path + resource + "_" + srcLang+".properties";
		String targetFileName = path + resource + "_" + targetLang+".properties";
		String xlsFileName = path + resource + "_" + targetLang+".xls";
		
		System.out.println("Using Translater with:");
		System.out.println("  SourceFile  : "+srcFileName);
		System.out.println("  TargetFile  : "+targetFileName);
		System.out.println("  XLS-File    : "+xlsFileName);
		System.out.println("  Direction   : "+ ((translate)?"from Properties to xls":"from XLS to Properties") );
		if (langs.length > 1){
			for (String l : langs) {
				System.out.println("Language: " + l);
			}
		}
		
		Translater trans = new Translater();
		
		trans.setPath(path);
		trans.setResource(resource);
		
		try {
			if (translate) {
				trans.translate(srcFileName, xlsFileName, resource, langs, srcLang);
			}
			else {
				trans.retranslate(srcFileName, targetFileName, xlsFileName, resource);
			}
		} catch (RuntimeException e) {
			// TODO Auto-generated catch block
			e.printStackTrace();
			System.exit(20);
		}
	}
	
	
	private void translate(String srcFileName,String xlsFileName, String resource, String[] foreignLocale, String srcLang){
		
		String targetFileName;
		
		HSSFWorkbook wb;
		
		File xlsFile = new File(xlsFileName);
		if (  xlsFile.exists() ){
			try {
				FileInputStream fis = new FileInputStream(xlsFile);
				wb = new HSSFWorkbook(fis);
				fis.close();
			} catch (Exception e) {
				wb = new HSSFWorkbook();
			}
			
		}
		else {
			wb = new HSSFWorkbook();
		}
		
		short colpos = 2;
		for (String loc : foreignLocale) {
			targetFileName = getPath() + getResource() + "_" +loc.trim()+".properties";
			exportBundle(wb, resource, srcFileName,  targetFileName, colpos, loc, srcLang);
			colpos++;
		}
		
		
		
		try {
			FileOutputStream fos = new FileOutputStream(xlsFile);
			wb.write(fos);
			fos.flush();
			fos.close();
		} catch (Exception e) {
			throw new RuntimeException(e);
		} 
		
	}
	
	private void retranslate(String srcFileName,String targetFileName,String xlsFileName, String resource){
		
		try {
			FileInputStream fis = new FileInputStream(xlsFileName);
			HSSFWorkbook wb = new HSSFWorkbook(fis);
			importBundle(wb, resource, srcFileName, targetFileName);
		} catch (Exception e) {
			throw new RuntimeException(e);
		}
		
		
	}
	
	private void importBundle(HSSFWorkbook wb, String sheetName, String srcFileName, String targetFileName){
		File srcFile = new File(srcFileName);
		if (!srcFile.exists()){
			throw new RuntimeException("Source File '"+srcFileName+"' ist nicht vorhanden!");
		}
		
		
		HSSFSheet sheet = wb.getSheet("ErrorMsg");
		Map<String, Short> langs = getLangsFromSheet(sheet);
		
		Set<Entry<String, Short>> entries = langs.entrySet();
		
		for (Entry<String, Short> entry : entries) {
			targetFileName = getPath() + getResource() + "_" +entry.getKey().trim()+".properties";
		}
		
		File destFile = new File(targetFileName);
		if (!destFile.exists()){
			throw new RuntimeException("Destination File '"+targetFileName+"' ist nicht vorhanden!");
		}

		Properties targetProps = null;
		
		Properties sourceProps = null;
		
		try {
			targetProps = new Properties();
			FileInputStream fis = new FileInputStream(destFile);
			targetProps.load(fis); 
		} catch (Exception e1) {
			throw new RuntimeException(e1);
		}
		
		
		try {
			sourceProps = new Properties();
			FileInputStream fis = new FileInputStream(srcFile);
			sourceProps.load(fis); 
		} catch (Exception e1) {
			throw new RuntimeException(e1);
		}

		for (int i=1; i < sheet.getPhysicalNumberOfRows(); i++){
			HSSFRow row = sheet.getRow(i);
			
			// key
			HSSFCell cellKey = row.getCell((short)0);
			
			// Deutsch
			HSSFCell cellGerman = row.getCell((short)1);
			
			// Fremd
			HSSFCell cellForeign = row.getCell((short)2);
			
			if (cellKey == null){
				System.out.println("Schlüssel ist null - " 
						+(cellGerman!=null?cellGerman.toString():" Kein deutscher Wert")
						+ " - "
						+(cellForeign!=null?cellForeign.toString():" Kein übersetzter Wert"));
				continue;
			}
			
			if ( cellGerman != null ){
				exchangeInResource(sourceProps, cellKey.toString(), cellGerman.toString());
			}
			else {
				System.out.println("Deutsche Resource zu " + cellKey + " ist nicht vorhanden!");
			}
			
			if ( cellForeign != null ){
				exchangeInResource(targetProps, cellKey.toString(), cellForeign.toString());
			}
			else {
				System.out.println("Fremd Resource zu " + cellKey + " ist nicht vorhanden!");
			}
		}
		
		try {
			FileOutputStream fosTarget = new FileOutputStream(targetFileName);
			targetProps.store(fosTarget, "Generated by Translater: [Datum]");
			fosTarget.flush();
			fosTarget.close();
			
			FileOutputStream fosSource = new FileOutputStream(srcFileName);
			sourceProps.store(fosSource, "Generated by Translater: [Datum]");
			fosTarget.flush();
			fosTarget.close();
			
		} catch (Exception e) {
			throw new RuntimeException(e);
		}
		
		
	}
	
	
	private void exchangeInResource(Properties res, String key, String value){
		res.put(key, value);
	}
	
	
	private void exportBundle(HSSFWorkbook wb, String shhetName, String srcFileName, String targetFileName, short targetCol, String foreignLocale, String srcLang ){
		
		File srcFile = new File(srcFileName);
		
		File destFile = new File(targetFileName);
		
		
		if (!srcFile.exists()){
			throw new RuntimeException("Source File '"+srcFileName+"' ist nicht vorhanden!");
		}
		
		boolean targetExist = (destFile.exists());
		HSSFSheet sheet;
		
		sheet = wb.getSheet("ErrorMsg");
		if (sheet == null){
			sheet = wb.createSheet("ErrorMsg");
		}
		
		Map<String, Short> m = getLangsFromSheet(sheet);
		HSSFRow row = sheet.createRow(0);
		
		
		HSSFCellStyle wrappedStyle = wb.createCellStyle();
		wrappedStyle.setWrapText(true);
		
		
		HSSFCellStyle headerStyle = wb.createCellStyle();
		headerStyle.setAlignment(HSSFCellStyle.ALIGN_CENTER);
		headerStyle.setBorderBottom(HSSFCellStyle.BORDER_MEDIUM);
		
		
		short cn = 0;
		
		HSSFCell cell = row.createCell(cn);
		cell.setCellValue( new HSSFRichTextString("Key (nicht ändern)"));
		cell.setCellStyle(headerStyle);
		
		cn++;
		cell = row.createCell(cn);
		cell.setCellValue( new HSSFRichTextString(srcLang));
		cell.setCellStyle(headerStyle);
		
		
		cell = row.createCell(targetCol);
		cell.setCellValue( new HSSFRichTextString(foreignLocale));
		cell.setCellStyle(headerStyle);

		
		sheet.setColumnWidth((short)0, (short)20000);
		sheet.setColumnWidth((short)1, (short)40000);
		sheet.setColumnWidth(targetCol, (short)40000);
		sheet.createFreezePane(1, 1);
		
		Properties p = new Properties();
		Properties targetProps = null;
		
		if ( targetExist ){
			try {
				targetProps = new Properties();
				FileInputStream fis = new FileInputStream(destFile);
				targetProps.load(fis);
			} catch (Exception e1) {
				throw new RuntimeException(e1);
			} 
		}
		
		
		try {
			FileInputStream fis = new FileInputStream(srcFile);
			p.load(fis);
		} catch (Exception e1) {
			throw new RuntimeException(e1);
		} 
		
		
		Set<Entry<Object, Object>> s = p.entrySet();
		
		int rownum = 1;
		for (Entry<Object, Object> entry : s) {
			
			
			// find or create row
			try {
				row = findRowByKey(sheet, (String)entry.getKey());
			} catch (Exception e) {
				row =  sheet.createRow(sheet.getLastRowNum()+1);
			}
			
			
			// Write Key
			cn=0;
			cell = row.createCell(cn);
			cell.setCellValue( new HSSFRichTextString((String)entry.getKey()));
			
			// Write German
			cn++;
			
			cell = row.createCell(cn);
			cell.setCellValue( new HSSFRichTextString((String)entry.getValue()));
			cell.setCellStyle(wrappedStyle);
		
			// Write foreign lang 
			if ( targetExist ){
				String value = (String)targetProps.get(entry.getKey());
				//cn++;
				cn = targetCol;
				cell = row.createCell(cn);
				cell.setCellValue( new HSSFRichTextString(value));
				cell.setCellStyle(wrappedStyle);
			
			}
			rownum++;
		}
	}
	

	private HSSFRow findRowByKey(HSSFSheet sheet, String key) throws Exception{
		int rows = sheet.getPhysicalNumberOfRows();
		
		HSSFRow row = null; 
		
		for (int i = 0; i < rows; i++) {
			row = sheet.getRow(i);
			HSSFCell cell = row.getCell((short)0);  
			if ( key.trim().equalsIgnoreCase(cell.toString().trim())){
				return row;
			}
		}
		
		throw new Exception("Key not found");
	
	}	
	
	private Map<String, Short> getLangsFromSheet(HSSFSheet sheet){
		Map<String, Short> ret = new HashMap<String, Short>();
		
		HSSFRow row = sheet.getRow(0);
		if (row != null) {
		for (int i=2; i<row.getPhysicalNumberOfCells(); i++){
			ret.put(row.getCell((short)i).toString(), (short)i);
		}
		}
		return ret;
	}


	public String getPath() {
		return path;
	}


	public void setPath(String path) {
		this.path = path;
	}


	public String getResource() {
		return resource;
	}


	public void setResource(String resource) {
		this.resource = resource;
	}
	
}
