package de.mgi.mms.ufm2.reporting.core;

import java.io.FileNotFoundException;
import java.io.IOException;
import java.io.OutputStream;
import java.text.DecimalFormat;
import java.util.HashMap;
import java.util.Hashtable;
import java.util.List;
import java.util.Locale;
import java.util.Map;

import org.apache.poi.hssf.usermodel.HSSFCell;
import org.apache.poi.hssf.usermodel.HSSFCellStyle;
import org.apache.poi.hssf.usermodel.HSSFDataFormat;
import org.apache.poi.hssf.usermodel.HSSFFont;
import org.apache.poi.hssf.usermodel.HSSFPrintSetup;
import org.apache.poi.hssf.usermodel.HSSFRow;
import org.apache.poi.hssf.usermodel.HSSFSheet;
import org.apache.poi.hssf.usermodel.HSSFWorkbook;
import org.apache.poi.ss.usermodel.IndexedColors;
import org.apache.poi.ss.util.CellRangeAddress;

import com.itextpdf.text.pdf.PdfWriter;

import de.mgi.mms.ufm2.reporting.ColumnValue;
import de.mgi.mms.ufm2.reporting.Footer;
import de.mgi.mms.ufm2.reporting.Report;
import de.mgi.mms.ufm2.reporting.ReportBase;
import de.mgi.mms.ufm2.reporting.Style;
import de.mgi.mms.ufm2.reporting.Column;
import de.mgi.mms.ufm2.reporting.Head;
import de.mgi.mms.ufm2.reporting.HeaderColumn;
import de.mgi.mms.ufm2.reporting.HeaderRow;
import de.mgi.mms.ufm2.reporting.OrientationType;


/**
 * Generates Excel-Sheet based on a DataModelReflector instance. Result is written
 * to passed outputStream.
 * 
 * @author apicht, dcaumanns, hkalk
 *
 */
class ExcelGenerator {
	
	private static Map<Integer, Integer[]> headerPosition = new HashMap<Integer, Integer[]>();
	private static DecimalFormat decimalFormat = new DecimalFormat("#,##0.00");

	static {
		headerPosition.put(PdfWriter.RUN_DIRECTION_LTR, new Integer[]{0,4,7,10});
		headerPosition.put(PdfWriter.RUN_DIRECTION_RTL, new Integer[]{10,7,4,0});
	}
	
	private static PropertyResolver propertyResolver;
	
    /**
     * Erstellt ein XLS anhand einer {@link DataModelReflector}-Liste. Die Ausgabe erfolgt im {@link OutputStream}. 
     * Der {@link ReportGenerator} genearator liefert die Key/Value-Paare fuer Kopfzeile und Daten
     * 
     * @param dataModelReflectors
     * @param outputStream
     * @param generator
     * @throws IOException
     * @throws ReportException
     */
    public static void generateMultiDocument (
            List<DataModelReflector<?>> dataModelReflectors, 
            OutputStream outputStream, ReportGenerator generator) throws IOException, ReportException {

	    if (dataModelReflectors == null || dataModelReflectors.size() == 0 ){
	        throw new ReportException("No DataModelReflectors defined!");
	    }
	    HSSFWorkbook workbook = new HSSFWorkbook();
		HSSFSheet sheet = workbook.createSheet("UFM");
		
		// Irgendein DataModereflector enthaelt das ReportBase
		ReportBase reportBase = dataModelReflectors.get(0).getBase();
		
		Map<String, HSSFCellStyle> styles = initWorksheet(sheet, reportBase, workbook);
		
	    // Problem bei mehreren Modellen kann nur eines sein, das die Spaltenbreite bestimmt. Hier nehme ich das erste an.
		if (ReportHelper.isMultiReport(reportBase)) {
	        float[] columnWidths = ReportHelper.getColwidth( reportBase ); 
	        for (int i=0; i < columnWidths.length; i++) {
	            sheet.setColumnWidth(i, (int)reportBase.getDefaultColumnWidth());
	        }
	    }
	    else {
	        float[] columnWidths = ReportHelper.getColwidth( reportBase ); 
	        for (int i=0; i < columnWidths.length; i++) {
	            sheet.setColumnWidth(i, (int)columnWidths[i]);
	        }
	    }
	    DataModelReflector<?>[] dataModelReflectorArray = new DataModelReflector[dataModelReflectors.size()];
	    dataModelReflectorArray = dataModelReflectors.toArray(dataModelReflectorArray);
	    int rowIndex = 0;
	    int dataModelNumber = 1;
	    
	    for (DataModelReflector<?> dataModelReflector : dataModelReflectorArray) {
	    	rowIndex = generateReport(dataModelReflector, sheet, styles, rowIndex, generator, dataModelNumber);
	    	dataModelNumber++;
		}
	    // output to stream
		workbook.write(outputStream);
    }
	
	
	/**
	 * Generates an Excel-Sheet.
	 * 
	 * @param dataModelReflector representing table content
	 * @param outputStream result destination
	 * @throws IOException
	 * @throws ReportException 
	 */
	public static void generate( DataModelReflector<?> dataModelReflector, OutputStream outputStream, ReportGenerator generator) throws IOException, ReportException {
		
		HSSFWorkbook workbook = new HSSFWorkbook();
		HSSFSheet sheet = workbook.createSheet("UFM");
		
		// create Headings
		String[] headingList = dataModelReflector.getHeadingList();
		Map<String, HSSFCellStyle> styles = initWorksheet(sheet, dataModelReflector.getBase(), workbook);
		
		// Wenn RTL schreibweise, dann muessen die Headings gedreht werden
		if (PdfGenerator.getRunDirection() == PdfWriter.RUN_DIRECTION_RTL){
			ReportHelper.reverse(headingList);
		}
		
		// aktuelle Zeile in bearbeitung merken
		int rowIndex = 0;
		generateReport(dataModelReflector, sheet, styles, rowIndex, generator, 1);
		
		// output to stream
		workbook.write(outputStream);
	}

	/*
	 * Hinzufuegen eines Style aus Styleliste <code>styles</code> zu einer Zelle.
	 * 	
	 */
	private static void addCellStyle(HSSFCell cell, ColumnValue colVal, Map<String, HSSFCellStyle> styles){
		addCellStyle(cell, colVal, styles, Constants.REPORT_STYLE_NORMAL);
	}
	
	/*
	 * Hinzufuegen eines Style aus Styleliste <code>styles</code> zu einer Zelle.
	 */
	private static void addCellStyle(HSSFCell cell, ColumnValue colVal, Map<String, HSSFCellStyle> styles, String defaultStyleName ){
		if (colVal != null && colVal.getStyleName() != null && colVal.getStyleName().length() > 1 && cell != null) {
		
			HSSFCellStyle style = styles.get(colVal.getStyleName());
			
			if (style != null) {
				cell.setCellStyle(style);
			}
			//cell.getRow().setHeightInPoints(cell.getCellStyle().getFont(cell.getRow().getSheet().getWorkbook()).getFontHeightInPoints()+2);
		}
		else {
			//HSSFCellStyle style = styles.get(defaultStyleName);
		}
	}
	
	/*
	 * Hinzufuegen eines Data Format Patterns zu einem Style, dadurch Setzen des Cell Number Formats.
	 */
	private static void addDataFormat(HSSFWorkbook workbook, HSSFCellStyle style, String pattern) {
		if (pattern != null && style != null) {
			HSSFDataFormat dataFormat = workbook.createDataFormat();
			style.setDataFormat(dataFormat.getFormat(pattern));
		}
	}
	
	/*
	 * Hinzufuegen einer Hintergrundfarbe zu einem Style
	 */
	private static void addBackgroundColor(HSSFCellStyle styleHSSF, Style style) {
		if (styleHSSF != null && style != null) {
			styleHSSF.setFillPattern(HSSFCellStyle.SOLID_FOREGROUND);
			
			switch (style.getBgColor()) {
			case GREEN:
				styleHSSF.setFillForegroundColor(IndexedColors.GREEN.getIndex());
				break;
			case RED:
				styleHSSF.setFillForegroundColor(IndexedColors.RED.getIndex());
				break;	
			case BLUE:
				styleHSSF.setFillForegroundColor(IndexedColors.BLUE.getIndex());
				break;
			case ORANGE:
				styleHSSF.setFillForegroundColor(IndexedColors.ORANGE.getIndex());
				break;
			case GREY:
				styleHSSF.setFillForegroundColor(IndexedColors.GREY_40_PERCENT.getIndex());
				break;
			case PINK:
				styleHSSF.setFillForegroundColor(IndexedColors.PINK.getIndex());
				break;
			case YELLOW:
				styleHSSF.setFillForegroundColor(IndexedColors.YELLOW.getIndex());
				break;
			case BROWN:
				styleHSSF.setFillForegroundColor(IndexedColors.BROWN.getIndex());
				break;
			case VIOLET:
				styleHSSF.setFillForegroundColor(IndexedColors.VIOLET.getIndex());
				break;
			default:
				styleHSSF.setFillForegroundColor(IndexedColors.WHITE.getIndex());
				break;
			}
		}
	}

	/*
	 * Erstellen eines Reports 
	 *  
	 * @param dataModelReflector
	 * @param sheet
	 * @param styles
	 * @param rowIndex
	 * @param generator
	 * @return
	 * @throws ReportException
	 */
	private static int generateReport(
			DataModelReflector<?> dataModelReflector, HSSFSheet sheet,
			Map<String, HSSFCellStyle> styles, int rowIndex, ReportGenerator generator, int dataModelNumber) throws ReportException {
		// hole den definierten Report  
		dataModelReflector.init();
        Report report = dataModelReflector.getReport();
        // ===========================================================================
        // Generiere Kopfdaten
        //
        boolean headProcessing = true;
        
        if (generator.hasListener()) {
        	XlsReportEvent event = new XlsReportEvent();
        	event.base = generator.getBase();
        	event.report = report;
        	event.currentModel = dataModelReflector;
	        event.reportType = ReportType.XLS;
	        event.setRowIndex(rowIndex);
	        event.sheet = sheet;
	        event.styles = styles;
	        generator.fireBeforeHeadReportEvent(event);
	        
	        if (event.isSkipProcessing()) {
	        	headProcessing = false;
	        }
        }
        
        if (headProcessing) {
	        rowIndex = headProcessing(dataModelReflector, sheet, styles,
					rowIndex, report, dataModelNumber);
        }
        // 
        // Fertig mit Kopfdaten
        // ===========================================================================
        
        
        // ===========================================================================
        // Headings fuer die Tabelle erstellen 
        //
        // Bei dynamischen Spalten koennen zusaetzl. Header notwendig sein
        rowIndex = contentDynHeadingProcessing(dataModelReflector, sheet, styles, rowIndex,
				generator, report);
        
        rowIndex = contentHeadingProcessing(dataModelReflector, sheet, styles, rowIndex,
				generator, report);
        
        if (report.getAdditionalLanguage() != null) {
        	List<String> additionalLanguages = report.getAdditionalLanguage();
        	
        	for (String locale : additionalLanguages) {
        		rowIndex++;
        		rowIndex = contentHeadingProcessing(dataModelReflector, sheet, styles, rowIndex, generator, report, locale);
			}
        }
        
		//
		// Fertig Headings 
		// ===========================================================================
		
		// ===========================================================================
        // Zeilen erstellen
		//
		rowIndex = contentProcessing(generator, dataModelReflector, sheet, styles,
				rowIndex);
		//
		// Fertig Zeilen 
		// ===========================================================================
		
		// ===========================================================================
        // Footer erstellen
		//
		Footer footer = report.getFooter();
		
		if (footer != null) {
			rowIndex = footerProcessing(dataModelReflector, sheet, styles,
					rowIndex, footer);
		}
		//
		// Fertig Footer 
		// ===========================================================================
		
		return rowIndex;
	}

	/*
	 * 
	 */
	private static int contentDynHeadingProcessing(
			DataModelReflector<?> dataModelReflector, HSSFSheet sheet,
			Map<String, HSSFCellStyle> styles, int rowIndex,
			ReportGenerator generator, Report currentReport) {
		
		int columnIndex = 0;
		int tmpColumnIndex = 0;
		
		List<Column> clist = dataModelReflector.getDynamicHeaderColumns();
		HSSFRow row = null;
		
		if (clist!= null && clist.size() > 0) {
			row = sheet.createRow(rowIndex);
			columnIndex = clist.get(0).getNumber()-1;
			tmpColumnIndex = clist.get(0).getNumber()-1;
		}
		int i = 0;
		
		//calculate dynamic index with consideration of hidden columns
		for (Column col : dataModelReflector.getColumns()) {
			if (columnHidden(generator, col) && i < tmpColumnIndex){
				if (col.getColspan() > 1)
					columnIndex-=col.getColspan();
				else
					columnIndex-=1;
			}
			i++;
		}
		if (columnIndex < 0)
			columnIndex = 0;
		
		for (Column column : clist) {
			HSSFCell cell = row.createCell(columnIndex);
			addCellStyle(cell, column.getHeaderOrigin(), styles, Constants.REPORT_STYLE_BOLDER_COL_HEADER);
			createColSpan(sheet, columnIndex, row, column.getColspan(), column.getHeaderOrigin(), styles);
			cell.setCellValue(column.getHeaderOrigin().getValue());
			columnIndex+=column.getColspan();
		}
		return ++rowIndex;
	}

	/*
	 * 
	 */
	private static int contentHeadingProcessing(
			DataModelReflector<?> dataModelReflector, HSSFSheet sheet,
			Map<String, HSSFCellStyle> styles, int rowIndex,
			ReportGenerator generator, Report currentReport) {
		int columnIndex = 0;
		HSSFRow row = sheet.createRow(rowIndex);
		row = sheet.createRow(rowIndex);
		
		for (Column col : dataModelReflector.getColumns()) {
			if (columnHidden(generator, col)){
				continue;
			}
			HSSFCell cell = row.createCell(columnIndex);
            addCellStyle(cell, col.getHeaderOrigin(), styles, Constants.REPORT_STYLE_BOLDER_COL_HEADER);
            
            // Ueberspannte Zellen generieren
            if (col.getColspan() > 1 ){
                int colSpan = col.getColspan();
                createColSpan(sheet, row, col, columnIndex, col.getHeaderOrigin(), styles);
                columnIndex+=colSpan-1;
            }
            cell.setCellValue(dataModelReflector.getHeadingText(col));
            
            //set the width of current column
            sheet.setColumnWidth(columnIndex, (int)col.getWidth());
            
            columnIndex++;
        }
		return rowIndex;
	}
	
	/*
	 * 
	 */
	private static int contentHeadingProcessing(
			DataModelReflector<?> dataModelReflector, HSSFSheet sheet,
			Map<String, HSSFCellStyle> styles, int rowIndex,
			ReportGenerator generator, Report currentReport, String locale) {
		int columnIndex;
		HSSFRow row = sheet.createRow(rowIndex);
        columnIndex = 0;
		row = sheet.createRow(rowIndex);
		
		for (Column col : dataModelReflector.getColumns()) {
			if (columnHidden(generator, col)){
				continue;
			}
			HSSFCell cell = row.createCell(columnIndex);
            addCellStyle(cell, col.getHeaderOrigin(), styles, Constants.REPORT_STYLE_BOLDER_COL_HEADER);
            
            // Ueberspannte Zellen generieren
            if (col.getColspan() > 1 ){
                int colSpan = col.getColspan();
                createColSpan(sheet, row, col, columnIndex, col.getHeaderOrigin(), styles);
                columnIndex+=colSpan-1;
            }
            String key = col.getHeaderOrigin().getValue();
            Locale loc = new Locale(locale);
            cell.setCellValue(generator.get(key, loc));
            
            //set the width of current column
            sheet.setColumnWidth(columnIndex, (int)col.getWidth());
            
            columnIndex++;
        }
		return rowIndex;
	}

	/*
	 * 
	 */
	private static int footerProcessing(
			DataModelReflector<?> dataModelReflector, HSSFSheet sheet,
			Map<String, HSSFCellStyle> styles, int rowIndex, Footer footer) {
		rowIndex+=footer.getLinesBefore();
		List<HeaderRow> headerRows = footer.getRow();
		
		for (HeaderRow headerRow : headerRows) {
		    HSSFRow row = sheet.createRow(rowIndex);
		    List<HeaderColumn> headerCols = headerRow.getColumn();
		    
		    for (HeaderColumn column : headerCols) {
		        int colIx = column.getNumber().shortValue();
		        HSSFCell cell = row.createCell(colIx);
		        //Ueberspannte Zellen generieren
		        createColSpan(sheet, row, column, colIx, column.getHeaderOrigin(), styles);
		        
		        if (column.getImage() != null) {
		        	AddDimensionedImage img = new AddDimensionedImage();
		        	
		        	try {
						img.addImageToSheet(colIx, row.getRowNum(), sheet, column.getImage().getValue(), 50, 20, AddDimensionedImage.EXPAND_ROW);
					} catch (FileNotFoundException e) {
						e.printStackTrace();
					} catch (IllegalArgumentException e) {
						e.printStackTrace();
					} catch (IOException e) {
						e.printStackTrace();
					}
		        }
		        else {
		        	addCellStyle(cell, column.getHeaderOrigin(), styles, Constants.REPORT_STYLE_BOLDER_COL_HEADER);
		        	HSSFCellStyle cs = cell.getCellStyle();
		        	cs.setWrapText(column.isWordWrap());
		        	String formattedValue = getFormattedHeaderCellValue(dataModelReflector, column);
		        	cell.setCellValue(formattedValue);
		        }
		    }
		    rowIndex++;
		}
		rowIndex+=footer.getLinesAfter();
		return rowIndex;
	}

	private static boolean columnHidden(ReportGenerator generator, Column col) {
		if (col.getHiddenProperty() != null && !"FALSE".equalsIgnoreCase(col.getHiddenProperty())) {
			String hiddenString  = generator.get(col.getHiddenProperty());
			
			return (!"TRUE".equalsIgnoreCase(hiddenString));
		}
		else {
			return false;
		}
	}

	/*
	 * Header erstellen
	 * 
	 */
	private static int headProcessing(DataModelReflector<?> dataModelReflector,
			HSSFSheet sheet, Map<String, HSSFCellStyle> styles, int rowIndex,
			Report report, int dataModelNumber) {
		Head head = report.getHead();
		rowIndex+=head.getLinesBefore();
		List<HeaderRow> headerRows = head.getRow();
		
		for (HeaderRow headerRow : headerRows) {
			if ((dataModelNumber == 1 && headerRow.isOnlyOnFirstPage())
					|| !headerRow.isOnlyOnFirstPage()) {
			    HSSFRow row = sheet.createRow(rowIndex);
			    List<HeaderColumn> headerCols = headerRow.getColumn();
			    
			    for (HeaderColumn column : headerCols) {
			        int colIx = column.getNumber().shortValue();
			        HSSFCell cell = row.createCell(colIx);
			        // Ueberspannte Zellen generieren
			        createColSpan(sheet, row, column, colIx, column.getHeaderOrigin(), styles);
			        
			        // TODO: Das funktioniert noch nicht so richtig!!
			        if (column.getImage() != null){
			        	AddDimensionedImage img = new AddDimensionedImage();
			        	
			        	try {
							img.addImageToSheet(colIx, row.getRowNum(), sheet, column.getImage().getValue(), 50, 20, AddDimensionedImage.EXPAND_ROW);
						} catch (FileNotFoundException e) {
							
						} catch (IllegalArgumentException e) {
							e.printStackTrace();
						} catch (IOException e) {
							e.printStackTrace();
						}
			        }
			        else {
			        	addCellStyle(cell, column.getHeaderOrigin(), styles, Constants.REPORT_STYLE_BOLDER_COL_HEADER);
			        	HSSFCellStyle cs = cell.getCellStyle();
			        	cs.setWrapText(column.isWordWrap());
			        	String formattedValue = getFormattedHeaderCellValue(dataModelReflector, column);
			        	cell.setCellValue(formattedValue);
			        }
			        
			    }
			    rowIndex++;
			}
		}
		rowIndex+=head.getLinesAfter();
		
		return rowIndex;
	}

	/*
	 * Erstellt den Inhalt der Tabelle
	 */
	private static int contentProcessing(ReportGenerator generator,
			DataModelReflector<?> dataModelReflector, HSSFSheet sheet,
			Map<String, HSSFCellStyle> styles, int rowIndex) {
		int columnIndex;
		HSSFRow row;
		
		List<Hashtable<String, Object>> contentGrid = dataModelReflector.getContentHash();
		
		for (Hashtable<String, Object> contentRow : contentGrid) {
			if (PdfGenerator.getRunDirection() == PdfWriter.RUN_DIRECTION_RTL){
				//Collections.reverse( contentRow);
			}
			rowIndex++;
			row = sheet.createRow(rowIndex);
			columnIndex = 0;
			
			List<Column> cols = dataModelReflector.getColumns();
			
			for (Column column : cols) {
				if (columnHidden(generator, column)) {
					continue;
				}
				HSSFCell cell = row.createCell(columnIndex);
				addCellStyle(cell, column.getDataOrigin(), styles, Constants.REPORT_STYLE_NORMAL);
				HSSFCellStyle cs = cell.getCellStyle();
	        	cs.setWrapText(column.isWordWrap());
                String cellContent = (String)contentRow.get(column.getProperty());
				if(null != cellContent){
                	if (cellContent.length() > 20 && cellContent.length() < 30) {
                		row.setHeightInPoints((2 * sheet.getDefaultRowHeightInPoints()));
                		
                	} else if (cellContent.length() > 30 && cellContent.length() < 50) {
                		row.setHeightInPoints((3 * sheet.getDefaultRowHeightInPoints()));
                		
                	} else if (cellContent.length() > 50){
                		row.setHeightInPoints((4 * sheet.getDefaultRowHeightInPoints()));
                	}
                }
                
                if (column.getColspan() > 1 ){
                    int colSpan = column.getColspan();
                    createColSpan(sheet, columnIndex,row, colSpan, column.getDataOrigin(), styles);
                    columnIndex+=colSpan-1;
                }
                if (cellContent != null) {
                	writeToCell(cell, cellContent, column);
                	columnIndex++;
                }
			}
		}
		rowIndex++;
		
		return rowIndex;
	}

	private static void createColSpan(HSSFSheet sheet, int columnIndex,
			HSSFRow row, int colSpan, ColumnValue colVal, Map<String, HSSFCellStyle> styles) {
		CellRangeAddress range = new CellRangeAddress(row.getRowNum(), row.getRowNum(), columnIndex ,columnIndex + colSpan-1);
		
		for (int i = columnIndex+1; i <= columnIndex + colSpan-1; i++) {
			if (row.getCell(i) == null) {
	    		row.createCell(i);
	    	}
			addCellStyle(row.getCell(i), colVal, styles, Constants.REPORT_STYLE_BOLDER_COL_HEADER);
		}
		sheet.addMergedRegion(range);
	}

	private static void createColSpan(HSSFSheet sheet, HSSFRow row,
			HeaderColumn column, int colIx, ColumnValue colVal, Map<String, HSSFCellStyle> styles) {
		if (column.getColspan() > 1 ) {
		    int colSpan = column.getColspan();
		    CellRangeAddress range = new CellRangeAddress(row.getRowNum(), row.getRowNum(), colIx, colIx+colSpan-1);
		    
		    for (int i = colIx+1; i <= colIx + colSpan-1; i++) {
		    	if (row.getCell(i) == null) {
		    		row.createCell(i);
		    	}
				addCellStyle(row.getCell(i), colVal, styles, Constants.REPORT_STYLE_BOLDER_COL_HEADER);
			}
            sheet.addMergedRegion(range);
		}
	}

	private static String getFormattedHeaderCellValue(
			DataModelReflector<?> dataModelReflector, HeaderColumn column) {
		return dataModelReflector.getHeadingText(column);
	}

	private static Map<String, HSSFCellStyle> initWorksheet(HSSFSheet sheet, ReportBase reportBase, HSSFWorkbook workbook) {
		
		Map<String, HSSFCellStyle> styles = new HashMap<String, HSSFCellStyle>();
		
		double cmInInch = 0.39;
		sheet.setMargin(HSSFSheet.TopMargin, cmInInch);
		sheet.setMargin(HSSFSheet.LeftMargin, cmInInch);
		sheet.setMargin(HSSFSheet.RightMargin, cmInInch);
		sheet.setMargin(HSSFSheet.BottomMargin, cmInInch);
		
		if (reportBase.getOrientation() == OrientationType.LANDSCAPE) {
            HSSFPrintSetup ps = sheet.getPrintSetup();
            sheet.setAutobreaks(true);     // sets the fit to page mode
            ps.setLandscape(true);
            ps.setFitWidth((short)1);      // page width shall be set fixed to 1 page... 
            ps.setFitHeight((short)32000); // ...but vertical several pages shall be used. 
                                           // Although 32000 pages are given as a parameter, 
                                           // only the one containing data are printed.
        }
		HSSFDataFormat format = workbook.createDataFormat();
		
		 // Erstelle Standard styles und fonts
        HSSFFont normalFont = workbook.createFont();
        normalFont.setFontHeight((short)150);
        normalFont.setFontName(HSSFFont.FONT_ARIAL);
        
        HSSFFont bolderFont = workbook.createFont();
        bolderFont.setFontHeight((short)150);
        bolderFont.setBoldweight(HSSFFont.BOLDWEIGHT_BOLD);
        
        HSSFFont biggerFont = workbook.createFont();
        biggerFont.setFontHeight((short)250);
        
        
        HSSFCellStyle normalTableDataStyle = workbook.createCellStyle();
        normalTableDataStyle.setFont(normalFont);
        normalTableDataStyle.setWrapText(true);
        styles.put(Constants.REPORT_STYLE_NORMAL, normalTableDataStyle);
        
        HSSFCellStyle bolderTableDataStyle = workbook.createCellStyle();
        bolderTableDataStyle.setFont(bolderFont);
        bolderTableDataStyle.setVerticalAlignment(HSSFCellStyle.VERTICAL_TOP);
        styles.put(Constants.REPORT_STYLE_BOLDER_TABLE, bolderTableDataStyle);

        HSSFCellStyle bolderColumnHeaderDataStyle = workbook.createCellStyle();
        bolderColumnHeaderDataStyle.setFont(bolderFont);
        bolderColumnHeaderDataStyle.setVerticalAlignment(HSSFCellStyle.VERTICAL_TOP);
        styles.put(Constants.REPORT_STYLE_BOLDER_COL_HEADER, bolderColumnHeaderDataStyle);

        HSSFCellStyle normalHeaderDataStyle = workbook.createCellStyle();
        normalHeaderDataStyle.setFont(normalFont);
        normalHeaderDataStyle.setVerticalAlignment(HSSFCellStyle.VERTICAL_TOP);
        styles.put(Constants.REPORT_STYLE_NORMAL_HEADER, normalHeaderDataStyle);
        
        HSSFCellStyle bolderHeaderDataStyle = workbook.createCellStyle();
        bolderHeaderDataStyle.setFont(bolderFont);
        bolderHeaderDataStyle.setVerticalAlignment(HSSFCellStyle.VERTICAL_TOP);
        styles.put(Constants.REPORT_STYLE_BOLDER_HEADER, bolderHeaderDataStyle);
        
        HSSFCellStyle biggerHeaderDataStyle = workbook.createCellStyle();
        biggerHeaderDataStyle.setFont(biggerFont);
        biggerHeaderDataStyle.setVerticalAlignment(HSSFCellStyle.VERTICAL_TOP);
        styles.put(Constants.REPORT_STYLE_BIGGER_HEADER, biggerHeaderDataStyle);
        
        HSSFCellStyle numberDataStyle = workbook.createCellStyle();
        numberDataStyle.setFont(normalFont);
        numberDataStyle.setAlignment(HSSFCellStyle.ALIGN_RIGHT);
        numberDataStyle.setDataFormat(format.getFormat("#,##0.00"));
        styles.put(Constants.REPORT_STYLE_NUMBER, numberDataStyle);
        
        if (reportBase.getStyleList() != null){
            List<Style> styleList = reportBase.getStyleList().getStyle();
	        
	        for (Style style : styleList) {
	        	HSSFCellStyle newStyle = workbook.createCellStyle();
	        	short NS = Short.valueOf((short)0);
	        	
	        	if (NS !=  style.getBorder()){
	        		newStyle.setBorderBottom(style.getBorder());
	        		newStyle.setBorderTop(style.getBorder());
	        		newStyle.setBorderLeft(style.getBorder());
	        		newStyle.setBorderRight(style.getBorder());
	        	}
	        	else {
	        		if (NS != style.getBorderBottom()){
	        			newStyle.setBorderBottom(style.getBorderBottom());
	        		}
	        		if (NS != style.getBorderTop()){
	        			newStyle.setBorderTop(style.getBorderTop());
	        		}
	        		if (NS !=  style.getBorderLeft()){
	        			newStyle.setBorderLeft(style.getBorderLeft());
	        		}
	        		if (NS != style.getBorderRight()){
	        			newStyle.setBorderRight(style.getBorderRight());
	        		}
	        	}
	        	
	        	switch (style.getHalign()) {
				case CENTER:
					newStyle.setAlignment(HSSFCellStyle.ALIGN_CENTER);
					break;
				case LEFT:
					newStyle.setAlignment(HSSFCellStyle.ALIGN_LEFT);
					break;	
				case RIGHT:
					newStyle.setAlignment(HSSFCellStyle.ALIGN_RIGHT);
					break;	
				default:
					break;
				}
	        	
	        	if (style.getFont() != null) {
	        		newStyle.setFont(createFont(style, workbook));
	        	}
	        	//wenn ein Format Pattern gesetzt ist (auf Style-Ebene), diese der Zelle bzw. deren Style hinzuf�gen
	        	if (style.getPattern() != null) {
	        		addDataFormat(workbook, newStyle, style.getPattern());
	        	}
	        	//background colors for cells/style
	        	if (style.getBgColor() != null) {
	        		addBackgroundColor(newStyle, style);
	        	}
	        	styles.put(style.getName(), newStyle);
	        }
		}
        return styles;
	}
	
	/*
	 * 
	 */
	private static HSSFFont createFont(Style style, HSSFWorkbook workbook){
		Style.Font sfont = style.getFont() ;
    	HSSFFont font = workbook.createFont();
        font.setFontHeight((short)250);
        font.setFontName(HSSFFont.FONT_ARIAL);
        font.setFontHeightInPoints(sfont.getPoint());
        font.setBoldweight(sfont.getBoldweightXLS());
        
        return font;
	}


	/*
	 * Schreibt in eine Zelle
	 */
	private static void writeToCell(HSSFCell cell, String cellContent, Column col) {
		if (cellContent == null) {
			cell.setCellValue("");
			cell.setCellType(HSSFCell.CELL_TYPE_STRING);
		} else {
			Double cellContentAsDouble = null;
			try {
				cellContentAsDouble = Double.parseDouble(cellContent);
			} catch (NumberFormatException nfe) {
				//Temporary fix for IM21200137
				//TODO change this
				/*try {
					cellContentAsDouble = decimalFormat.parse(cellContent).doubleValue();
				} catch (ParseException pe) {}*/
			}
			
			if (cellContentAsDouble != null) {
				cell.setCellValue(cellContentAsDouble);
				cell.setCellType(HSSFCell.CELL_TYPE_NUMERIC);
			} else {
				cell.setCellValue(cellContent);
				cell.setCellType(HSSFCell.CELL_TYPE_STRING);
			}
		}
	}
	
	/*
	 * 
	 */
    private static String get(String key){
        try {
        	if (propertyResolver == null) {
        		throw new RuntimeException("PropertyResolver not set!");
        	}
            return propertyResolver.get(key);
        } catch (Exception e) {
           throw new RuntimeException("No I18N Map available!");
        }
    }
}