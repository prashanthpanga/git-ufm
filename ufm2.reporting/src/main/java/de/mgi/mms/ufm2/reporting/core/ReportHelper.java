package de.mgi.mms.ufm2.reporting.core;

import java.io.InputStream;
import java.math.BigDecimal;
import java.text.DateFormat;
import java.text.DecimalFormat;
import java.text.NumberFormat;
import java.text.ParseException;
import java.text.SimpleDateFormat;
import java.util.ArrayList;
import java.util.Collections;
import java.util.Date;
import java.util.Enumeration;
import java.util.HashMap;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.ResourceBundle;
import java.util.regex.Matcher;
import java.util.regex.Pattern;

import javax.xml.bind.JAXBException;
import javax.xml.bind.Unmarshaller;

import org.apache.commons.beanutils.PropertyUtils;
import org.apache.commons.logging.Log;
import org.apache.commons.logging.LogFactory;
import org.codehaus.jackson.map.ObjectMapper;

import com.itextpdf.text.Element;
import com.itextpdf.text.Font;
import com.itextpdf.text.Phrase;
import com.itextpdf.text.pdf.PdfPCell;
import com.itextpdf.text.pdf.PdfWriter;
import com.sun.xml.bind.v2.ContextFactory;

import de.mgi.mms.ufm2.reporting.Column;
import de.mgi.mms.ufm2.reporting.ColumnValue;
import de.mgi.mms.ufm2.reporting.Formatter;
import de.mgi.mms.ufm2.reporting.HeaderColumn;
import de.mgi.mms.ufm2.reporting.Report;
import de.mgi.mms.ufm2.reporting.ReportBase;
import de.mgi.mms.ufm2.reporting.Style;
/*import com.lowagie.text.Element;
import com.lowagie.text.Font;
import com.lowagie.text.Phrase;
import com.lowagie.text.pdf.PdfPCell;
import com.lowagie.text.pdf.PdfWriter;
*/


public class ReportHelper {

	private static final Log log = LogFactory.getLog(ReportHelper.class);
	
	/**
	 * 
	 * @param rb
	 * @return
	 */
	public static final float[] getColwidth(ReportBase rb) {

		if (rb.getReport() == null || rb.getReport().size() == 0) {
			throw new RuntimeException("No Reports defined!");
		}
		Report r = rb.getReport().get(0);
		List<Column> cl = r.getBody().getColumn();

		float[] cols = new float[cl.size()];
		int i = 0;
		
		for (Column column : cl) {
			cols[i++] = column.getWidth();
		}
		return cols;
	}
	
	
	public static final float[] getColumnWidthForHeader(Report r) throws ReportException {

		if (r == null) {
			throw new RuntimeException("No Reports defined!");
		}
		if (r.getHead().getRow().get(0) == null ) {
			throw new ReportException("No Row(s) or Column(s) in reportheader defined!");
		}
		List<HeaderColumn> cl = r.getHead().getRow().get(0).getColumn();
		float[] cols = createColumnWidthForHeaderColumns(cl);

		return cols;
	}


	public static float[] createColumnWidthForHeaderColumns(
			List<HeaderColumn> cl) {
		float[] cols = new float[cl.size()];
		int i = 0;
		
		for (HeaderColumn column : cl) {
			cols[i++] = column.getWidth();
		}
		// umrechnen auf %
		float gesamt = 0;
		
		for (float f : cols) {
			gesamt += f;
		}
		i = 0;
		
		for (float f : cols) {
			cols[i++] = (f * 100) / gesamt;
		}
		return cols;
	}

	/**
	 * 
	 * @param rb
	 * @return
	 */
	public static final int[] getColspans(ReportBase rb) {

		if (rb.getReport() == null || rb.getReport().size() == 0) {
			throw new RuntimeException("No Reports defined!");
		}
		Report r = rb.getReport().get(0);
		List<Column> cl = r.getBody().getColumn();

		int[] cols = new int[cl.size()];
		int i = 0;
		
		for (Column column : cl) {
			cols[i++] = column.getColspan();
		}
		return cols;
	}

	/**
	 * 
	 * @param rb
	 * @param reportName
	 * @return
	 */
	public static final List<String> getPropertyList(ReportBase rb,
			String reportName) {

		if (rb.getReport() == null || rb.getReport().size() == 0) {
			throw new RuntimeException("No Reports defined!");
		}
		Report r = findReportByName(rb, reportName);

		if (r == null)
			throw new RuntimeException("No Reports defined!");

		//List<Column> cl = getAllColumns(rb, reportName); // r.getBody().getColumn();
		List<String> ret = new ArrayList<String>();
		buildPropertyList(r.getBody().getColumn(), ret, null);
		
		return ret;
	}

	/**
	 * 
	 * @param rb
	 * @param reportName
	 * @return
	 */
	public static final Map<String, String> getHeaderMap(ReportBase rb,
			String reportName) {

		if (rb.getReport() == null || rb.getReport().size() == 0) {
			throw new RuntimeException("No Reports defined!");
		}
		Report r = findReportByName(rb, reportName);

		if (r == null)
			throw new RuntimeException("No Reports defined!");

		List<Column> cl = r.getBody().getColumn();
		Map<String, String> ret = new HashMap<String, String>();
		
		for (Column column : cl) {
			// Dynamische Spalten werden auch dynamisch mit Header versorgt.
			if (!column.isDynamic())
				ret.put(column.getHeaderOrigin().getValue(), column.getHeaderOrigin().getValue());
		}
		return ret;
	}
	
	public static final List<Column> getAllColumns(ReportBase rb,
            String reportName){
	    if (rb.getReport() == null || rb.getReport().size() == 0) {
            throw new RuntimeException("No Reports defined!");
        }
        Report r = findReportByName(rb, reportName);

        if (r == null)
            throw new RuntimeException("No Reports defined!");
        
        return getAllColumns(r);
	}
	
	
	public static final List<Column> getAllColumns(Report report){
        Report r = report;

        if (r == null)
            throw new RuntimeException("No Reports defined!");

        List<Column> cl = r.getBody().getColumn();
        List<Column> result = new ArrayList<Column>();
        
        for (Column column : cl) {
            if (column.getDataOrigin() == null) {
                List<Column> cols = column.getColumn();
                
                for (Column column2 : cols) {
                    result.add(column2);
                }
            }
            else if (column instanceof Column) {
                result.add(column);
            }
        }
        return result;
	}
	
	public static final void buildPropertyList(List<Column> cl, List<String> plist, Column parent ){
        
        for (Column column : cl) {
        	
            if (column.isDynamic()) {
                List<Column> cols = column.getColumn();
                buildPropertyList(cols, plist, column);
            }
            else if (column instanceof Column) {
                // geht im moment nicht in unendlicher verschachtelung
                if (parent != null) {
                    plist.add(parent.getProperty() + "." + column.getDataOrigin().getValue());
                }
                else {
                    plist.add(column.getDataOrigin().getValue());
                }
            }
        }
    }

	/**
	 * 
	 * @param rb
	 * @param name
	 * @return
	 */
	public static final Report findReportByName(ReportBase rb, String name) {
		if (rb.getReport() == null || rb.getReport().size() == 0) {
			throw new RuntimeException("No Reports defined!");
		}
		List<Report> r = rb.getReport();
		
		for (Report report : r) {
			if (report.getName().equalsIgnoreCase(name))
				return report;
		}
		return null;
	}

	/**
	 * 
	 * @param base
	 * @return
	 */
	public static final boolean isMultiReport(ReportBase base) {
		if (base.getReport() == null) {
			return false;
		}
		return (base.getReport().size() > 1);
	}

	public static final ReportBase findReportBaseByName(String baseName) {
		return findReportBaseByName(baseName, Locale.getDefault());
	}

	/**
	 * 
	 * @param baseName
	 * @return
	 */
	public static final ReportBase findReportBaseByName(String baseName,
			Locale locale) {

		try {
			InputStream str = Thread.currentThread().getContextClassLoader()
					.getResourceAsStream(baseName);

			Unmarshaller unmarshaller = ContextFactory.createContext(
					"de.mgi.mms.ufm2.reporting",
					ReportHelper.class.getClassLoader(), null)
					.createUnmarshaller();

			ReportBase reportBase = (ReportBase) unmarshaller.unmarshal(str);

			reportBase.setCountry(locale.getCountry());
			reportBase.setLanguage(locale.getLanguage());

			log.debug("================REPORT " + baseName + "=============");
			log.debug("Orientation: " + reportBase.getOrientation());
			log.debug("With frames: " + reportBase.isWithFrames());
			log.debug("Locale:      " + reportBase.getCountry() + "_" + reportBase.getLanguage());
			List<Report> l = reportBase.getReport();
			
			for (Report report : l) {
				List<Column> cols = report.getBody().getColumn();
				
				for (Column column : cols) {
					log.debug(column.getDataOrigin().getValue());
				}
			}
			initReport(reportBase);
			
			return reportBase;

		} catch (JAXBException e) {
			e.printStackTrace();
		}
		return null;
	}

	/**
	 * 
	 * @param base
	 */
	public static final void initReport(ReportBase base) {
		if (base.getReport() == null || base.getReport().size() == 0) {
			log.error("No report defined!");
			throw new RuntimeException("No Reports defined!");
		}
		List<Report> reps = base.getReport();

		for (Report r : reps) {
			List<Column> cl = r.getBody().getColumn();
			
			// Spalten von rechts nach links anordnen, wenn n�tig
			if (PdfGenerator.getRunDirection() == PdfWriter.RUN_DIRECTION_RTL) {
				Collections.reverse(cl);
			}
		}
	}

	public static <T> List<DataModelReflector<?>> createDataModelReflectorList(
			DataModelReflector<T>... dmr) {
		List<DataModelReflector<?>> list = new ArrayList<DataModelReflector<?>>();
		
		for (DataModelReflector<T> dataModelReflector : dmr) {
			list.add(dataModelReflector);
		}
		return list;
	}

	public static List<HeaderDataReflector> createHeaderDataReflectorList(
			HeaderDataReflector... hdr) {
		List<HeaderDataReflector> list = new ArrayList<HeaderDataReflector>();
		
		for (HeaderDataReflector headerDataReflector : hdr) {
			list.add(headerDataReflector);
		}
		return list;
	}

	/**
	 * 
	 * @param base
	 * @param column
	 * @param value
	 * @return
	 */
	public static final String format(ReportBase base, Column column,
			Object value) {
		String returnValue = value.toString();
		
		try {
			Locale loc = Locale.getDefault();

			if (base.getCountry() != null && base.getLanguage() != null) {
				loc = new Locale(base.getLanguage(), base.getCountry());
			} else if (base.getCountry() == null && base.getLanguage() != null) {
				loc = new Locale(base.getLanguage());
			}

			if (column.isDynamic()) 
				return "";
			
			returnValue = format(base, column.getDataOrigin(), value);
			
		} catch (Exception e) {
			e.printStackTrace();
		}	
		return returnValue;
	}
	
	/**
	 * 
	 * @param base
	 * @param column
	 * @param value
	 * @return
	 */
	public static final String format(ReportBase base, HeaderColumn column,
			Object value) {
		String returnValue = value.toString();
		
		try {
			Locale loc = Locale.getDefault();

			if (base.getCountry() != null && base.getLanguage() != null) {
				loc = new Locale(base.getLanguage(), base.getCountry());
			} else if (base.getCountry() == null && base.getLanguage() != null) {
				loc = new Locale(base.getLanguage());
			}
			returnValue = format(base, column.getHeaderOrigin(), value);
			
		} catch (Exception e) {
			e.printStackTrace();
		}	
		return returnValue;
	}
	
	
	/**
	 * 
	 * @param base
	 * @param column
	 * @param value
	 * @return
	 */
	public static final String format(ReportBase base, ColumnValue column,
			Object value) {
		
		if (value == null) {
			//log.warn("Value for " + column.getValue() + " is null!");
			return "";
		}
		String returnValue = value.toString();
		
		try {
			Locale loc = Locale.getDefault();

			if (base.getCountry() != null && base.getLanguage() != null) {
				loc = new Locale(base.getLanguage(), base.getCountry());
			} else if (base.getCountry() == null && base.getLanguage() != null) {
				loc = new Locale(base.getLanguage());
			}
			Formatter formatter = column.getFormat();
			Style style = PdfGenerator.getStyle(column, base);
			
			if (formatter != null) {
				switch (formatter.getType()) {
				case DATE:
					// Konvertiere Long in Date
					if (value instanceof Long){
						value = new Date((Long)value);
					}
					else if (value instanceof String){
						Date date = convertStringToDate(column, value, "yyyy-MM-dd hh:mm");
						if (date == null)
						    date = convertStringToDate(column, value, "MM/dd/yyyy");
						if (date == null)
							date = convertStringToDate(column, value, "yyyy-MM-dd");
						if (date == null)
						    date = convertStringToDate(column, value, "dd.MM.yyyy");
						if (date == null)
                            date = convertStringToDate(column, value, "M/dd/yy");
						
						if (date != null){
							value = date;
						}
					}
					if (value instanceof Date) {
						Date date = (Date) value;
						
						if (style.getPattern() != null) {
							SimpleDateFormat df = new SimpleDateFormat(
									style.getPattern());
							returnValue = df.format(date);
						} else if (base.getCountry() != null) {
							DateFormat df = DateFormat.getDateInstance(
									DateFormat.SHORT, loc);
							returnValue = df.format(date);
						}
						else {
							DateFormat df = DateFormat.getDateInstance(
									DateFormat.SHORT, loc);
							returnValue = df.format(date);
						}
					}
					else {
						returnValue = value.toString();
					}
					break;

				case NUMBER:
					if (style.getPattern() != null) {
						try {
							DecimalFormat df = new DecimalFormat(
									style.getPattern());
							
							if (value instanceof String) {
								if(base.getCountry().equals("IN") && value.toString().contains(","))
								{
								String formatVal=currenyFormatSplit(returnValue.toString());
							     BigDecimal bd=new BigDecimal(formatVal);
							     returnValue=inrNumberFormat(bd);
								}
								else 
									{
									returnValue = df.format(new BigDecimal((String)value));
									}
								
							} else {
								returnValue = df.format(value);
							}
						} catch (Exception e) {
							returnValue = value.toString();
						}
					} else {
						if(base.getCountry().equals("IN") && value.toString().contains(","))
						{
							/*Locale alocale= new  Locale("en", "US");
					        String returnFormattedValue="";
					       DecimalFormat df=	(DecimalFormat)DecimalFormat.getCurrencyInstance(Locale.ENGLISH);
																	//df.setGroupingUsed(false);
												df.applyPattern("#,###,##0.00");
												String formatVal=currenyFormat(value.toString());
												
					        
												if (formatVal instanceof String) {
					                                df.applyPattern("#,###,##0.00");
					                                returnFormattedValue = df.format(new BigDecimal(formatVal));
					                                System.out.println("$$$$$$$$$$$$$$$$"+returnFormattedValue);
												}*/
							
							     String formatVal=currenyFormatSplit(value.toString());
							     BigDecimal bd=new BigDecimal(formatVal);
							     returnValue=inrNumberFormat(bd);
								 
                            
                            
							
						} /*else
			           					
					{
						NumberFormat df = DecimalFormat.getNumberInstance(loc);
						df.setGroupingUsed(false);
						
						if (value instanceof String) {
							returnValue = df.format(new BigDecimal((String)value));
						} else {
							returnValue = df.format(value);
						}
					}*/
					}
					break;
					case STRING:
					returnValue = value.toString();
					break;
				default:
					returnValue = value.toString();
					break;
				}
			} else {
				returnValue = value.toString();
			}
		} catch (Exception e) {
			e.printStackTrace();
		}
		return returnValue;
	}

	/*
	 * 
	 */
	private static Date convertStringToDate(ColumnValue column, Object value, String pattern) {
		try {
		    SimpleDateFormat sdfToDate = new SimpleDateFormat(pattern);
		    value = sdfToDate.parse((String)value);
		} catch(ParseException ex2) {
		   // log.warn("Error converting String ["+value+"] to date for column "+column.getValue()+" with pattern " + pattern);
		    return null;
		}
		return (Date)value;
	}

	/**
	 * 
	 * @param obj
	 * @return
	 */
	public static String format(Object obj){
		String retval = " ";
		
		if (obj == null) 
			return retval;
		
		if (obj instanceof Date) {
			Date d = (Date) obj;
			SimpleDateFormat df = new SimpleDateFormat("dd.MM.yyyy");
			retval = df.format(d);
		}
		else if (obj instanceof Number) {
			Number n = (Number) obj;
			NumberFormat df = DecimalFormat.getNumberInstance();
			df.setGroupingUsed(false);
			retval = df.format(n);
		}
		else {
			retval = obj.toString();
		}
		return retval;
	}

	/**
	 * 
	 * @param resource
	 * @return
	 */
	public static Map<String, String> convertResourceBundleToMap(ResourceBundle resource) {
    	Map<String, String> map = new HashMap<String, String>();
    	Enumeration<String> keys = resource.getKeys();
    	
    	while (keys.hasMoreElements()) {
    		String key = keys.nextElement();
    		map.put(key, resource.getString(key));            
    	}
    	return map;
   	}
	
	public static <T> T convertToObject(Map<String, Object> map, Class<T> clazz){
		ObjectMapper om = new ObjectMapper();
		T result = om.convertValue(map,clazz);
		return result;
	}
	
	public static <T> T convertToObject(Object obj, Class<T> clazz){
		ObjectMapper mapper = new ObjectMapper();
		
    	@SuppressWarnings("unchecked")
		T result = mapper.convertValue(obj, clazz);
    	return result;
    }
	
	
	/**
	 * umdrehen eines Array's
	 * @param arr
	 */
	public static void reverse(Object[]  arr){
		int i = 0, m = arr.length-1;
		int a = arr.length/2;
		
		for ( i = 0; i < a; i++) {
			Object lower = arr[i];
			Object upper = arr[m-i];
			arr[i] = upper;
			arr[m-i] = lower;
		}
	}
	
	public static PdfPCell createPdfCell(Font font, Style style, String content, Report report, boolean isWordWrap) {
		
		Phrase phrase = new Phrase(content, font);
		
		PdfPCell pdfPCell = new PdfPCell(phrase);
		pdfPCell.setRunDirection(PdfGenerator.getRunDirection());
		pdfPCell.setNoWrap(!isWordWrap);
		
		switch (style.getHalign()) {
		case LEFT:
			pdfPCell.setHorizontalAlignment(Element.ALIGN_LEFT);
			break;
		case RIGHT:
			pdfPCell.setHorizontalAlignment(Element.ALIGN_RIGHT);
			break;
		case CENTER:
			pdfPCell.setHorizontalAlignment(Element.ALIGN_CENTER);
			break;
		default:
			pdfPCell.setHorizontalAlignment(Element.ALIGN_LEFT);
			break;
		}
		
		short NS = Short.valueOf((short)0);
		pdfPCell.setBorder(PdfPCell.NO_BORDER);
    	
    	if (NS != style.getBorder()){
    		pdfPCell.enableBorderSide(PdfPCell.LEFT);
    		pdfPCell.enableBorderSide(PdfPCell.RIGHT);
    		pdfPCell.enableBorderSide(PdfPCell.BOTTOM);
    		pdfPCell.enableBorderSide(PdfPCell.TOP);
    	}
    	else {
    		if (NS != style.getBorderBottom()){
    			pdfPCell.enableBorderSide(PdfPCell.BOTTOM);
    		}
    		if (NS != style.getBorderTop()){
    			pdfPCell.enableBorderSide(PdfPCell.TOP);
    		}
    		if (NS != style.getBorderLeft()){
    			pdfPCell.enableBorderSide(PdfPCell.LEFT);
    		}
    		if (NS != style.getBorderRight()){
    			pdfPCell.enableBorderSide(PdfPCell.RIGHT);
    		}
    	}
		return pdfPCell;
	}
	
	/**
	 * 
	 * @param expressionStr
	 * @param dataModelReflector
	 * @param generator
	 * @return
	 */
	public static String format(String expressionStr, DataModelReflector<?> dataModelReflector, PropertyResolver resolver){
		StringBuffer builder = new StringBuffer();
		
		Pattern pattern = Pattern.compile("\\#\\{[a-zA-Z0-9]*\\}*");
		Matcher matcher = pattern.matcher(expressionStr);
		while(matcher.find()){
			String v = matcher.group(0);
			// Attribute ermitteln
			if (v.startsWith("#{") && v.endsWith("}")){
				v=v.substring(2);
				v=v.substring(0, v.length()-1);
			}
			String newValue = resolver.get(v);
			matcher.appendReplacement(builder, newValue);
		}
		
		return builder.toString();
	}
	
	/**
	 * 
	 * @param expressionStr
	 * @param dataModelReflector
	 * @param generator
	 * @return
	 */
	public static String format(String expression, DataModelReflector<?> dataModelReflector, PropertyResolver resolver, Object wrappedObject){
		StringBuffer builder = new StringBuffer();
		
		Pattern pattern = Pattern.compile("[\\#|\\$]\\{[a-zA-Z0-9_]*\\}*");
		Matcher matcher = pattern.matcher(expression);
		int i = 0;
		while(matcher.find()){
			String newValue = "NOT RESOLVED ";
			String v = matcher.group(0);
			// Attribute ermitteln
			if (v.startsWith("#{") && v.endsWith("}")){
				v=v.substring(2);
				v=v.substring(0, v.length()-1);
				try {
					newValue = format(PropertyUtils.getProperty(wrappedObject, v));
				} catch (Exception e) {
					log.warn("Property (based on Expression) "+v+" Expression("+expression+") couldn't resolved!");
				} 
			}
			// Properties aufloesen
			else if (v.startsWith("${") && v.endsWith("}")){
				v=v.substring(2);
				v=v.substring(0, v.length()-1);
				newValue = resolver.get(v);
			}
			
			matcher.appendReplacement(builder, newValue);
			i++;
			//matcher.reset();
		}
		
		return builder.toString();
	}
	public static String currenyFormatSplit(String s)
	{
		String formattedString="";
		String[] SptString=	s.split(",");
		String head=SptString[0].replace(".", "");
		formattedString= head.trim()+"."+SptString[1];
        
        return formattedString; 
	}

private static String inrNumberFormat(final BigDecimal num) {

	final double absAmount = num.abs().doubleValue(); // e.g. 1234567890.5
	final long numLakhs = (long) (absAmount / 100000); // 12345
	final double numThousands = absAmount - (numLakhs * 100000); // 67890.5
	// format first part with 2 digit grouping e.g. 1,23,45,
	final DecimalFormat formatter = new DecimalFormat("#,##");
	final String firstPart = (num.doubleValue() < 0 ? "-" : "") + (numLakhs > 0 ? formatter.format(numLakhs) + "," : "");
	// format second part with three digit grouping and decimal e.g.
	// 67,890.50
	//formatter.applyPattern("00,000.00");
	formatter.applyPattern("##,##0.00");
	return (firstPart + formatter.format(numThousands));
}
}