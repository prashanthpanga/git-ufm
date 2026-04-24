package de.mgi.mms.ufm2.reporting.core;

import java.lang.reflect.InvocationTargetException;
import java.math.BigDecimal;
import java.math.BigInteger;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.Hashtable;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Set;

import org.apache.commons.beanutils.PropertyUtils;
import org.apache.commons.logging.Log;
import org.apache.commons.logging.LogFactory;
import org.codehaus.jackson.map.ObjectMapper;

import de.mgi.mms.ufm2.reporting.Calc;
import de.mgi.mms.ufm2.reporting.Column;
import de.mgi.mms.ufm2.reporting.ColumnValue;
import de.mgi.mms.ufm2.reporting.Formatter;
import de.mgi.mms.ufm2.reporting.HeaderColumn;
import de.mgi.mms.ufm2.reporting.Report;
import de.mgi.mms.ufm2.reporting.ReportBase;
import de.mgi.mms.ufm2.reporting.ValueRefType;

/**
 * Representation of table content to be exported by PdfGenerator or 
 * ExcelGenerator.
 * 
 * @author hkalk, dcaumanns
 *
 * @param <T> Value-Object class, contained by listDataModel
 */
public class DataModelReflector<T> {
	
    private Log log = LogFactory.getLog(DataModelReflector.class);
    
	private List<T> wrappedList;
	private List<String> propertyList;
	private Map<String, String> headingList;
	private Map<String, String> secondLanguageHeadingList;
	private float[] columnWidths;
	private boolean[] noHeaderWrap;
	private int[] colspans;
	private List<Hashtable<String, Object>> contentGridHash;
	private String reportName;
	private ReportBase base;
	private Report report;
	private Map<String, Column> mappedColumns;
	private Map<String, Column> mappedDynHeadColumns;
	private List<String> infoList;
	private List<String> calculatedPropertyList = new ArrayList<String>();
	private Map<String, BigDecimal> calculatedProperties = new HashMap<String, BigDecimal>();
	private int calculatedTotalCol = -1;
	private String localeCurrency = "";
	private String foreignCurrency = "";
	private PropertyResolver propertyResolver;
	private boolean initialized = false;
	private Map<String, Object> additionalProperties = new HashMap<String, Object>();
	
	/**
	 * 
	 * @param data
	 * @param reportName
	 * @throws ReportException
	 */
	@SuppressWarnings("unchecked")
	public DataModelReflector(
	        List<T> data, 
            String reportName
            )  throws ReportException{
		this.contentGridHash = new ArrayList<Hashtable<String,Object>>();
        this.wrappedList = data;
        this.reportName = reportName;
        //this.secondLanguageHeadingList = null;
        
        this.mappedColumns = new LinkedHashMap<String, Column>();
        this.mappedDynHeadColumns = new LinkedHashMap<String, Column>();
    }
	
	/**
	 * 
	 * @throws ReportException
	 */
	public void init() throws ReportException{
		if (initialized) return;
		if (base==null){
			log.error("Report is not initialized!");
			throw new ReportException("Report is not initialized!");
		}
		this.headingList = ReportHelper.getHeaderMap(base, reportName);
		this.secondLanguageHeadingList = ReportHelper.getHeaderMap(base, reportName);
		this.propertyList = ReportHelper.getPropertyList(base, reportName);
		this.report = ReportHelper.findReportByName(base, reportName);
		this.doWorkForXML2();
		initialized = true;
	}

	/**
	 * 
	 * @param propertyResolver
	 */
	public void setPropertyResolver(PropertyResolver propertyResolver) {
		this.propertyResolver = propertyResolver;
	}

	/*
	 * Berechnet die in der Liste <code>calculatedPropertyList</code> uebergebenen Spalten und
	 * legt sie in <code>calculatedProperties</code>
	 */
	private void calculateColumn(T wrappedObject) {
		if (calculatedPropertyList != null){
			for (String calcProp : calculatedPropertyList) {
				BigDecimal calcValue = null;
				if(calculatedProperties.containsKey(calcProp)){
					calcValue = calculatedProperties.get(calcProp);
				}
				else {
					calcValue = new BigDecimal(0);
					calculatedProperties.put(calcProp, calcValue);
				}
				try {
					Object resultObject = PropertyUtils.getProperty(wrappedObject, calcProp);
					if (resultObject instanceof BigDecimal) {
						BigDecimal val = (BigDecimal) resultObject;
						calcValue = calcValue.add(val);							
					}
					else if (resultObject instanceof BigInteger) {
						BigInteger val = (BigInteger) resultObject;
						calcValue = calcValue.add(new BigDecimal(val));							
					}
					calculatedProperties.put(calcProp, calcValue);
				} catch (NoSuchMethodException e) {
		               log.error("Calc-Column " + calcProp  + " not in data model!"); 
		            } catch (IllegalArgumentException e) {
		            	log.error("Calc-Column " + calcProp  + " could not resolved!");
		            } catch (IllegalAccessException e) {
		            	log.error("Calc-Column " + calcProp  + " could not resolved!");
		            } catch (InvocationTargetException e) {
		            	log.error("Calc-Column " + calcProp  + " could not resolved!");
		            }
			}
		}
	}
	
	/*
	 * 
	 */
	private void prepareCalculatedColumns(){
		List<Column> cols = report.getBody().getColumn();
		for (Column col : cols) {
			if (col.getDataOrigin() != null && col.getDataOrigin().getCalc() != null){
				List<Calc> calcList = col.getDataOrigin().getCalc(); 
				for (Calc calc : calcList){
					String alias = calc.getAs();
					addCalculatedProperty(alias);
				}
			}
		}
	}
	
	
	/*
	 * Das Wrapper-Object in eine Hashtable transformieren. Bei dynamischen Spalten wird die Methode rekursiv aufgerufen und die Spalten der dyn. Liste 
	 * in der Hashtable angefuegt.
	 */
	private void prepareRow(List<Column> cols, Object wrappedObject, Hashtable<String, Object> row, Column parent, int index, int dynamicListSize ) throws ReportException{
		int columnIndex = 0;
		
		for (Column col : cols) {
			columnIndex++;
			
			if (col.getColspan() > 1) {
				columnIndex+=col.getColspan()-1;
			}
			
	    	String property = "";
            try {
                if (col.isDynamic()) {
                    // wenn es eine dyn. Spalte ist dann kommen die daten aus einer List
                    property = col.getProperty();
                    col.setNumber(columnIndex);
                    Object resultObject = PropertyUtils.getProperty(wrappedObject, property);
                    
                    if (resultObject instanceof List) {
                         List<?> list = (List) resultObject;
                         int newIndex = 0;
                         
                         for (Object object : list) {
                        	 prepareRow(col.getColumn(), object, row, col, newIndex, list.size());
                             newIndex ++; 
                         }
                    }
                }
                else {
                    property = col.getDataOrigin().getValue();
                    String concatProperty = property;
                    
                    if (parent != null) {
                    	concatProperty = parent.getProperty() + "." + property;
                    	
                    	int cs = 0;
                    	List<Column> clist = parent.getColumn();
                    	
                    	for (Column column : clist) {
							cs += column.getColspan();
						}
                    	
                    	String prop = parent.getProperty() + "." + parent.getHeaderOrigin().getValue() +"."+ index;
                    	
                    	String rObject = resolveValueForColum(parent.getHeaderOrigin(), wrappedObject); // PropertyUtils.getProperty(wrappedObject, parent.getHeaderOrigin().getValue());
                    	// dynamische Spalten 
                    	Column headCol = cloneColumn(parent);
                    	headCol.getHeaderOrigin().setValue(rObject);
                    	headCol.setNumber(parent.getNumber());
                    	cs += headCol.getColspan()-1;
                    	headCol.setColspan(cs);
                    	
                    	if (index < dynamicListSize)
                    		mappedDynHeadColumns.put(prop, headCol);
                    }
                    
                    
                    String resultObject =  resolveValueForColum(col.getDataOrigin(), wrappedObject); //PropertyUtils.getProperty(wrappedObject, property);
                    
                    if (resultObject != null){
                        String s = ReportHelper.format(base, col, resultObject);
                        
                        if (index != -1) {
                        	concatProperty  = concatProperty + "." + index;
                        }
                        row.put(concatProperty, s);
                        log.debug(concatProperty + "=>" + s);
                        index++;
                    }
                    else {
                    	if (index != -1) {
                        	concatProperty  = concatProperty + "." + index;
                        }
                        row.put(concatProperty, "X");
                        log.debug(concatProperty + "=>" );
                        index++;
                    }
                    
                    // einen eindeutigen namen fuer das property finden (z.B. prop.subprop.9)
                    if (!propertyList.contains(concatProperty)){
                    	propertyList.add(concatProperty);
                    }
                    if (!mappedColumns.containsKey(concatProperty)){
						try {
							final Column colNew = cloneColumn(col);
							colNew.setProperty(concatProperty);
							mappedColumns.put(concatProperty, colNew);
						} catch (Exception e) {
							throw new ReportException("Error cloning column!",e);
						}
                    }
                    
                    // suche header fuer diese dynamische spalte
                    String headerOriginValue = col.getHeaderOrigin().getValue();
                    if ( col.getHeaderOrigin().getType() == ValueRefType.ATTRIBUTE){
                        Object result = PropertyUtils.getProperty(wrappedObject, headerOriginValue);
                    	String headingResultObject = (String)ReportHelper.format(result);
                    	if (!headingList.containsKey(concatProperty)){
                    		headingList.put(concatProperty, headingResultObject);
                    	}
                    }
                    else if ( col.getHeaderOrigin().getType() == ValueRefType.KEYVALUE){
                    	String headingResultObject = (String)propertyResolver.get(headerOriginValue);
                    	if (!headingList.containsKey(concatProperty)){
                    		headingList.put(concatProperty, headingResultObject);
                    	}
                    	String secondLanguageHeadingResultObject = (String)propertyResolver.get(headerOriginValue, new Locale("en", "US"));
                    	if (!secondLanguageHeadingList.containsKey(concatProperty)){
                    		secondLanguageHeadingList.put(concatProperty, secondLanguageHeadingResultObject);
                    	}
                    }
                    else if ( col.getHeaderOrigin().getType() == ValueRefType.EXPRESSION){
                    	String headingResultObject = ReportHelper.format(headerOriginValue, this, propertyResolver, wrappedObject);
                    	if (!headingList.containsKey(concatProperty)){
                    		headingList.put(concatProperty, headingResultObject);
                    	}
                    }
                    else  if ( col.getHeaderOrigin().getType() == ValueRefType.VALUE){
                    	if (!headingList.containsKey(concatProperty)){
                    		headingList.put(concatProperty, headerOriginValue);
                    	}
                    }
                }
            } catch (NoSuchMethodException e) {
               log.error("Column " + property  + " not in data model!"); 
            } catch (IllegalArgumentException e) {
            	log.error("Column " + property  + " could not resolved!");
            } catch (IllegalAccessException e) {
            	log.error("Column " + property  + " could not resolved!");
            } catch (InvocationTargetException e) {
            	log.error("Column " + property  + " could not resolved!");
            }
        }
	}

	/*
	 * Neue Methode zur Vorbereitung der Daten 
	 */
	private void doWorkForXML2() throws ReportException {
        
        List<Column> cols = report.getBody().getColumn();
        
        for (T wrappedObject : wrappedList) {
        	calculateColumn(wrappedObject);
            Hashtable<String, Object> row = new Hashtable<String, Object>();
            prepareRow(cols, wrappedObject, row, null, -1, -1);
            this.contentGridHash.add(row);
        }
    }
	
	/*
	 * 
	 */
	private Column cloneColumn(final Column col) throws ReportException{
		try {
			final Column colNew = (Column) SerialClone.clone(col);
			return colNew;
			
		} catch (Exception e) {
			throw new ReportException("Error cloning column!", e);
		}
	}
	
	/**
     * Returns table represented table.
	 * @return 
     * 
     * @return
     */
    public List<Hashtable<String, Object>> getContentHash() {
        return this.contentGridHash;
    }
	
	/**
	 * Returns column headings.
	 * 
	 * @return
	 */
	public String[] getHeadingList() {
		List<String> keys = this.propertyList;
		String[] heading = new String[keys.size()];
		int i =0;
		
		for (String key : keys) {
			if (headingList.containsKey(key))
				heading[i++] = headingList.get(key);
		}
		return heading;
	}
	
	/**
     * Returns property names.
     * 
     * @return
     */
    public List<String> getPropertyNames() {
        return propertyList;	//ReportHelper.getPropertyList(this.base, this.reportName);
    }
	
	/**
	 * Returns column second headings.
	 * 
	 * @return
	 */
	public Map<String, String> getSecondLanguageHeadingList() {
		return this.secondLanguageHeadingList;
	}
	
	/**
	 * 
	 * @return
	 */
	public float[] getColumnWidths() {
		return columnWidths;
	}

	/**
	 * 
	 * @param columnWidths
	 */
	public void setColumnWidths(float[] columnWidths) {
		this.columnWidths = columnWidths;
	}

	/**
	 * 
	 * @return
	 */
	public boolean[] getNoHeaderWrap() {
		return noHeaderWrap;
	}

	/**
	 * 
	 * @param noHeaderWrap
	 */
	public void setNoHeaderWrap(boolean[] noHeaderWrap) {
		this.noHeaderWrap = noHeaderWrap;
	}

	/**
	 * 
	 * @return
	 */
	public int[] getColspans() {
		return colspans;
	}

	/**
	 * 
	 * @param colspans
	 */
	public void setColspans(int[] colspans) {
		this.colspans = colspans;
	}

	/**
	 * 
	 * @return
	 */
	public List<String> getInfoList() {
		return infoList;
	}

	/**
	 * 
	 * @param infoList
	 */
	public void setInfoList(List<String> infoList) {
		this.infoList = infoList;
	}

    /**
     * @return the reportName
     */
    public String getReportName() {
        return reportName;
    }

    /**
     * @param reportName the reportName to set
     */
    public void setReportName(String reportName) {
        this.reportName = reportName;
    }

    /**
     * 
     * @param calculatedTotalCol
     */
    public void setCalculatedTotalCol(int calculatedTotalCol) {
        this.calculatedTotalCol = calculatedTotalCol;
    }

    /**
     * 
     * @return
     */
    public int getCalculatedTotalCol() {
        return calculatedTotalCol;
    }

    /**
     * 
     * @return
     */
	public List<Column> getColumns() {
		List<Column> list = new ArrayList<Column>();
		Set<String> keys = mappedColumns.keySet();
		
		for (String key : keys) {
			list.add(mappedColumns.get(key));
		}
		return list;
	}
	
	/**
	 * 
	 * @return
	 */
	public List<Column> getDynamicHeaderColumns() {
		List<Column> list = new ArrayList<Column>();
		Set<String> keys = mappedDynHeadColumns.keySet();
		
		for (String key : keys) {
			list.add(mappedDynHeadColumns.get(key));
		}
		return list;
	}
	
	/**
	 * 
	 * @param key
	 * @return
	 */
	public Column getColumn(String key){
		return mappedColumns.get(key);
	}
	
	/**
	 * 
	 * @return
	 */
	public List<String> getCalculatedPropertyList() {
        return calculatedPropertyList;
    }

	/**
	 * 
	 * @param prop
	 */
    public void addCalculatedProperty(String prop) {
        this.calculatedPropertyList.add(prop);
    }
    
    /**
     * 
     * @return
     */
    public Map<String, BigDecimal> getCalculatedProperties() {
        return calculatedProperties;
    }
   
	/**
	 * 
	 * @return
	 */
	public String getLocaleCurrency() {
		return localeCurrency;
	}

	/**
	 * 
	 * @param localeCurrency
	 */
	public void setLocaleCurrency(String localeCurrency) {
		this.localeCurrency = localeCurrency;
	}
	
	/**
	 * 
	 * @return
	 */
	public String getForeignCurrency() {
		return foreignCurrency;
	}

	/**
	 * 
	 * @param foreignCurrency
	 */
	public void setForeignCurrency(String foreignCurrency) {
		this.foreignCurrency = foreignCurrency;
	}
	
	public ReportBase getBase() {
		return base;
	}
	
	/**
	 * Setzt den ReportBase <br />
	 * Wird vom ReportGenerator Ÿbernommen
	 * @param base
	 */
	public void setBase(ReportBase base){
		this.base = base;
	}
	
	/**
	 * 
	 * @param col
	 * @return
	 */
	public String getHeadingText(Column col){
		String val = headingList.get(col.getProperty());
		return val;
	}
	
	/**
	 * 
	 * @param col
	 * @return
	 */
	public String getSecondLanguageHeadingText(Column col){
		String val = secondLanguageHeadingList.get(col.getProperty());
		return val;
	}

	/**
	 * Liefert den zugehšrigen Report
	 * @return
	 */
	public Report getReport() {
		return report;
	}
	
	
	/**
	 * 
	 * @param key
	 * @param value
	 * @throws ReportException 
	 */
	public void addAdditionalProperty(String key, Object value) throws ReportException{
		log.debug("Try adding a additional key/value pair " + key + "/" + value);
		try {
			additionalProperties.put(key, value);
		} catch (Exception e) {
			throw new ReportException("Error adding additional properties: " + key + " - " + value, e);
		}
	}
	
	/**
	 * 
	 * @param props
	 * @throws ReportException 
	 */
	public void addAdditionalProperties(Map<String, Object> props) throws ReportException{
		log.debug("Try adding additional props " + props);
		try {
			additionalProperties.putAll(props);
		} catch (Exception e) {
			throw new ReportException("Error adding additional properties: " + props , e);
		}
	}
	
	/**
	 * 
	 * @param obj
	 * @throws ReportException
	 */
	public void addAdditionalProperties(Object obj) throws ReportException{
		log.debug("Try adding an additional object " + obj);
		try {
			ObjectMapper mapper = new ObjectMapper();
			//mapper.configure(Feature.WRITE_DATES_AS_TIMESTAMPS, false);
			@SuppressWarnings("unchecked")
			Map<String, Object> props = mapper.convertValue(obj, Map.class);
			additionalProperties.putAll(props);
		} catch (Exception e) {
			throw new ReportException("Error adding additional properties: " + obj, e);
		}
		
	}

	/**
	 * Loest eine HeaderColum zum Text auf
	 * 
	 * @param column
	 * @return Formatierter Text
	 */
	public String getHeadingText(HeaderColumn column) {
		Formatter formatter = null;
		
		if (column.getHeaderOrigin().getFormat() != null){
			formatter = column.getHeaderOrigin().getFormat();
		}
		String result = "";
		
		try {
			String keyVal = column.getHeaderOrigin().getValue();
			
			switch (column.getHeaderOrigin().getType()) {
			case KEYVALUE: // aus Text-Konserven
				result = propertyResolver.get(keyVal);
				break;
			case ATTRIBUTE: // hier aus den additonals falls gefunden sonst wird versucht anders zu ermitteln 
				Object obj = additionalProperties.get(keyVal);
				if (obj != null){
					result = ReportHelper.format(base, column, obj);
				}
				else {
					Object value = propertyResolver.getAsObject(keyVal);
					result = ReportHelper.format(base, column, value);
				}
				break;	
			case VALUE: // Was drin steht geht auch zurueck
				result = keyVal;
				break;
			case EXPRESSION: // Auch Ausdruecke behandeln
				result = ReportHelper.format(keyVal, this, propertyResolver);
				break;	
			case RESOLVER:
				throw new RuntimeException("Resolver vor heading text not yet implemented!");
				// TODO: Resolver muss noch implementiert werden
			default:
				break;
			}
		} catch (Exception e) {
			log.error("Couldnt resolve headingText <" + column +">");
		}
		return result;
		
	}
	
	/**
	 * 
	 * @param c
	 * @return
	 */
	public BigDecimal getCalcProperty(Calc c) {
		
		BigDecimal result = null;
		String keyVal = c.getAs();
		
		Object obj = additionalProperties.get(keyVal);
		
		if (obj != null){
			result = (BigDecimal)obj;
		}
		else {
			result = new BigDecimal(0);
			additionalProperties.put(keyVal, result);
		}
		return result;
		
	}
	
	/**
	 * FŸgt eine Column der Liste der Spalten hinzu
	 * @param column
	 * @param cellContent
	 */
	public void add(Column column, String cellContent) {
		
		if (column.getDataOrigin().getCalc() != null){
			List<Calc> calcList = column.getDataOrigin().getCalc();
			for (Calc calc : calcList) {
				BigDecimal result = null;
				String keyVal = calc.getAs();
				addToCalculatedColumn(cellContent, keyVal);
			}
		}
	}

	/*
	 * 
	 */
	private void addToCalculatedColumn(String cellContent, String keyVal) {
		BigDecimal result;
		Object obj = additionalProperties.get(keyVal);
		if (obj != null){
			result = (BigDecimal)obj;
			try {
				double value = Double.parseDouble(cellContent);
				result = result.add(new BigDecimal(value));
				additionalProperties.put(keyVal, result);
			} catch (Exception e) {
				log.error("Error calculating columns (1)", e);
			}
		}
		else {
			result = new BigDecimal(0);
			try {
				double value = Double.parseDouble(cellContent);
				result = result.add(new BigDecimal(value));
			} catch (Exception e) {
				log.error("Error calculating columns (2)", e);
			}
			additionalProperties.put(keyVal, result);
		}
		log.debug("Calculate: " +keyVal + " add " + cellContent + " = " + result.toString());
	}
	
	/*
	 * 
	 */
	private String resolveValueForColum(ColumnValue colValue, Object wrappedObject) throws IllegalAccessException, InvocationTargetException, NoSuchMethodException{
		String resultObject = "";
		// suche header fuer diese dynamische spalte
        String headerOriginValue = colValue.getValue();
        
        if ( colValue.getType() == ValueRefType.ATTRIBUTE){
            Object result = PropertyUtils.getProperty(wrappedObject, headerOriginValue);
        	resultObject = (String)ReportHelper.format(base, colValue,  result);
        }
        else if ( colValue.getType() == ValueRefType.KEYVALUE){
        	resultObject = (String)propertyResolver.get(headerOriginValue);
        }
        else if ( colValue.getType() == ValueRefType.EXPRESSION){
        	resultObject = ReportHelper.format(headerOriginValue, this, propertyResolver, wrappedObject);
        }
        else  if ( colValue.getType() == ValueRefType.VALUE){
        	resultObject = headerOriginValue;
        }
		
		return resultObject;
	}
	
	/**To print the order comment in either english/local language based on supplier type */
	public boolean isForeignSupplier(){
		boolean isForeignSupplier = false;
		try{
		if(additionalProperties.containsKey("isForeignSupplier")){
			isForeignSupplier = (Boolean) additionalProperties.get("isForeignSupplier");
		} 
		}catch(Exception e) {
			log.error("Error calculating isForeignSupplier", e);
		}
		return isForeignSupplier;
	}
}