package de.mgi.mms.ufm2.reporting.core;

import java.io.FileNotFoundException;
import java.io.IOException;
import java.io.InputStream;
import java.io.OutputStream;
import java.net.URL;
import java.util.ArrayList;
import java.util.Date;
import java.util.HashMap;
import java.util.LinkedList;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.ResourceBundle;
import java.util.Set;

import javax.xml.bind.JAXBContext;
import javax.xml.bind.JAXBException;
import javax.xml.bind.Unmarshaller;
import javax.xml.validation.Schema;
import javax.xml.validation.SchemaFactory;

import org.apache.commons.logging.Log;
import org.apache.commons.logging.LogFactory;
import org.xml.sax.SAXException;

import de.mgi.mms.ufm2.reporting.Report;
import de.mgi.mms.ufm2.reporting.ReportBase;


/**
 * 
 * Der Reportgenertor erstellt XLS/PDF-Reports anhand von XML-Beschreibungen unter Validierung eines XMLSchemas.
 * <br />
 * Diese Klasse ist die Basis zum Erstellen dieser Reports. Um ein Entkopplung der fachlichen Daten vorzunehmen, werden entsprechende Transformationen vorgenommen.
 * <br /> 
 * Zusaetlich zu den fachlichen Daten werden Text-Resourcen aus Property-Files bereitgestellt {@link ReportGenerator.addResource}. Diese werden anhand der Locale gelesen [{@link ResourceBundle}]. 
 * Eine Ergänzung um eigene Resourcen ist moeglich. <br />
 * Der {@link DataModelReflector} sorgt fuer die Datenversorgung mit fachlichen Daten. Es kann ein oder mehrere DataModelReflectoren dem Report hinzugefuegt werden. Jeder {@link DataModelReflector} repraesentiert einen Reportblock.
 * <br /><br />
 * Die Datenweitergabe aus dem aufrufenden Code erfolgt mittels Key/Value-Coding; d.h. dass nicht konkrete Werte-Objekte an den Report uebergeben werden, sondern nur Wertepaare. 
 * 
 * 
 * <br />
 * <strong>Beispiel</strong><br />
 * <code><pre>
 * try {
 *       	// Outputziel festlegen
 *          FileOutputStream fos = new FileOutputStream("./test.xls");
 *          // ReportGenerator erstellen, nutzt die Meta-Beschreibung StoreOrderQuantity.xml, diese muss im Classpath liegen
 *          ReportGenerator gen = new ReportGenerator("StoreOrderQuantity.xml", fos);
 *          // Hinzufuegen eigener Resoursen, man ist nicht auf Texte beschränkt alle serialisierbaren Objecte sind möglich 
 *          gen.add("dddd.1", "Mein Wert (key)"); 
 *          // Text-Resourcen (z.B. I18N Property-Files)  
 *          gen.addResource("test");
 *           // Das Datenmodel hinzufuegen, "SOQ" bezeichnet den, in den Meta-Beschreibung erstellten Block
 *          DataModelReflector<TestVO> ref = new DataModelReflector<TestVO>(testData("Eins"), "SOQ");
 *          gen.addDataModelReflector(ref);
 *          // ... und eine zeiten 
 *          gen.addDataModelReflector(new DataModelReflector<TestVO>(testData("Zwei"), "SOQ"));
 *          // und jetz starten
 *          gen.run();
 *      }
 *      catch (FileNotFoundException e) {
 *          e.printStackTrace();
 *      }
 *      catch (IOException e) {
 *          e.printStackTrace();
 *      } catch (ReportException e) {
 *			e.printStackTrace();
 *		}
 * 
 * 
 * </pre></code>
 * 
 * 
 * 
 * <hr />
 * @author Hartmut Kalk, Comet Softwareberatungs GmbH
 *
 */
public class ReportGenerator implements PropertyResolver{
	
	public static final String W3C_XML_SCHEMA = "http://www.w3.org/2001/XMLSchema";
	private static final Log log = LogFactory.getLog(ReportGenerator.class);
	
	private Map<String, Object> properties = new HashMap<String, Object>();
	private List<DataModelReflector<?>> dataModelReflectors;
	//private List<HeaderDataReflector> headerDataReflectors;
	private ReportBase base;
	private OutputStream outputStream;
	private Locale locale;
	private Map<String, ResourceBundle> resourceMap = new HashMap<String, ResourceBundle>(); 
	private List<ReportListener> listener = new LinkedList<ReportListener>();
	private Report currentReport;
	
	
	
	/**
	 * 
	 * @param xmlReportDefinition
	 * @param outputStream
	 * @throws ReportException
	 */
	public ReportGenerator(
			String xmlReportDefinition, Locale locale,
			OutputStream outputStream) throws ReportException  {
		
		this.locale = locale;
		base = getBase(xmlReportDefinition);
		this.dataModelReflectors = new ArrayList<DataModelReflector<?>>();
		this.outputStream = outputStream;
		
		add("#DATE", new Date());
		add("#BLANK", new String(" "));
	}
	
	/**
	 * Fuegt eine resource der liste von resourcen hinzu. Dadurch ist es moeglich weiter Teste in property-files auszulagern. 
	 * @param resourceName
	 */
	public void addResource(String resourceName){
		addResource(resourceName, locale);
	}
	
	/**
	 * Fuegt eine resource der liste von resourcen hinzu. Dadurch ist es moeglich weiter Teste in property-files auszulagern. 
	 * @param resourceName
	 */
	public void addResource(String resourceName, Locale locale){
		String resName = resourceName +"_" + locale.getLanguage();
		
		if (locale.getCountry() != null && locale.getCountry().length() > 0) {
			resName += "_" + locale.getCountry();
		}
		// existiert schon, dann kein anfuegen
		if (resourceMap.containsKey(resName)) {
			return;
		}
		// Ok, eine weitere anfuegen
		ResourceBundle bundle;
		
		try {
			bundle = ResourceBundle.getBundle(resName, locale);
			resourceMap.put(resName, bundle);
		} catch (Exception e) {
			if (locale.getCountry() != null && locale.getCountry().length() > 0) {
				Locale loc = new Locale(locale.getLanguage());
				addResource(resourceName, loc);
			} else if(locale.getLanguage() != null && locale.getLanguage().length() > 0) {
				bundle = ResourceBundle.getBundle(resourceName);
				resourceMap.put(resourceName, bundle);
			}
		}
	}
	
	/**
	 * Fuegt einen <code>DataModelReflector</code> der Liste der Reflectoren hinzu. 
	 * @param dmr
	 */
	public void addDataModelReflector(DataModelReflector<?> dmr){
		dmr.setBase(base);
		dmr.setPropertyResolver(this);
		this.dataModelReflectors.add(dmr);
	}
	
	/**
	 * Gibt den <code>ReportBase</code> dieses Reportgenerators zurueck
	 * @return ReportBase
	 */
	public ReportBase getBase() {
		return base;
	}

	/**
	 * Fuegt eine Resource zu den lokalen Resourcen hinzu
	 * @param key
	 * @param value
	 */
	public void  add(String key, Object value){
		properties.put(key, value);
	}
	
	/*
	 * Findet ein Property innerhalb der hier zur verfuegung gestellten resourcen
	 */
	private Object getProperty(String key){
		if (properties.containsKey(key)) {
			Object obj = properties.get(key);
			log.debug("Property [" + key + "] resolved to [" + obj + "]");
			return obj;
		}
		// zurerst in der Landessprache suchen
		Object prop =  getProperty(key, getLocale());
		
		if (prop != null) {
		    return prop;
		}
		Set<String> keySet = resourceMap.keySet();
		
		for (String string : keySet) {
			try {
                ResourceBundle bundle = resourceMap.get(string);
                // Enthaelt die konserve was wir brauchen?
                String res = bundle.getString(key);

                if (res != null ){
                	log.debug("Property [" + key + "] resolved to [" + res + "] in bundle [" + string + "]");
                	return res;
                }
            }
            catch (Exception e) {log.warn("Searched Property {"+key+"} not found!");}
		}
		log.debug("Property [" + key + "] could not resolved");
		return "[" + key + "]";
	}
	
	/*
	 * Findet ein Property innerhalb der hier zur verfuegung gestellten resourcen.
	 * 
	 * Hier wird auch die mitgelieferte Locale beruecksichtigt
	 */
	private Object getProperty(String key, Locale locale){
		
		String postfix = "";
		
		if (locale != null) {
			postfix = locale.getLanguage() + ((locale.getCountry() != null || locale.getCountry().length() > 0) ? "_" + locale.getCountry() : "");
		}
		log.debug("resource postfix: [" + postfix + "]");
		
		Set<String> keySet = resourceMap.keySet();
		
		for (String string : keySet) {
			// nur sprachspezifische resourcen durchsuchen
			if ( !string.contains(postfix) ) {
				continue;	//not correct resource of given locale, continue
			}
			try {
                ResourceBundle bundle = resourceMap.get(string);
                // Enthaelt die konserve was wir brauchen?
                String res = bundle.getString(key);
                
                if (res != null) {
                	log.debug("Property  [" + key + "] resolved to [" + res + "] in bundle [" + string + "]");
                	return res;
                }
            }
            catch (Exception e) {}
		}
		log.debug("Property [" + key + "] could not resolved");
		//return "[" + key + "]"; //bugfix, better return null for further evaluation in calling method
		return null;
	}
	
	/**
	 * Prueft auf existens einer resource/konserve
	 * @param key
	 * @return
	 */
	public boolean contains(String key){
		if (properties.containsKey(key)) {
			return true;
		}
		Set<String> keySet = resourceMap.keySet();
		
		for (String string : keySet) {
			try {
				ResourceBundle bundle = resourceMap.get(string);
				// Enthaelt die konserve was wir brauchen?
				String res = bundle.getString(key);
				
	            if (res != null) {
	            	return true;
	            }
			}
            catch (Exception e) {}
		}
		log.info("Resources doesn't contains "+key+" !");
		return false;
	}
	
	/**
	 * Ein String-Value aus den Key/Values holen. 
	 * Liefert den Key in eckigen Klammern zurueck, wenn keine passenden Eintraege vorhanden sind
	 * 
	 * Es werden alle Resourcen berücksichtigt.
	 *  
	 * @param key
	 * @return
	 */
	public String get(String key){
		Object obj = getProperty(key);
		
		if (obj instanceof String) {
			String s = (String) obj;
			return s;
		}
		else return ReportHelper.format(obj);
	}
	
	/**
	 * Spezialfall wenn zusaetzlich fremdsprachige texte gesucht werden.
	 * 
	 * Alle Text-Resources werden neu gelesen.
	 * 
	 */
	public String get(String key, Locale locale) {
		Object obj = getProperty(key, locale);
		
		if (obj instanceof String) {
			String s = (String) obj;
			return s;
		}
		else return ReportHelper.format(obj);
	}

	/**
	 * Ein Object-Value aus den Key/Values holen. 
	 * Liefert null, wenn kein Wert gefunden wurde.
	 * 
	 * Hier wird nur im lokalen Bestand gesucht, nicht in den mit der Application bereitgestellten Resourcen
	 *  
	 * @param key
	 * @return
	 */
	public Object getAsObject(String key){
		return properties.get(key);
	}
	
	

	/**
	 * Initialisiert die DataModelReflectoren und startet den Report. 
	 * @param pdf 
	 * @throws ReportException
	 */
	public void run(ReportType type) throws ReportException {
        try {
        	dataModelReflectors.get(0).init();
        	
        	if (dataModelReflectors.size() > 1) {
        		
        		if (type == ReportType.XLS) {
        			ExcelGenerator.generateMultiDocument(dataModelReflectors, outputStream, this);
        		}
        		else {
        			PdfGenerator.generateMultiDocument(dataModelReflectors, outputStream, this);
        		}
        	}
        	else {
        		if (type == ReportType.XLS) {
        			ExcelGenerator.generate(dataModelReflectors.get(0), outputStream, this);
        		}
        		else {
        			PdfGenerator.generateMultiDocument(dataModelReflectors, outputStream, this);
        		}
        	}
        }
        catch (FileNotFoundException e) {
            throw new ReportException("OutputStream not found!", e);
        }
        catch (IOException e) {
            throw new ReportException("A IOException occured!", e );
        }
	}
	
	/**
	 * Setzt die Locale für den Report
	 * @param locale
	 */
	public void setLocale(Locale locale) {
		this.locale = locale;
	}

	/**
	 * Liefert die aktuelle Locale unter der der Report laeuft
	 * @return
	 */
	public Locale getLocale() {
		return locale;
	}

	
	/*
	 * 
	 */
	private ReportBase getBase(String reportName) throws ReportException {
        try {
        	InputStream str = null;
        	Locale loc =  getLocale();
        	
        	if (loc != null) {
        		log.debug("Languagesettings:");
        		log.debug(" Country: " +loc.getCountry());
        		log.debug(" Language: " +loc.getLanguage());
        		
        		String[] rep = reportName.split("\\.");
        		
        		reportName = rep[0] + "_" + loc.getLanguage() + "_" + loc.getCountry() + "."  +rep[1];
        		str = Thread.currentThread().getContextClassLoader().getResourceAsStream(reportName);
        		
        		if (str == null) {
        			reportName = rep[0] + "_" + loc.getLanguage() + "."  +rep[1];
        			str = Thread.currentThread().getContextClassLoader().getResourceAsStream(reportName);
        			
        			if (str == null) {
            			reportName = rep[0] + "."  +rep[1];
            			str = Thread.currentThread().getContextClassLoader().getResourceAsStream(reportName);
            		}
        		}
        	}
        	if (str == null ) {
        		throw new ReportException("Report definition not found: " + reportName);
        	}
            //InputStream str = Thread.currentThread().getContextClassLoader().getResourceAsStream(reportName);
            
            URL surl = Thread.currentThread().getContextClassLoader().getResource("XLSReport.xsd");
            
            SchemaFactory sf = SchemaFactory.newInstance(W3C_XML_SCHEMA);
            Schema s = sf.newSchema( surl);
            Unmarshaller unmarshaller = JAXBContext.newInstance("de.mgi.mms.ufm2.reporting").createUnmarshaller();
            unmarshaller.setSchema(s);
            ReportBase reportBase = (ReportBase) unmarshaller.unmarshal(str);
            
            return reportBase;
        }
        catch (SAXException e) {
            throw new ReportException("DOM_Processing failed!", e);
        }
        catch (JAXBException e) {
        	throw new ReportException("JAXB_Processing failed!", e);
        }
    }

	/**
	 * Ein Boolean-Value aus den Key/Values holen. 
	 * Liefert null, wenn kein Wert gefunden wurde oder nicht vom Typ Boolean ist.
	 * 
	 * Hier wird nur im lokalen Bestand gesucht, nicht in den mit der Application bereitgestellten Resourcen
	 *  
	 * @param key
	 * @return
	 */
	public boolean getAsBoolean(String key) {
		if (contains(key)) {
			try {
				Boolean bo = (Boolean)getAsObject(key);
				return bo;
			} catch (Exception e) {
				return false;
			}
		}
		return false;
	}

	/**
	 * Ein Integer-Value aus den Key/Values holen. 
	 * Liefert null, wenn kein Wert gefunden wurde oder nicht vom Typ Integer ist.
	 * 
	 * Hier wird nur im lokalen Bestand gesucht, nicht in den mit der Application bereitgestellten Resourcen
	 *  
	 * @param key
	 * @return
	 */
	public Integer getAsInteger(String key) {
		if (contains(key)) {
			try {
				Integer bo = (Integer)getAsObject(key);
				return bo;
			} catch (Exception e) {
				log.error("Could not cast property "+key+" to Integer!");
				return null;
			}
		}
		return null;
	}

	/**
	 * Ein Float-Value aus den Key/Values holen. 
	 * Liefert null, wen
	 * Hier wird nur im lokalen Bestand gesucht, nicht in den mit der Application bereitgestellten Resourcen
	 * @param key
	 * @return
	 */
	public Float getAsFloat(String key) {
		if (contains(key)) {
			try {
				Float bo = (Float)getAsObject(key);
				return bo;
			} catch (Exception e) {
				log.error("Could not cast property "+key+" to Float!");
				return null;
			}
		}
		return null;
	}

	/**
	 * Fügt einen ReportListener zur Überwachung des Report hinzu
	 * @param reportListener
	 */
	public synchronized void addListener(ReportListener reportListener){
		if (!listener.contains(reportListener)){
			listener.add(reportListener);
		}
	}
	
	/**
	 * Pruefung auf vorhandene Listener
	 * @return
	 */
	public boolean hasListener(){
		return !listener.isEmpty();
	}

	/**
	 * 
	 * @param event
	 */
	public synchronized void fireBeforeHeadReportEvent(ReportEvent event) {
		for (ReportListener lis : listener) {
			lis.beforeHead(event);
		}
	}

	/**
	 * Setzt den aktuellen Report
	 * @param report
	 * @throws ReportException
	 */
	public void setCurrentReport(Report report) throws ReportException {
		if(report == null){
			throw new ReportException("Current report can't be null!");
		}
		this.currentReport = report;
	}
	
	/**
	 * Liefert den aktuellen Report 
	 * @return
	 */
	public Report getCurrentReport(){
		return this.currentReport;
	}
}
