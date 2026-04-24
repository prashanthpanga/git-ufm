import java.io.File;
import java.io.FileNotFoundException;
import java.io.FileOutputStream;
import java.io.IOException;
import java.io.InputStream;
import java.math.BigDecimal;
import java.net.URL;
import java.util.ArrayList;
import java.util.Collection;
import java.util.Date;
import java.util.HashMap;
import java.util.Iterator;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Set;


import javax.xml.bind.JAXBContext;
import javax.xml.bind.JAXBException;
import javax.xml.bind.Unmarshaller;
import javax.xml.validation.Schema;
import javax.xml.validation.SchemaFactory;

import org.apache.commons.logging.Log;
import org.apache.commons.logging.LogFactory;
import org.apache.log4j.PropertyConfigurator;
import org.apache.log4j.xml.DOMConfigurator;
import org.codehaus.jackson.map.ObjectMapper;
import org.xml.sax.SAXException;

import de.mgi.mms.ufm2.reporting.Column;

import de.mgi.mms.ufm2.reporting.Report;
import de.mgi.mms.ufm2.reporting.ReportBase;
import de.mgi.mms.ufm2.reporting.core.DataModelReflector;
import de.mgi.mms.ufm2.reporting.core.HeaderDataReflector;
import de.mgi.mms.ufm2.reporting.core.ReportEvent;
import de.mgi.mms.ufm2.reporting.core.ReportException;
import de.mgi.mms.ufm2.reporting.core.ReportGenerator;
import de.mgi.mms.ufm2.reporting.core.ReportHelper;
import de.mgi.mms.ufm2.reporting.core.ReportListener;
import de.mgi.mms.ufm2.reporting.core.ReportType;
import vo.ReportDataVO;

import junit.framework.TestCase;


public class ReportTest extends TestCase {

    static final String W3C_XML_SCHEMA = "http://www.w3.org/2001/XMLSchema";
    private static final Log log = LogFactory.getLog(ReportGenerator.class);
    
    private ReportBase base;
    
    
    private static class SupplierDeliveryGroup {
    	Integer supplierNumber;
    	Date deliverydate;
    	Date orderDate;
    };
    
    
    public ReportTest(String name) {
        super(name);
    }

    protected void setUp() throws Exception {
        super.setUp();
        DOMConfigurator.configure(Thread.currentThread().getContextClassLoader().getResource("log4j.xml"));
        try {
            InputStream str = Thread.currentThread().getContextClassLoader().getResourceAsStream("Paxd.xml");
            URL surl = Thread.currentThread().getContextClassLoader().getResource("XLSReport.xsd");
            
            SchemaFactory sf = SchemaFactory.newInstance(W3C_XML_SCHEMA);
            Schema s = sf.newSchema( surl);
            Unmarshaller unmarshaller = JAXBContext.newInstance("de.mgi.mms.ufm2.reporting").createUnmarshaller();
            unmarshaller.setSchema(s);
            ReportBase reportBase = (ReportBase) unmarshaller.unmarshal(str);

           
            base = reportBase;
            assertNotNull("Report ist nicht definiert", base );
        }
        catch (JAXBException e) {
            e.printStackTrace();
            this.fail(e.getMessage());
        }
     }
 
    
    
    private ReportBase getBase(String reportName) {
        try {
            InputStream str = Thread.currentThread().getContextClassLoader().getResourceAsStream(reportName);
            URL surl = Thread.currentThread().getContextClassLoader().getResource("XLSReport.xsd");
            
            SchemaFactory sf = SchemaFactory.newInstance(W3C_XML_SCHEMA);
            Schema s = sf.newSchema( surl);
            Unmarshaller unmarshaller = JAXBContext.newInstance("de.mgi.mms.ufm2.reporting").createUnmarshaller();
            unmarshaller.setSchema(s);
            ReportBase reportBase = (ReportBase) unmarshaller.unmarshal(str);
            
            return reportBase;
        }
        catch (SAXException e) {
            // TODO Auto-generated catch block
            e.printStackTrace();
        }
        catch (JAXBException e) {
            // TODO Auto-generated catch block
            e.printStackTrace();
        }
        
        return null;
        
    }
    
    /*public void testExpression(){
    	ReportHelper.format("DIES IST EIN #{V1} TEST und \n kann mit Variable #{V2} bedient werden!", null, null);
    }*/
    
    /*
     * 
     */
    private List<TestVO> testData(String ext){
        List<TestVO> result = new ArrayList<TestVO>();
        for (int i = 0; i < 10; i++) {
            TestVO t = new TestVO();
            t.setFirma("Firma " + ext + " - " + i);
            t.setSitz("Ort " + ext + "-" + i);
            t.setFoundedAt(new Date( (long)( System.currentTimeMillis()-i*i*Math.PI * 100000 * i)) );
            
            List<DetailVO> detail = new ArrayList<DetailVO>();
            for (int j = 0; j < 8; j++) {
                DetailVO d = new DetailVO();
                d.setName("Name " + i + " " + j);
                d.setVorname("Vorname " + i + " " + j);
                d.setAlter(new BigDecimal("" + i + j));
                d.setStore("Store " + j);
                detail.add(d);
            }
            t.setAngestellte(detail);
            result.add(t);
        }
        return result;
    }
    
    
    
    public void testObjectMapper(){
    	
    	ObjectMapper mapper = new ObjectMapper();
    	Map<String, Object> map = mapper.convertValue(testData("EE").get(0), Map.class);
    	log.info(map);
    	
    	Set<String> keys =  map.keySet();
    	for (String string : keys) {
			Object obj = map.get(string);
			log.info("K:" + string + " O:" + obj);
		}
    	
    }
    
    
    @Deprecated
    public void testDynamicColumnReport() {
    	URL url = Thread.currentThread().getContextClassLoader().getResource("log4j.xml");
    	DOMConfigurator.configure(url);
        
        try {
        	
        	ReportListener lis = new ReportListener() {
				public int beforeHead(ReportEvent event) {
					log.info(event);
					event.setSkipProcessing(false);
					log.info(event);
					
					return 0;
				}
			};
        	
        	// Outputziel festlegen
            FileOutputStream fos = new FileOutputStream("./test.xls");
            // ReportGenerator erstellen, nutzt die Meta-Beschreibung StoreOrderQuantity.xml, diese muss im Classpath liegen
            ReportGenerator gen = new ReportGenerator("StoreOrderQuantity.xml",  new Locale("de", "DE"), fos);
            
            gen.addListener(lis);
            // Hinzufügen eigener Resoursen, man ist nicht auf Texte beschränkt alle serialisierbaren Objecte sind möglich 
            gen.add("dddd.1", "Mein Wert (key)"); 
            // Text-Resourcen (z.B. I18N Property-Files)  
            gen.addResource("test"); // Hier wird versucht die test.properties zu laden
            gen.addResource("test", new Locale("en", "US"));
            
            log.info(gen.get("mein.erster.key", new Locale("en", "US")));
            log.info(gen.get("mein.erster.key"));
            
            // Das Datenmodel hinzufügen, "SOQ" bezeichnet den, in den Meta-Beschreibung erstellten Block
            HeaderDataReflector hdr = new HeaderDataReflector();
            hdr.setDeliveryDate(new Date());
            hdr.setOrderStatus("TEST");
            hdr.setSlNumberAndStoreID("1234");
            
            
            
            DataModelReflector<TestVO> ref = new DataModelReflector<TestVO>(testData("Eins"), "SOQ");
            ref.addAdditionalProperties(hdr);
           
            gen.addDataModelReflector(ref);
            // ... und eine zeiten 
            gen.addDataModelReflector(new DataModelReflector<TestVO>(testData("Zwei"), "SOQ"));
            
            
            gen.add("slNumber", Integer.valueOf(1000));
            // und jetzt starten
            gen.run(ReportType.XLS);
        }
        catch (FileNotFoundException e) {
            e.printStackTrace();
        }
        catch (IOException e) {
            e.printStackTrace();
        } catch (ReportException e) {
			e.printStackTrace();
		}
        
    }
    
    @Deprecated
    private  void untestDynamicColumnReport2() {
    	URL url = Thread.currentThread().getContextClassLoader().getResource("log4j.xml");
    	DOMConfigurator.configure(url);
        
        try {
        	
        	ReportListener lis = new ReportListener() {
				public int beforeHead(ReportEvent event) {
					log.info(event);
					event.setSkipProcessing(false);
					log.info(event);
					
					return 0;
				}
			};
			
			List<ReportDataVO> data = new ArrayList<ReportDataVO>();
			data = new ObjectMapper().readValue(new File("./data.json"), data.getClass());
			
			
        	
        	// Outputziel festlegen
            FileOutputStream fos = new FileOutputStream("./test.xls");
            // ReportGenerator erstellen, nutzt die Meta-Beschreibung StoreOrderQuantity.xml, diese muss im Classpath liegen
            ReportGenerator gen = new ReportGenerator("StoreOrderQuantity2.xml",  new Locale("de", "DE"), fos);
            
            gen.addListener(lis);
            // Hinzufügen eigener Resoursen, man ist nicht auf Texte beschränkt alle serialisierbaren Objecte sind möglich 
            gen.add("dddd.1", "Mein Wert (key)"); 
            // Text-Resourcen (z.B. I18N Property-Files)  
            gen.addResource("reports"); // Hier wird versucht die test.properties zu laden
            gen.addResource("reports", new Locale("en", "US"));
            
            gen.addResource("resources"); // Hier wird versucht die test.properties zu laden
            gen.addResource("resources", new Locale("en", "US"));
           
            
            gen.addResource("common"); // Hier wird versucht die test.properties zu laden
            gen.addResource("common", new Locale("en", "US"));
           
            
            // Das Datenmodel hinzufügen, "SOQ" bezeichnet den, in den Meta-Beschreibung erstellten Block
            HeaderDataReflector hdr = new HeaderDataReflector();
            hdr.setDeliveryDate(new Date());
            hdr.setOrderStatus("TEST");
            hdr.setSlNumberAndStoreID("1234");
            
            
            
            DataModelReflector<ReportDataVO> ref = new DataModelReflector<ReportDataVO>(data, "SOQ");
            ref.addAdditionalProperties(hdr);
           
            gen.addDataModelReflector(ref);
            gen.add("slNumber", Integer.valueOf(1000));
            // und jetzt starten
            gen.run(ReportType.XLS);
        }
        catch (FileNotFoundException e) {
            e.printStackTrace();
        }
        catch (IOException e) {
            e.printStackTrace();
        } catch (ReportException e) {
			e.printStackTrace();
		}
        
    }
    
    public void testPaxd() {
    	URL url = Thread.currentThread().getContextClassLoader().getResource("log4j.xml");
    	DOMConfigurator.configure(url);
        
        try {
        	
        	ReportListener lis = new ReportListener() {
				public int beforeHead(ReportEvent event) {
					log.info(event);
					event.setSkipProcessing(false);
					log.info(event);
					
					return 0;
				}
			};
			
			List<ReportDataVO> data = new ArrayList<ReportDataVO>();
			URL jsonurl = Thread.currentThread().getContextClassLoader().getResource("./soq.json");
			data = new ObjectMapper().readValue(jsonurl, data.getClass());
			
			
			Map<SupplierDeliveryGroup, List<ReportDataVO>> groupedMap = new HashMap<ReportTest.SupplierDeliveryGroup, List<ReportDataVO>>();
			
			for (Iterator iterator = data.iterator(); iterator.hasNext();) {
				ReportDataVO vo = new ObjectMapper().convertValue(iterator.next(), ReportDataVO.class);
				SupplierDeliveryGroup sg = new SupplierDeliveryGroup();
				sg.supplierNumber = vo.getSupplierNumber();
				sg.deliverydate = vo.getDeliveryDate();
				List<ReportDataVO> lvo = groupedMap.get(sg);
				if(lvo == null){
					lvo = new ArrayList<ReportDataVO>();
					groupedMap.put(sg, lvo);
				}
				lvo.add(vo);
			}
			
        	// Outputziel festlegen
            FileOutputStream fos = new FileOutputStream("./testPaxd.xls");
            // ReportGenerator erstellen, nutzt die Meta-Beschreibung StoreOrderQuantity.xml, diese muss im Classpath liegen
            ReportGenerator gen = new ReportGenerator("Paxd.xml",  new Locale("de", "DE"), fos);
            
            gen.addListener(lis);
             
            // Text-Resourcen (z.B. I18N Property-Files)  
            gen.addResource("reports"); // Hier wird versucht die test.properties zu laden
            gen.addResource("reports", new Locale("en", "US"));
            
            gen.addResource("resources"); // Hier wird versucht die test.properties zu laden
            gen.addResource("resources", new Locale("en", "US"));
            
            gen.addResource("common"); // Hier wird versucht die test.properties zu laden
            gen.addResource("common", new Locale("en", "US"));
           
            Set<SupplierDeliveryGroup> sdgSet = groupedMap.keySet();
            for (SupplierDeliveryGroup supplierDeliveryGroup : sdgSet) {
            	List<ReportDataVO> list =groupedMap.get(supplierDeliveryGroup);
				// Das Datenmodel hinzufügen, "SOQ" bezeichnet den, in den Meta-Beschreibung erstellten Block
            	ReportDataVO vo = list.get(0);
            	
            	HeaderDataReflector hdr = new HeaderDataReflector();
            	hdr.setDeliveryDate(supplierDeliveryGroup.deliverydate);
            	hdr.setSupplierNumber(supplierDeliveryGroup.supplierNumber.toString());
            	hdr.setSupplierName(vo.getSupplierName());
            	
            	DataModelReflector<ReportDataVO> ref = new DataModelReflector<ReportDataVO>(list, "PAXD");
            	ref.addAdditionalProperties(hdr);
            	
            	gen.addDataModelReflector(ref);
            }
            
            // und jetzt starten
            gen.run(ReportType.XLS);
        }
        catch (FileNotFoundException e) {
            e.printStackTrace();
        }
        catch (IOException e) {
            e.printStackTrace();
        } catch (ReportException e) {
			e.printStackTrace();
		}
        
    }
    
    
    public void testDevList() {
    	URL url = Thread.currentThread().getContextClassLoader().getResource("log4j.xml");
    	DOMConfigurator.configure(url);
        
        try {
        	
        	ReportListener lis = new ReportListener() {
				public int beforeHead(ReportEvent event) {
					log.info(event);
					event.setSkipProcessing(false);
					log.info(event);
					
					return 0;
				}
			};
			
			List<ReportDataVO> data = new ArrayList<ReportDataVO>();
			data = new ObjectMapper().readValue(new File("./data.json"), data.getClass());
			
			
			Map<SupplierDeliveryGroup, List<ReportDataVO>> groupedMap = new HashMap<ReportTest.SupplierDeliveryGroup, List<ReportDataVO>>();
			
			for (Iterator iterator = data.iterator(); iterator.hasNext();) {
				ReportDataVO vo = new ObjectMapper().convertValue(iterator.next(), ReportDataVO.class);
				SupplierDeliveryGroup sg = new SupplierDeliveryGroup();
				sg.supplierNumber = vo.getSupplierNumber();
				sg.deliverydate = vo.getDeliveryDate();
				List<ReportDataVO> lvo = groupedMap.get(sg);
				if(lvo == null){
					lvo = new ArrayList<ReportDataVO>();
					groupedMap.put(sg, lvo);
				}
				lvo.add(vo);
			}
			
        	// Outputziel festlegen
            FileOutputStream fos = new FileOutputStream("./testPaxd.xls");
            // ReportGenerator erstellen, nutzt die Meta-Beschreibung StoreOrderQuantity.xml, diese muss im Classpath liegen
            ReportGenerator gen = new ReportGenerator("Paxd.xml",  new Locale("de", "DE"), fos);
            
            gen.addListener(lis);
             
            // Text-Resourcen (z.B. I18N Property-Files)  
            gen.addResource("reports"); // Hier wird versucht die test.properties zu laden
            gen.addResource("reports", new Locale("en", "US"));
            
            gen.addResource("resources"); // Hier wird versucht die test.properties zu laden
            gen.addResource("resources", new Locale("en", "US"));
            
            gen.addResource("common"); // Hier wird versucht die test.properties zu laden
            gen.addResource("common", new Locale("en", "US"));
           
            Set<SupplierDeliveryGroup> sdgSet = groupedMap.keySet();
            for (SupplierDeliveryGroup supplierDeliveryGroup : sdgSet) {
            	List<ReportDataVO> list =groupedMap.get(supplierDeliveryGroup);
				// Das Datenmodel hinzufügen, "SOQ" bezeichnet den, in den Meta-Beschreibung erstellten Block
            	ReportDataVO vo = list.get(0);
            	
            	HeaderDataReflector hdr = new HeaderDataReflector();
            	hdr.setDeliveryDate(supplierDeliveryGroup.deliverydate);
            	hdr.setSupplierNumber(supplierDeliveryGroup.supplierNumber.toString());
            	hdr.setSupplierName(vo.getSupplierName());
            	
            	DataModelReflector<ReportDataVO> ref = new DataModelReflector<ReportDataVO>(list, "PAXD");
            	ref.addAdditionalProperties(hdr);
            	
            	gen.addDataModelReflector(ref);
            }
            
            // und jetzt starten
            gen.run(ReportType.XLS);
        }
        catch (FileNotFoundException e) {
            e.printStackTrace();
        }
        catch (IOException e) {
            e.printStackTrace();
        } catch (ReportException e) {
			e.printStackTrace();
		}
        
    }
    
    
    public void testSoq() {
        URL url = Thread.currentThread().getContextClassLoader().getResource("log4j.xml");
        DOMConfigurator.configure(url);
        
        try {
            
            ReportListener lis = new ReportListener() {
                public int beforeHead(ReportEvent event) {
                    log.info(event);
                    event.setSkipProcessing(false);
                    log.info(event);
                    
                    return 0;
                }
            };
            
            List<ReportDataVO> data = new ArrayList<ReportDataVO>();
            URL jsonurl = Thread.currentThread().getContextClassLoader().getResource("./soq.json");
            data = new ObjectMapper().readValue(jsonurl, data.getClass());
            
            
                     
            // Outputziel festlegen
            FileOutputStream fos = new FileOutputStream("./testsoq.xls");
            // ReportGenerator erstellen, nutzt die Meta-Beschreibung StoreOrderQuantity.xml, diese muss im Classpath liegen
            ReportGenerator gen = new ReportGenerator("Soq.xml",  new Locale("de", "DE"), fos);
            
            gen.addListener(lis);
             
            // Text-Resourcen (z.B. I18N Property-Files)  
            gen.addResource("reports"); // Hier wird versucht die test.properties zu laden
            gen.addResource("reports", new Locale("en", "US"));
            
            gen.addResource("resources"); // Hier wird versucht die test.properties zu laden
            gen.addResource("resources", new Locale("en", "US"));
            
            gen.addResource("common"); // Hier wird versucht die test.properties zu laden
            gen.addResource("common", new Locale("en", "US"));
           
           
                
               
                
                HeaderDataReflector hdr = new HeaderDataReflector();
                                
                DataModelReflector<ReportDataVO> ref = new DataModelReflector<ReportDataVO>(data, "SOQ");
                ref.addAdditionalProperties(hdr);
                
                gen.addDataModelReflector(ref);
         
            
            // und jetzt starten
            gen.run(ReportType.XLS);
        }
        catch (FileNotFoundException e) {
            e.printStackTrace();
        }
        catch (IOException e) {
            e.printStackTrace();
        } catch (ReportException e) {
            e.printStackTrace();
        }
        
    }
    
    @Deprecated
    public void testPdfReport() {
    	URL url = Thread.currentThread().getContextClassLoader().getResource("log4j.xml");
    	DOMConfigurator.configure(url);
        
        try {
        	
        	ReportListener lis = new ReportListener() {
				public int beforeHead(ReportEvent event) {
					log.info(event);
					event.setSkipProcessing(false);
					log.info(event);
					
					return 0;
				}
			};
        	
        	// Outputziel festlegen
            FileOutputStream fos = new FileOutputStream("./test_dyn.pdf");
            // ReportGenerator erstellen, nutzt die Meta-Beschreibung StoreOrderQuantity.xml, diese muss im Classpath liegen
            ReportGenerator gen = new ReportGenerator("PDFTest.xml",  new Locale("de", "DE"), fos);
            
            gen.addListener(lis);
            // Hinzufügen eigener Resoursen, man ist nicht auf Texte beschränkt alle serialisierbaren Objecte sind möglich 
            gen.add("dddd.1", "Mein Wert (key)"); 
            // Text-Resourcen (z.B. I18N Property-Files)  
            gen.addResource("test"); // Hier wird versucht die test.properties zu laden
            gen.addResource("test", new Locale("en", "US"));
            
            log.info(gen.get("mein.erster.key", new Locale("en", "US")));
            log.info(gen.get("mein.erster.key"));
            
            // Das Datenmodel hinzufügen, "SOQ" bezeichnet den, in den Meta-Beschreibung erstellten Block
            HeaderDataReflector hdr = new HeaderDataReflector();
            hdr.setDeliveryDate(new Date());
            hdr.setOrderStatus("TEST");
            hdr.setSlNumberAndStoreID("1234");
            
            
            // Erste seite
            DataModelReflector<TestVO> ref = new DataModelReflector<TestVO>(testData("Eins"), "SOQ");
            ref.addAdditionalProperties(hdr);
           
            gen.addDataModelReflector(ref);
            // ... und eine zweite seite 
            gen.addDataModelReflector(new DataModelReflector<TestVO>(testData("Zwei"), "SOQ"));
            
            
            gen.add("slNumber", Integer.valueOf(1000));
            // und jetzt starten
            gen.run(ReportType.PDF);
        }
        catch (FileNotFoundException e) {
            e.printStackTrace();
        }
        catch (IOException e) {
            e.printStackTrace();
        } catch (ReportException e) {
			e.printStackTrace();
		}
        
    }
    
    
    
    @Deprecated
    public void testDynamicPDFColumnReport() {
    	URL url = Thread.currentThread().getContextClassLoader().getResource("log4j.xml");
    	DOMConfigurator.configure(url);
        
        try {
        	
        	ReportListener lis = new ReportListener() {
				
				public int beforeHead(ReportEvent event) {
					
					
					log.info(event);
					event.setSkipProcessing(false);
					log.info(event);
					
					return 0;
				}
			};
        	
        	// Outputziel festlegen
            FileOutputStream fos = new FileOutputStream("./test.pdf");
            // ReportGenerator erstellen, nutzt die Meta-Beschreibung StoreOrderQuantity.xml, diese muss im Classpath liegen
            ReportGenerator gen = new ReportGenerator("PdfTest.xml", new Locale("de", "DE"), fos);
            
            gen.addListener(lis);
            // Hinzufügen eigener Resoursen, man ist nicht auf Texte beschränkt alle serialisierbaren Objecte sind möglich 
            gen.add("dddd.1", "Mein Wert (key)"); 
            gen.add("slNumber", Integer.valueOf(12345));
            // Text-Resourcen (z.B. I18N Property-Files)  
            gen.addResource("test");
            // Das Datenmodel hinzufügen, "SOQ" bezeichnet den, in den Meta-Beschreibung erstellten Block
            HeaderDataReflector hdr = new HeaderDataReflector();
            hdr.setDeliveryDate(new Date());
            hdr.setOrderStatus("TEST");
            hdr.setSupplierName("Henkel AG");
            hdr.setSupplierStreetAddress("Henkelstrasse 21");
            
            DataModelReflector<TestVO> ref = new DataModelReflector<TestVO>(testData("Eins"), "SOQ");
            ref.addAdditionalProperties(hdr);
            ref.addCalculatedProperty("alter");
            gen.addDataModelReflector(ref);
            // ... und eine zeiten
            
            HeaderDataReflector hdr2 = new HeaderDataReflector();
            hdr2.setDeliveryDate(new Date());
            hdr2.setOrderStatus("ABGELIEFERT");
            hdr2.setSupplierName("Henkel AG");
            hdr2.setSupplierStreetAddress("Henkelstrasse 21");
            DataModelReflector<TestVO> ref2 = new DataModelReflector<TestVO>(testData("Zwei"), "SOQ");
            ref2.addAdditionalProperties(hdr2);
            gen.addDataModelReflector(ref2);
            
            
            
            // und jetz starten
            gen.run(ReportType.PDF);
        }
        catch (FileNotFoundException e) {
            e.printStackTrace();
        }
        catch (IOException e) {
            e.printStackTrace();
        } catch (ReportException e) {
			e.printStackTrace();
		}
        
    }
    
    
    
    
    public void testMapper(){
    	HeaderDataReflector hdr = new HeaderDataReflector();
        hdr.setDeliveryDate(new Date());
        hdr.setOrderStatus("TEST");
        
        
        Map<String, Object> map = ReportHelper.convertToObject(hdr, Map.class);
        log.info(map);
        
        HeaderDataReflector ss = ReportHelper.convertToObject(map, HeaderDataReflector.class);
        log.info(ss);
        
        //map.put("MeinTest", new Date());
        
        //HeaderDataReflector ss2 = ReportHelper.convertToObject(map, HeaderDataReflector.class);
        //log.info(ss2);
    	
    }

    public void testLoadReport(){
        List<Report> reportList = base.getReport();
        assertNotNull("Keine Reports definiert (<report /> fehlt)", reportList);
        
        Report report = reportList.get(0);
        assertNotNull("Report 0 nicht gefunden!", reportList);
        
    }
    
    
    protected void tearDown() throws Exception {
        super.tearDown();
    }
    
    

}


