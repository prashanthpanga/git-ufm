package de.mgi.mms.ufm2.reporting.impl;

import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;

import de.mgi.mms.ufm2.reporting.core.DataModelReflector;
import de.mgi.mms.ufm2.reporting.core.HeaderDataReflector;
import de.mgi.mms.ufm2.reporting.core.ReportContext;

public class ReportContextImpl implements ReportContext {

    /**
     * 
     */
    private static final long serialVersionUID = 6242968526736845793L;

    private List<DataModelReflector<?>> dataModelReflectorList; 
    
    private List<HeaderDataReflector> headerDataReflectorList;
    
    private Map<String , Object> reportProperties;
    
    private boolean initialized = false;

    /**
     * 
     */
    public ReportContextImpl() {
        init();
    }
    
    /*
     * Init if needed
     */
    private void init() {
        if (!initialized) {
            dataModelReflectorList = new ArrayList<DataModelReflector<?>>();
            headerDataReflectorList = new ArrayList<HeaderDataReflector>();
            reportProperties = new HashMap<String, Object>();
            initialized = true;
        }
    }
    
    /*
     * (non-Javadoc)
     * @see de.mgi.mms.ufm2.reporting.ReportContext#getDataModeReflectors()
     */
    public List<DataModelReflector<?>> getDataModeReflectors() {
        return dataModelReflectorList;
    }

    /*
     * (non-Javadoc)
     * @see de.mgi.mms.ufm2.reporting.ReportContext#getHeaderDataReflectors()
     */
    public List<HeaderDataReflector> getHeaderDataReflectors() {
        return headerDataReflectorList;
    }

    /*
     * (non-Javadoc)
     * @see de.mgi.mms.ufm2.reporting.ReportContext#getProperty(java.lang.String)
     */
    public Object getProperty(String key) {
        return reportProperties.get(key);
    }

    /*
     * (non-Javadoc)
     * @see de.mgi.mms.ufm2.reporting.ReportContext#putProperty(java.lang.String, java.lang.Object)
     */
    public void putProperty(String key, Object value) {
        reportProperties.put(key, value);
    }

}
