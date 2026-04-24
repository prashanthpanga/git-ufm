package de.mgi.mms.ufm2.reporting.core;

import java.io.Serializable;
import java.util.List;

/**
 * Context zur Übergabe an den Reportgenerator. Enthält die Data und HeaderReflectoren  sowie die die Daten und weitere Properties.
 * @author Hartmut.Kalk
 *
 */
public interface ReportContext extends Serializable {

        
    /**
     * Liefert alle <code>DataModelReflector</code> als List. Jeder DataModelReflector ist für eine Block im Report vorgesehen. 
     * @return
     */
    List<DataModelReflector<?>> getDataModeReflectors();
    /**
     * Liefert alle <code>HeaderDateReflector</code> als List
     * Zu jedem Block im Report gehört ein Header.
     * @return
     */
    List<HeaderDataReflector> getHeaderDataReflectors();
    
    /**
     * Liefert ein Report-Property. Diese Properties können in der Reportbeschreibung verwendet werden.
     * @param key
     * @return
     */
    Object getProperty(String key);
    
    /**
     * Legt eine Key/Value-Paar im Context ab.
     * @param key
     * @param value
     */
    void putProperty(String key, Object value);
    
    
}
