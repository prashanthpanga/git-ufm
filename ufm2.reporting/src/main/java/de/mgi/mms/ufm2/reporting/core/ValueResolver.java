package de.mgi.mms.ufm2.reporting.core;

import de.mgi.mms.ufm2.reporting.HeaderColumn;

/**
 * Resolve value for a report column. 
 * @author Hartmut.Kalk
 */
public interface ValueResolver {
    /**
     * 
     * @param column
     * @return
     */
    String resolveValue(HeaderColumn column);
       
}
