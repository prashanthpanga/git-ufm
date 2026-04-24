package de.mgi.mms.ufm2.reporting.core;

import java.util.Locale;

import de.mgi.mms.ufm2.reporting.Formatter;
import de.mgi.mms.ufm2.reporting.HeaderColumn;

public interface PropertyResolver {
	String get(String key, Locale locale);
	String get(String key);
	Object getAsObject(String key);
	
}
