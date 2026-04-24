package de.mgi.mms.ufm2.reporting.core;



import de.mgi.mms.ufm2.reporting.Report;
import de.mgi.mms.ufm2.reporting.ReportBase;

public class ReportEvent {
	
	private boolean skipProcessing = false;
	
	
	public ReportBase base;
	public Report report;
	public ReportType reportType;
	public DataModelReflector<?> currentModel;
	
	
	
	public boolean isSkipProcessing() {
		return skipProcessing;
	}
	public void setSkipProcessing(boolean skipProcessing) {
		this.skipProcessing = skipProcessing;
	}
	@Override
	public String toString() {
		return "ReportEvent [skipProcessing=" + skipProcessing + ", base="
				+ base + ", report=" + report + ", reportType=" + reportType
				+ ", currentModel=" + currentModel + "]";
	}
	
	
	
}
