package de.mgi.mms.ufm2.reporting.core;

import java.util.Map;

import org.apache.poi.hssf.usermodel.HSSFCellStyle;
import org.apache.poi.hssf.usermodel.HSSFSheet;

public class XlsReportEvent extends ReportEvent {
	
	public HSSFSheet sheet;
	public Map<String, HSSFCellStyle> styles;
	
	private int rowIndex;

	public int getRowIndex() {
		return rowIndex;
	}

	public void setRowIndex(int rowIndex) {
		this.rowIndex = rowIndex;
	}

	@Override
	public String toString() {
		return "XlsReportEvent [sheet=" + sheet + ", styles=" + styles
				+ ", rowIndex=" + rowIndex + ", base=" + base + ", report="
				+ report + ", reportType=" + reportType + ", currentModel="
				+ currentModel + "]";
	}
	
	
}
