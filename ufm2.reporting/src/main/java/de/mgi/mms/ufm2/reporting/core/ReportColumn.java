package de.mgi.mms.ufm2.reporting.core;

public class ReportColumn {
	
	public static final int ALIGN_LEFT = 1;
	public static final int ALIGN_CENTER = 2;
	public static final int ALIGN_RIGHT = 3;
	
	private int columnOrder;
	private String headerName;
	private String secondHeaderName;
	private float columnWidth;
	private boolean noHeaderWrap;
	private int colspan;
	private int alignment;
	private String numberFormatPattern;
	
	public ReportColumn(int columnOrder, String headerName, float columnWidth) {
		this.columnOrder = columnOrder;
		this.headerName = headerName;
		this.columnWidth = columnWidth;
		
		//Standardwerte
		this.alignment = ALIGN_LEFT;
		this.noHeaderWrap = true;
		this.colspan = 1;
		this.numberFormatPattern = "";
		this.secondHeaderName = null;
	}
	
	public ReportColumn(int columnOrder, String headerName, String secondHeaderName, float columnWidth) {
		this.columnOrder = columnOrder;
		this.headerName = headerName;
		this.secondHeaderName = secondHeaderName;
		this.columnWidth = columnWidth;
		
		//Standardwerte
		this.alignment = ALIGN_LEFT;
		this.noHeaderWrap = true;
		this.colspan = 1;
		this.numberFormatPattern = "";
	}
	
	public ReportColumn(int columnOrder, String headerName, String secondHeaderName, float columnWidth, int alignment) {
		this.columnOrder = columnOrder;
		this.headerName = headerName;
		this.secondHeaderName = secondHeaderName;
		this.columnWidth = columnWidth;
		this.alignment = alignment;
		
		//Standardwerte
		this.noHeaderWrap = true;
		this.colspan = 1;
		this.numberFormatPattern = "";
	}
	
	public ReportColumn(int columnOrder, String headerName, String secondHeaderName, float columnWidth, boolean noHeaderWrap, int alignment) {
		this.columnOrder = columnOrder;
		this.headerName = headerName;
		this.secondHeaderName = secondHeaderName;
		this.columnWidth = columnWidth;
		this.noHeaderWrap = noHeaderWrap;
		this.alignment = alignment;
		
		//Standardwerte
		this.colspan = 1;
		this.numberFormatPattern = "";
	}

	public int getColumnOrder() {
		return columnOrder;
	}

	public void setColumnOrder(int columnOrder) {
		this.columnOrder = columnOrder;
	}

	public float getColumnWidth() {
		return columnWidth;
	}

	public void setColumnWidth(float columnWidth) {
		this.columnWidth = columnWidth;
	}

	public boolean isNoHeaderWrap() {
		return noHeaderWrap;
	}

	public void setNoHeaderWrap(boolean noHeaderWrap) {
		this.noHeaderWrap = noHeaderWrap;
	}

	public int getColspan() {
		return colspan;
	}

	public void setColspan(int colspan) {
		this.colspan = colspan;
	}

	public int getAlignment() {
		return alignment;
	}

	public void setAlignment(int alignment) {
		this.alignment = alignment;
	}

	public String getNumberFormatPattern() {
		return numberFormatPattern;
	}

	public void setNumberFormatPattern(String numberFormatPattern) {
		this.numberFormatPattern = numberFormatPattern;
	}

	public String getHeaderName() {
		return headerName;
	}

	public void setHeaderName(String headerName) {
		this.headerName = headerName;
	}
	
	public String getSecondHeaderName() {
		return secondHeaderName;
	}

	public void setSecondHeaderName(String secondHeaderName) {
		this.secondHeaderName = secondHeaderName;
	}
}