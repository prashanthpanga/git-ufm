package de.mgi.mms.ufm2.reporting.core;

import java.util.List;

/**
 * Representation of merged header data (cell-binding) for Excel-documents.
 * 
 * @author dcaumanns
 *
 */
public class ExcelMergedHeaderDataReflector {
	
	int firstHeaderRowIndex = 0;
	int furtherHeaderRowsIndexToAdd = 0;
	List<short[]> startAndEndColumns;
	
	public int getFirstHeaderRowIndex() {
		return firstHeaderRowIndex;
	}
	public void setFirstHeaderRowIndex(int firstHeaderRowIndex) {
		this.firstHeaderRowIndex = firstHeaderRowIndex;
	}
	public int getFurtherHeaderRowsIndexToAdd() {
		return furtherHeaderRowsIndexToAdd;
	}
	public void setFurtherHeaderRowsIndexToAdd(int furtherHeaderRowsIndexToAdd) {
		this.furtherHeaderRowsIndexToAdd = furtherHeaderRowsIndexToAdd;
	}
	public List<short[]> getStartAndEndColumns() {
		return startAndEndColumns;
	}
	public void setStartAndEndColumns(List<short[]> startAndEndColumns) {
		this.startAndEndColumns = startAndEndColumns;
	}
}