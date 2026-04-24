package de.mgi.mms.ufm2.reporting.core;

import java.awt.Color;
import java.io.IOException;
import java.io.OutputStream;import java.net.URL;
import java.util.HashMap;
import java.util.Hashtable;
import java.util.List;
import java.util.Map;

import org.apache.commons.logging.Log;
import org.apache.commons.logging.LogFactory;

import com.itextpdf.text.BaseColor;
import com.itextpdf.text.Document;
import com.itextpdf.text.DocumentException;
import com.itextpdf.text.Element;
import com.itextpdf.text.Font;
import com.itextpdf.text.FontFactory;
import com.itextpdf.text.PageSize;
import com.itextpdf.text.pdf.BaseFont;
import com.itextpdf.text.pdf.PdfPCell;
import com.itextpdf.text.pdf.PdfPTable;
import com.itextpdf.text.pdf.PdfWriter;
import de.mgi.mms.ufm2.reporting.AlignRefType;
import de.mgi.mms.ufm2.reporting.Column;
import de.mgi.mms.ufm2.reporting.ColumnValue;
import de.mgi.mms.ufm2.reporting.FontName;
import de.mgi.mms.ufm2.reporting.FontStylePDF;
import de.mgi.mms.ufm2.reporting.HeaderColumn;
import de.mgi.mms.ufm2.reporting.HeaderRow;
import de.mgi.mms.ufm2.reporting.Report;
import de.mgi.mms.ufm2.reporting.ReportBase;
import de.mgi.mms.ufm2.reporting.Style;

/**
 * Generates PDF based on a DataModelReflector instance. Result is written to
 * passed outputStream.
 * 
 * @author hkalk, dcaumanns
 * 
 */
public class PdfGenerator {

	private static final Log log = LogFactory.getLog(PdfGenerator.class);

	// Default for write direction
	private static int RUN_DIRECTION = PdfWriter.RUN_DIRECTION_LTR;

	private static Style DEFAULT_STYLE;

	static {
		DEFAULT_STYLE = new Style();
		DEFAULT_STYLE.setName("DEFAULT");

		Style.Font sfont = new Style.Font();
		sfont.setFontName(FontName.ARIAL);
		sfont.setPoint((short) 8);
		sfont.setFontStylePDF(FontStylePDF.NORMAL);
		DEFAULT_STYLE.setFont(sfont);

		DEFAULT_STYLE.setBorder((short) 1);
		DEFAULT_STYLE.setHalign(AlignRefType.LEFT);
	}

	public static void setRunDirection(int runDirection) {
		RUN_DIRECTION = runDirection;
	}

	public static int getRunDirection() {
		return RUN_DIRECTION;
	}

	public static void generateMultiDocument(
			List<DataModelReflector<?>> dataModelReflectors,
			OutputStream outputStream, ReportGenerator generator)
			throws IOException, ReportException {

		// creating the document
		Document document = new Document(PageSize.A4.rotate());
		document.setMargins(19, 19, 185, 70);
		ReportBase base = generator.getBase();

		Map<String, Font> fonts = initStyles(base);

		int MAX_ROWS_PER_PAGE = 0;

		if (generator.contains("orderComment")) {
			String[] textarray = ((String) generator.get("orderComment"))
					.split("@");
			MAX_ROWS_PER_PAGE = 15 - textarray.length;

			if (textarray != null && textarray.length < 1)
				MAX_ROWS_PER_PAGE = 15;
		} else {
			MAX_ROWS_PER_PAGE = 15;
		}

		try {
			// creating the writer
			PdfWriter writer = PdfWriter.getInstance(document, outputStream);
			writer.setRunDirection(RUN_DIRECTION);
			PDFHeaderAndFooterGenerator pdfHeaderAndFooterGenerator = new PDFHeaderAndFooterGenerator(
					generator, dataModelReflectors);

			if (generator.contains("title")) {
				pdfHeaderAndFooterGenerator.setTitle(generator.get("title"));
			}

			pdfHeaderAndFooterGenerator.setHeaderOnEachPage(base
					.isHeaderOnEachPage());

			pdfHeaderAndFooterGenerator.setDocumentType(generator
					.getAsInteger("documentType"));
			pdfHeaderAndFooterGenerator.setImgNameDynamicPart(generator
					.getAsInteger("imgNameDynamicPart"));
			pdfHeaderAndFooterGenerator.setComment(generator.get("comment"));
			pdfHeaderAndFooterGenerator.setCommentInEnglish(generator.get("commentInEnglish"));

			if (generator.getBase().getCountry() != null)
				pdfHeaderAndFooterGenerator.setCountry(generator.getBase()
						.getCountry().toLowerCase());

			// initializations + opening the document
			writer.setPageEvent(pdfHeaderAndFooterGenerator);

			DataModelReflector<?>[] dataModelReflectorArray = new DataModelReflector[dataModelReflectors
					.size()];
			dataModelReflectorArray = dataModelReflectors
					.toArray(dataModelReflectorArray);

			dataModelReflectorArray[0].init();
			generator.setCurrentReport(dataModelReflectorArray[0].getReport());

			document.open();

			// calculate the total number of PAges
			// int maxPages = 0;
//			for (int i = 0; i < dataModelReflectorArray.length; i++) {
//
//				List<Hashtable<String, Object>> contentGrid = dataModelReflectorArray[i]
//						.getContentHash();
//				// maxPages += contentGrid.size() / MAX_ROWS_PER_PAGE;
//			}

			// start building Pages - iterate through all suppliers
			for (int i = 0; i < dataModelReflectorArray.length; i++) {
				// Dynamische Ueberschriften wenn vorhanden
				DataModelReflector<?> model = dataModelReflectorArray[i];
				model.init();
				Report report = model.getReport();
				generator.setCurrentReport(report);

				pdfHeaderAndFooterGenerator.setTitle(report.getTitle());

				List<Hashtable<String, Object>> contentGrid = dataModelReflectorArray[i]
						.getContentHash();

				List<Column> columns = dataModelReflectorArray[i].getColumns();
				float[] columnWidths = new float[columns.size()];

				for (int colIndex = 0; colIndex < columns.size(); colIndex++) {
					// if a column is marked as hidden, set the width of the column to 0 
					// else use the width from the column property (which is either the 
					// given width from the XML file or the default width of 2000) 
					if (columnHidden(generator,columns.get(colIndex))) columnWidths[colIndex] = 0;
					else columnWidths[colIndex] = columns.get(colIndex).getWidth();
				}

				// build one supplier
				// for (int k = 0; (float) k < (float) contentGrid.size()/
				// MAX_ROWS_PER_PAGE; k++) {
				// createPDFHeader(document, RUN_DIRECTION, report, model,
				// generator, fonts, writer, mdi);

				List<Hashtable<String, Object>> contentGridPage;

				// if (contentGrid.size() > k * MAX_ROWS_PER_PAGE
				// + MAX_ROWS_PER_PAGE) {
				// contentGridPage = contentGrid.subList(k
				// * MAX_ROWS_PER_PAGE, k * MAX_ROWS_PER_PAGE
				// + MAX_ROWS_PER_PAGE);
				// } else {
				// contentGridPage = contentGrid.subList(k
				// * MAX_ROWS_PER_PAGE, contentGrid.size());
				// }

				PdfPTable pdfPTable = new PdfPTable(columns.size());
				pdfPTable.setRunDirection(RUN_DIRECTION);
				pdfPTable.setTotalWidth(document.right() - document.left());
				pdfPTable.setWidths(columnWidths);
				pdfPTable.setKeepTogether(false);
				pdfPTable.getDefaultCell().setBorder(1);

				// pdfPTable.setSpacingBefore(330f);

				pdfPTable.setWidthPercentage(98.5f); // generator.getAsFloat("tableWidthPercent"));

				// Tabellenueberschriften
				String headerName = "";

				// Ueberschriftenwechsel
				pdfPTable.setHeaderRows(1);
				for (Column col : columns) {
					ColumnValue colVal = col.getHeaderOrigin();
					headerName = model.getHeadingText(col);

					PdfPCell pdfPCell = ReportHelper.createPdfCell(
							getFont(colVal, fonts),
							getStyle(colVal, generator.getBase()), headerName,
							report, col.isWordWrap());

					// these settings are set always for table header
					// columns
					pdfPCell.setHorizontalAlignment(Element.ALIGN_CENTER);
					pdfPCell.setBackgroundColor(BaseColor.LIGHT_GRAY);

					pdfPTable.addCell(pdfPCell);
				}

				// create 2nd Headings
				if (generator.getAsBoolean("printSecondLanguageHeader") == true) {
					String secondHeaderName = "";
					// we need two table rows
					pdfPTable.setHeaderRows(2);
					// Ueberschriftenwechsel
					for (Column col : columns) {
						ColumnValue colVal = col.getHeaderOrigin();
						secondHeaderName = model
								.getSecondLanguageHeadingText(col);

						PdfPCell pdfPCell = ReportHelper.createPdfCell(
								getFont(colVal, fonts),
								getStyle(colVal, generator.getBase()),
								secondHeaderName, report, col.isWordWrap());

						// these settings are set always for table header
						// columns
						pdfPCell.setHorizontalAlignment(Element.ALIGN_CENTER);
						pdfPCell.setBackgroundColor(BaseColor.LIGHT_GRAY);
						pdfPTable.addCell(pdfPCell);
					}
				}

				// Erstellen der eigentlichen Zeilen
				for (Hashtable<String, Object> contentRow : contentGrid) {
					int currentcol = 0;
					List<Column> cols = dataModelReflectorArray[i].getColumns();

					for (Column column : cols) {
						ColumnValue colVal = column.getDataOrigin();

						currentcol++;
						log.debug("Working on column: <" + column.getProperty()
								+ ">");

						String cellContent;
//						String columnHidden = generator.get(column.getHiddenProperty());
						if (columnHidden(generator,column) ) {
							cellContent = "";
						} else {
							cellContent = (String) contentRow.get(column
								.getProperty());
						}
						PdfPCell pdfPCell = ReportHelper.createPdfCell(
								getFont(colVal, fonts),
								getStyle(colVal, generator.getBase()),
								cellContent, report, column.isWordWrap());

						// Berechnen der kalkulierbaren Felder
						model.add(column, cellContent);
						pdfPTable.addCell(pdfPCell);
					}
				}

//				if (generator.getAsBoolean("printSecondLanguageHeader") == true) {
//					pdfPTable.setHeaderRows(2);
//				} else {
//					pdfPTable.setHeaderRows(1);					
//				}
				pdfPTable.writeSelectedRows(0, -1, document.left(),
						pdfHeaderAndFooterGenerator
								.getHeaderTableVerticalPosition() - 15, writer
								.getDirectContent());

				document.add(pdfPTable);

				// ################################################

				// createPDFFooter(writer, document, report, generator,
				// dataModelReflectors, maxPages, mdi);

				// ################################################
				// if (k > 0)
				// document.newPage();
				// // new page (but same supplier), therefore print the
				// header of the current
				// if (k > 0) createPDFHeader(document, RUN_DIRECTION,
				// report, model, generator, fonts);

				// }
				if (i <= dataModelReflectorArray.length - 1) {

					// set total for the current Supplier and add at the end
					// under the table
					for (HeaderRow footerRow : generator.getCurrentReport()
							.getFooter().getRow()) {
						List<HeaderColumn> footerColumns = footerRow
								.getColumn();

						PdfPTable table = createForHeaderColumns(footerColumns,
								RUN_DIRECTION, document);

						for (HeaderColumn footerColumn : footerColumns) {
							ColumnValue colVal = footerColumn.getHeaderOrigin();
							String cellContent = model
									.getHeadingText(footerColumn);

							PdfPCell cell = ReportHelper.createPdfCell(
									PdfGenerator.getFont(colVal, fonts),
									PdfGenerator.getStyle(colVal,
											generator.getBase()), cellContent,
									report, footerColumn.isWordWrap());
							table.addCell(cell);
						}
						document.add(table);
					}
					// new Page only if we have one supplier left
					if (i < dataModelReflectorArray.length - 1) {
						pdfHeaderAndFooterGenerator
								.setMultiDocumentNumber(i + 1);
						pdfHeaderAndFooterGenerator
								.setNewMultiDocumentPage(true);
						document.newPage();						
					}
				}
			}
			document.close();

		} catch (DocumentException e) {
			e.printStackTrace();
		}
	}

	// private static void createPDFHeader(Document document, int runDirection,
	// Report report, DataModelReflector<?> currentModel,
	// ReportGenerator generator, Map<String, Font> fonts,
	// PdfWriter writer, MultiDocumentInfo mdi) throws DocumentException {
	// log.debug("Create PDF header");
	// log.debug("HeaderOnEachPage="
	// + generator.getBase().isHeaderOnEachPage()
	// + ", NewMultiDocumentPage=" + mdi.isNewMultiDocumentPage()
	// + ", Page=" + writer.getPageNumber());
	//
	// if (generator.getBase().isHeaderOnEachPage()
	// || mdi.isNewMultiDocumentPage() || writer.getPageNumber() == 1) {
	//
	// // Header erstellen
	// List<HeaderRow> headerRows = report.getHead().getRow();
	//
	// for (HeaderRow headerRow : headerRows) {
	// List<HeaderColumn> headerColumns = headerRow.getColumn();
	//
	// PdfPTable table = createForHeaderColumns(headerColumns,
	// runDirection, document);
	//
	// for (HeaderColumn headerColumn : headerColumns) {
	// log.debug("HeaderColumn=" + headerColumn.getNumber());
	//
	// if (headerColumn.getImage() != null) {
	// de.mgi.mms.ufm2.reporting.Image imageCol = headerColumn
	// .getImage();
	// PdfPCell imgCell = createImage(imageCol, generator,
	// currentModel,
	// generator.getAsInteger("imgNameDynamicPart"),
	// generator.getBase().getCountry().toLowerCase());
	// table.addCell(imgCell);
	// } else {
	// ColumnValue colVal = headerColumn.getHeaderOrigin();
	// String cellContent = currentModel
	// .getHeadingText(headerColumn);
	//
	// PdfPCell cell = ReportHelper.createPdfCell(
	// PdfGenerator.getFont(colVal, fonts),
	// PdfGenerator.getStyle(colVal,
	// generator.getBase()), cellContent,
	// report, headerColumn.isWordWrap());
	// table.addCell(cell);
	// }
	// }
	// document.add(table);
	// }
	// mdi.setNewMultiDocumentPage(false);
	// }
	// }

	private static PdfPTable createForHeaderColumns(
			List<HeaderColumn> headerColumns, int runDirection,
			Document document) {

		float[] widths = ReportHelper
				.createColumnWidthForHeaderColumns(headerColumns);

		PdfPTable table = new PdfPTable(widths);

		table.setRunDirection(runDirection);
		table.setTotalWidth(document.right() - document.left());
		table.setWidthPercentage(90f);

		// table.setSpacingAfter(20);
		table.setHorizontalAlignment(PdfPTable.ALIGN_LEFT);
		table.getDefaultCell().setBorder(PdfPCell.NO_BORDER);

		return table;
	}

	// private static PdfPCell createImage(
	// de.mgi.mms.ufm2.reporting.Image imageCol,
	// ReportGenerator generator, DataModelReflector<?> currentModel,
	// int imgNameDynamicPart, String country) {
	// // create logo
	// String val = imageCol.getValue();
	// PdfPCell cell;
	//
	// try {
	// URL imageUrl = PdfGenerator.class.getClassLoader().getResource(
	// val + ".jpg");
	//
	// URL imageUrlWithSLAndCountryCode = PdfGenerator.class
	// .getClassLoader().getResource(
	// val + "_" + imgNameDynamicPart + "_" + country
	// + ".jpg");
	// URL imageUrlWithSL = PdfGenerator.class.getClassLoader()
	// .getResource(val + "_" + imgNameDynamicPart + ".jpg");
	// URL imageUrlStandard = PdfGenerator.class.getClassLoader()
	// .getResource("logo_0.jpg");
	//
	// Image image = null;
	//
	// if (imageUrl != null && !"".equals(imageUrl.toString())) {
	// image = Image.getInstance(imageUrl);
	// } else {
	// if (imageUrlWithSLAndCountryCode != null
	// && !"".equals(imageUrlWithSLAndCountryCode.toString())) {
	// image = Image.getInstance(imageUrlWithSLAndCountryCode);
	// } else if (imageUrlWithSL != null
	// && !"".equals(imageUrlWithSL.toString())) {
	// image = Image.getInstance(imageUrlWithSL);
	// } else if (imageUrlStandard != null
	// && !"".equals(imageUrlStandard.toString())) {
	// image = Image.getInstance(imageUrlStandard);
	// }
	// }
	//
	// if (image == null) {
	// cell = new PdfPCell(new Paragraph(" "));
	// } else {
	//
	// if (imageCol.getScalePercent() != 100) {
	// image.scalePercent(imageCol.getScalePercent());
	// }
	// cell = new PdfPCell(image, false);
	//
	// }
	// } catch (BadElementException e) {
	// cell = new PdfPCell(new Paragraph(" "));
	// e.printStackTrace();
	// } catch (MalformedURLException e) {
	// cell = new PdfPCell(new Paragraph(" "));
	// e.printStackTrace();
	// } catch (IOException e) {
	// cell = new PdfPCell(new Paragraph(" "));
	// e.printStackTrace();
	// }
	// cell.setBorder(PdfPCell.NO_BORDER);
	//
	// return cell;
	// }

	public static void reverse(short[] arr) {
		int i = 0, m = arr.length - 1;
		int a = arr.length / 2;

		for (i = 0; i < a; i++) {
			short lower = arr[i];
			short upper = arr[m - i];
			arr[i] = upper;
			arr[m - i] = lower;
		}
	}

	public static void reverse(boolean[] arr) {
		int i = 0, m = arr.length - 1;
		int a = arr.length / 2;
		for (i = 0; i < a; i++) {
			boolean lower = arr[i];
			boolean upper = arr[m - i];
			arr[i] = upper;
			arr[m - i] = lower;
		}
	}

	public static Map<String, Font> initStyles(ReportBase reportBase) {

		Map<String, Font> fonts = new HashMap<String, Font>();

		if (reportBase.getStyleList() != null) {
			List<Style> styleList = reportBase.getStyleList().getStyle();

			for (Style style : styleList) {
				fonts.put(style.getName(), createFont(style));
			}
		}
		fonts.put(DEFAULT_STYLE.getName(), createFont(DEFAULT_STYLE));

		return fonts;
	}

	public static Style getStyle(ColumnValue columnValue, ReportBase base) {

		if (base.getStyleList() != null) {
			List<Style> styleList = base.getStyleList().getStyle();

			for (Style style : styleList) {
				if (style.getName()
						.equalsIgnoreCase(columnValue.getStyleName())) {
					return style;
				}
			}
		}
		return DEFAULT_STYLE;
	}

	public static Font getFont(ColumnValue columnValue, Map<String, Font> fonts) {

		Font font = fonts.get(columnValue.getStyleName());

		if (font == null)
			font = fonts.get(DEFAULT_STYLE.getName());

		return font;
	}

	private static Font createFont(Style style) {
		Style.Font sfont = style.getFont();
		Font font = null;

		// initialization of the font
		if (sfont != null)
			{
			String fontPath = "arialuni.ttf";

			switch (sfont.getFontName()) {
			case ARIAL:
				FontFactory.register(fontPath,"arialuni");
				font = FontFactory.getFont("arialuni", BaseFont.IDENTITY_H,BaseFont.EMBEDDED);
			break;
			default:
			}
			font.setSize(sfont.getPoint());

			switch (sfont.getFontStylePDF()) {
			case NORMAL:
				font.setStyle(Font.NORMAL);
				break;
			case BOLD:
				font.setStyle(Font.BOLD);
				break;
			case ITALIC:
				font.setStyle(Font.ITALIC);
				break;
			case UNDERLINE:
				font.setStyle(Font.UNDERLINE);
				break;
			default:
				font.setStyle(Font.NORMAL);
				break;
			}
		}
		return font;
	}

	// public static void createPDFFooter(PdfWriter writer, Document document,
	// Report report, ReportGenerator generator,
	// List<DataModelReflector<?>> dataModelReflectors, int maxPages) {
	// PdfPTable stable = new PdfPTable(2);
	// Font font = FontFactory.getFont("Arial", BaseFont.IDENTITY_H);
	// BaseFont arial = font.getBaseFont();
	// Map<String, Font> fonts = PdfGenerator.initStyles(generator.getBase());
	// PdfTemplate tpl = writer.getDirectContent().createTemplate(100, 100);
	// ;
	//
	// // try {
	// // log.debug("wait one start"+System.currentTimeMillis());
	// // Thread.sleep(3000);
	// // log.debug("wait one end"+System.currentTimeMillis());
	// // } catch (InterruptedException e) {
	// // // TODO Auto-generated catch block
	// // e.printStackTrace();
	// // }
	//
	// PdfContentByte cb = writer.getDirectContent();
	// cb.saveState();
	// // write the headertable
	// stable.setTotalWidth(document.right() - document.left());
	// stable.writeSelectedRows(0, -1, document.left(), document.getPageSize()
	// .height() - 50, cb);
	// // compose the footer
	// String text = getLocalizedStringFromSessionBean("page", generator)
	// + " " + writer.getPageNumber() + " "
	// + getLocalizedStringFromSessionBean("of", generator) + " "
	// + (maxPages + 1);
	// float textSize = arial.getWidthPoint(text, 12);
	// float textBase = document.bottom() - 20;
	// cb.beginText();
	// cb.setFontAndSize(arial, 12);
	// // for odd pagenumbers, show the footer at the left
	// if ((writer.getPageNumber() & 1) == 1) {
	// cb.setTextMatrix(document.left(), textBase);
	// cb.showText(text);
	// cb.endText();
	// cb.addTemplate(tpl, document.left() + textSize, textBase);
	// }
	// // for even numbers, show the footer at the right
	// else {
	// float adjust = arial.getWidthPoint("0", 12);
	// cb.setTextMatrix(document.right() - textSize - adjust, textBase);
	// cb.showText(text);
	// cb.endText();
	// cb.addTemplate(tpl, document.right() - adjust, textBase);
	// }
	// String[] textarray = null;
	//
	// String comment = generator.get("comment");
	// if (comment != null) {
	// text = comment;
	// textarray = text.split("@");
	//
	// if (textarray != null && textarray.length < 1)
	// textarray[0] = text;
	// } else {
	// text = getLocalizedStringFromSessionBean("processed_by_computer",
	// generator);
	// textarray = new String[1];
	// textarray[0] = text;
	// }
	//
	// // create defined footer area (table)
	// // ***************************************
	// int runDirection = writer.getRunDirection();
	// // Report report = generator.getCurrentReport();
	// List<HeaderRow> footerRows = report.getFooter().getRow();
	//
	// DataModelReflector<?>[] headerDataReflectorArray = new
	// DataModelReflector<?>[dataModelReflectors
	// .size()];
	// headerDataReflectorArray = dataModelReflectors
	// .toArray(headerDataReflectorArray);
	// DataModelReflector<?> currentModel;
	// if (mdi.isNewMultiDocumentPage()) {
	// // if a new page is created the counter has already been increased
	// // because directly after the
	// // onStartPage method is called by the event handling.
	// // But here we need the data from the previous DataModelReflector
	// // there we subtract 1 from the counter.
	// currentModel = headerDataReflectorArray[mdi
	// .getMultiDocumentNumber() - 1];
	// } else {
	// // ufm doesn't want to create a new page and only the closeDocument
	// // method has been called.
	// // therefore the multiDocumentNumber hasn't been increased as no new
	// // page is created and therefore we have
	// // to take the counter as it is.
	// currentModel = headerDataReflectorArray[mdi
	// .getMultiDocumentNumber()];
	// }
	//
	// try {
	// for (HeaderRow footerRow : footerRows) {
	// List<HeaderColumn> footerColumns = footerRow.getColumn();
	//
	// PdfPTable table = createForHeaderColumns(footerColumns,
	// runDirection, document);
	//
	// for (HeaderColumn footerColumn : footerColumns) {
	// ColumnValue colVal = footerColumn.getHeaderOrigin();
	// String cellContent = currentModel
	// .getHeadingText(footerColumn);
	//
	// PdfPCell cell = ReportHelper.createPdfCell(
	// PdfGenerator.getFont(colVal, fonts),
	// PdfGenerator.getStyle(colVal, generator.getBase()),
	// cellContent, report, footerColumn.isWordWrap());
	// table.addCell(cell);
	// }
	// document.add(table);
	//
	// }
	// // ***************************************
	//
	// PdfPTable footerTable = new PdfPTable(1);
	// footerTable.setTotalWidth(document.getPageSize().width() - 220f);
	// Font fontTable = new Font(arial, 8, Font.NORMAL);
	// Phrase phrase = null;
	// PdfPCell pdfPCell = null;
	//
	// for (String act : textarray) {
	// phrase = new Phrase(act, fontTable);
	// pdfPCell = new PdfPCell(phrase);
	// pdfPCell.setNoWrap(false);
	// pdfPCell.setBorder(0);
	// pdfPCell.setHorizontalAlignment(PdfPCell.ALIGN_CENTER);
	// footerTable.addCell(pdfPCell);
	// }
	// float footerHeight = footerTable.getTotalHeight();
	// footerTable.setSpacingBefore(20);
	// footerTable.writeSelectedRows(0, -1, 110f, textBase + footerHeight,
	// writer.getDirectContent());
	// } catch (Exception e) {
	// e.printStackTrace();
	// }
	// cb.saveState();
	// }

	private static String getLocalizedStringFromSessionBean(String key,
			ReportGenerator generator) {
		try {
			return generator.get(key);
		} catch (Exception e) {
			throw new RuntimeException("No I18N Map available!");
		}
	}

	// static boolean newMultiDocumentPage = false;
	//
	// public static void setNewMultiDocumentPage(boolean newMultiDocumentPage)
	// {
	// newMultiDocumentPage = newMultiDocumentPage;
	// }
	//
	// static int multiDocumentNumber;
	//
	// public static void setMultiDocumentNumber(int multiDocumentNumber) {
	// multiDocumentNumber = multiDocumentNumber;
	// }
	//
	private static boolean columnHidden(ReportGenerator generator, Column col) {
		if (col.getHiddenProperty() != null && !"FALSE".equalsIgnoreCase(col.getHiddenProperty())) {
			String hiddenString  = generator.get(col.getHiddenProperty());
			
			return (!"TRUE".equalsIgnoreCase(hiddenString));
		}
		else {
			return false;
		}
	}
}
