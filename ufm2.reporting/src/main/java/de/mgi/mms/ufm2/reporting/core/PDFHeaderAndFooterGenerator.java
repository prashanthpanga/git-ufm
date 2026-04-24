package de.mgi.mms.ufm2.reporting.core;

import java.io.IOException;
import java.net.MalformedURLException;
import java.net.URL;
import java.util.List;
import java.util.Map;

import org.apache.commons.logging.Log;
import org.apache.commons.logging.LogFactory;

import com.itextpdf.text.BadElementException;
import com.itextpdf.text.Document;
import com.itextpdf.text.ExceptionConverter;
import com.itextpdf.text.Font;
import com.itextpdf.text.FontFactory;
import com.itextpdf.text.Image;
import com.itextpdf.text.Paragraph;
import com.itextpdf.text.Phrase;
import com.itextpdf.text.pdf.BaseFont;
import com.itextpdf.text.pdf.PdfContentByte;
import com.itextpdf.text.pdf.PdfPCell;
import com.itextpdf.text.pdf.PdfPTable;
import com.itextpdf.text.pdf.PdfPageEventHelper;
import com.itextpdf.text.pdf.PdfTemplate;
import com.itextpdf.text.pdf.PdfWriter;
import de.mgi.mms.ufm2.reporting.ColumnValue;
import de.mgi.mms.ufm2.reporting.HeaderColumn;
import de.mgi.mms.ufm2.reporting.HeaderRow;
import de.mgi.mms.ufm2.reporting.Report;

/**
 * 
 * 
 * @author dcaumanns, hkalk
 */
public class PDFHeaderAndFooterGenerator extends PdfPageEventHelper {

	/** The headertable. */
	public PdfPTable table;
	/** A template that will hold the total number of pages. */
	public PdfTemplate tpl;
	/** The font that will be used. */
	public BaseFont arial;

	private List<DataModelReflector<?>> dataModelReflectors;

	private Map<String, Font> fonts = null;

	private int multiDocumentNumber = 0;
	private boolean newMultiDocumentPage = false;
	private String title;
	private boolean headerOnEachPage = false;
	private Integer documentType = 0;
	private int imgNameDynamicPart = 0;
	private String comment = null;
	private String country = null;
	private String commentInEnglish = null;

	private float headerTableVerticalPosition;
	private ReportGenerator generator;
	private static final Log log = LogFactory
			.getLog(PDFHeaderAndFooterGenerator.class);

	public PDFHeaderAndFooterGenerator(ReportGenerator generator,
			List<DataModelReflector<?>> refList) {
		this.dataModelReflectors = refList;
		this.generator = generator;
		this.fonts = PdfGenerator.initStyles(generator.getBase());
	}

	/**
	 * @see com.lowagie.text.pdf.PdfPageEventHelper#onOpenDocument(com.lowagie.text.pdf.PdfWriter,
	 *      com.lowagie.text.Document)
	 */
	public void onOpenDocument(PdfWriter writer, Document document) {
		try {
			table = new PdfPTable(2);
			// initialization of the template
			tpl = writer.getDirectContent().createTemplate(100, 100);
			// initialization of the font
			String fontPath = "arialuni.ttf";
				
			FontFactory.register(fontPath,"arialuni");		
			Font font = FontFactory.getFont("arialuni", BaseFont.IDENTITY_H,BaseFont.EMBEDDED);
			
			arial = font.getBaseFont();
		} catch (Exception e) {
			throw new ExceptionConverter(e);
		}
	}

	/**
	 * @see com.lowagie.text.pdf.PdfPageEventHelper#onEndPage(com.lowagie.text.pdf.PdfWriter,
	 *      com.lowagie.text.Document)
	 */
	public void onEndPage(PdfWriter writer, Document document) {
		log.debug("onEndPage " + System.currentTimeMillis());
//		try {
//			log.debug("wait one start" + System.currentTimeMillis());
//			Thread.sleep(3000);
//			log.debug("wait one end" + System.currentTimeMillis());
//		} catch (InterruptedException e) {
//			// TODO Auto-generated catch block
//			e.printStackTrace();
//		}

		PdfContentByte cb = writer.getDirectContent();
		cb.saveState();
		// write the headertable
		table.setTotalWidth(document.right() - document.left());
		table.writeSelectedRows(0, -1, document.left(), document.getPageSize()
				.getHeight() - 50, cb);
		// compose the footer
		String text = getLocalizedStringFromSessionBean("page") + " "
				+ writer.getPageNumber() + " "
				+ getLocalizedStringFromSessionBean("of") + " ";
		float textSize = arial.getWidthPoint(text, 12);
		float textBase =  20;
		cb.beginText();
		cb.setFontAndSize(arial, 12);
		// for odd pagenumbers, show the footer at the left
		if ((writer.getPageNumber() & 1) == 1) {
			cb.setTextMatrix(document.left(), textBase);
			cb.showText(text);
			cb.endText();
			cb.addTemplate(tpl, document.left() + textSize, textBase);
		}
		// for even numbers, show the footer at the right
		else {
			float adjust = arial.getWidthPoint("0", 12);
			cb.setTextMatrix(document.right() - textSize - adjust, textBase);
			cb.showText(text);
			cb.endText();
			cb.addTemplate(tpl, document.right() - adjust, textBase);
		}
		

		// create defined footer area (table)
		// ***************************************
		int runDirection = writer.getRunDirection();
		Report report = generator.getCurrentReport();
		List<HeaderRow> footerRows = report.getFooter().getRow();

		DataModelReflector<?>[] headerDataReflectorArray = new DataModelReflector<?>[dataModelReflectors
				.size()];
		headerDataReflectorArray = dataModelReflectors
				.toArray(headerDataReflectorArray);
		DataModelReflector<?> currentModel;
		if (newMultiDocumentPage) {
			// if a new page is created the counter has already been increased
			// because directly after the
			// onStartPage method is called by the event handling.
			// But here we need the data from the previous DataModelReflector
			// there we subtract 1 from the counter.
			currentModel = headerDataReflectorArray[multiDocumentNumber - 1];
		} else {
			// ufm doesn't want to create a new page and only the closeDocument
			// method has been called.
			// therefore the multiDocumentNumber hasn't been increased as no new
			// page is created and therefore we have
			// to take the counter as it is.
			currentModel = headerDataReflectorArray[multiDocumentNumber];
		}
		boolean isForeignSupplier = currentModel.isForeignSupplier();
		
		String[] textarray = null;

		String comment = "";
		if(isForeignSupplier) comment = this.commentInEnglish;
		else comment = this.comment;
		
		if (comment != null) {
			text = comment;
			textarray = text.split("$");

			if (textarray != null && textarray.length < 1)
				textarray[0] = text;
		} else {
			text = getLocalizedStringFromSessionBean("processed_by_computer");
			textarray = new String[1];
			textarray[0] = text;
		}

		try {
			PdfPTable footerTable = new PdfPTable(1);
			// MBO move to PDFGenerator
			// for (HeaderRow footerRow : footerRows) {
			// List<HeaderColumn> footerColumns = footerRow.getColumn();
			//
			// PdfPTable table = createForHeaderColumns(footerColumns,
			// runDirection, document);
			//
			// for (HeaderColumn footerColumn : footerColumns) {
			// ColumnValue colVal = footerColumn.getHeaderOrigin();
			// String cellContent = currentModel.getHeadingText(footerColumn);
			//
			// PdfPCell cell =
			// ReportHelper.createPdfCell(PdfGenerator.getFont(colVal, fonts),
			// PdfGenerator.getStyle(colVal, generator.getBase()), cellContent,
			// report, footerColumn.isWordWrap());
			// table.addCell(cell);
			// }
			// // document.add(table);
			// footerTable.addCell(table);
			// }
			// ***************************************

		footerTable.setTotalWidth(document.getPageSize().getWidth() - 190f);
			Font fontTable = new Font(arial, 8, Font.NORMAL);
			Phrase phrase = null;
			PdfPCell pdfPCell = null;

			for (String act : textarray) {
				phrase = new Phrase(act, fontTable);
				pdfPCell = new PdfPCell(phrase);
				pdfPCell.setNoWrap(false);
				pdfPCell.setBorder(0);
				pdfPCell.setHorizontalAlignment(PdfPCell.ALIGN_CENTER);
				footerTable.addCell(pdfPCell);
			}
			float footerHeight = footerTable.getTotalHeight();
			footerTable.setSpacingBefore(20);
			footerTable.writeSelectedRows(0, -1, 100f,  textBase+footerHeight,
					writer.getDirectContent());
		} catch (Exception e) {
			e.printStackTrace();
		}
		//cb.saveState();
		cb.restoreState();
	}

	/**
	 * @see com.lowagie.text.pdf.PdfPageEventHelper#onStartPage(com.lowagie.text.pdf.PdfWriter,
	 *      com.lowagie.text.Document)
	 */
	public void onStartPage(PdfWriter writer, Document document) {
		log.debug("onStartPage");
		int runDirection = writer.getRunDirection();
		log.debug("HeaderOnEachPage=" + headerOnEachPage
				+ ", NewMultiDocumentPage=" + newMultiDocumentPage + ", Page="
				+ writer.getPageNumber());

		if (headerOnEachPage || newMultiDocumentPage
				|| writer.getPageNumber() == 1) {
			DataModelReflector<?>[] headerDataReflectorArray = new DataModelReflector<?>[dataModelReflectors
					.size()];
			headerDataReflectorArray = dataModelReflectors
					.toArray(headerDataReflectorArray);
			Report report = generator.getCurrentReport();
			DataModelReflector<?> currentModel = headerDataReflectorArray[multiDocumentNumber];

			// *************************************************************
			// log.debug("Create PDF header");
			// log.debug("HeaderOnEachPage="
			// + generator.getBase().isHeaderOnEachPage()
			// + ", NewMultiDocumentPage=" + isNewMultiDocumentPage()
			// + ", Page=" + writer.getPageNumber());

			// if (generator.getBase().isHeaderOnEachPage()
			// || isNewMultiDocumentPage() || writer.getPageNumber() == 1) {
			//
			// // Header erstellen
			List<HeaderRow> headerRows = report.getHead().getRow();
			PdfPTable headerTable = new PdfPTable(1);
			headerTable.setRunDirection(runDirection);
			headerTable.setTotalWidth(document.right() - document.left());
			headerTable.setWidthPercentage(90f);

			// table.setSpacingAfter(20);
			headerTable.setHorizontalAlignment(PdfPTable.ALIGN_LEFT);
			headerTable.getDefaultCell().setBorder(PdfPCell.NO_BORDER);
		
			for (HeaderRow headerRow : headerRows) {
				List<HeaderColumn> headerColumns = headerRow.getColumn();

				PdfPTable rowTable = createForHeaderColumns(headerColumns,
						runDirection, document);
//				rowTable.setSpacingBefore(0.1f);
//				rowTable.setSpacingAfter(0.1f);

				for (HeaderColumn headerColumn : headerColumns) {
					log.debug("HeaderColumn=" + headerColumn.getNumber());

					if (headerColumn.getImage() != null) {
						de.mgi.mms.ufm2.reporting.Image imageCol = headerColumn
								.getImage();
						PdfPCell imgCell = createImage(imageCol, generator,
								currentModel,
								generator.getAsInteger("imgNameDynamicPart"),
								generator.getBase().getCountry().toLowerCase());
						imgCell.setPaddingBottom(0);
						imgCell.setPaddingTop(0);
						rowTable.addCell(imgCell);
					} else {
						ColumnValue colVal = headerColumn.getHeaderOrigin();
						String cellContent = currentModel
								.getHeadingText(headerColumn);

						PdfPCell cell = ReportHelper.createPdfCell(
								PdfGenerator.getFont(colVal, fonts),
								PdfGenerator.getStyle(colVal,
										generator.getBase()), cellContent,
								report, headerColumn.isWordWrap());
						cell.setPaddingBottom(0);
						cell.setPaddingTop(0);
						rowTable.addCell(cell);
					}
				}
				// document.add(table);
				headerTable.addCell(rowTable);
			}
			headerTable.writeSelectedRows(0, -1, 20, document.getPageSize()
					.getHeight() - 10,
					writer.getDirectContent());
			newMultiDocumentPage = false;
		}
	}

	private PdfPCell createImage(de.mgi.mms.ufm2.reporting.Image imageCol,
			ReportGenerator generator, DataModelReflector<?> currentModel,
			int imgNameDynamicPart, String country) {
		// create logo
		String val = imageCol.getValue();
		PdfPCell cell;
		String imgPath = "/net/metrosystems/base/web/config/rp_img/";

		try {
			URL imageUrl = PdfGenerator.class.getClassLoader().getResource(
					imgPath+val+ ".jpg");
			

			URL imageUrlWithSLAndCountryCode = PdfGenerator.class
					.getClassLoader().getResource(
							imgPath+val + "_" + imgNameDynamicPart + "_" + country
									+ ".jpg");
			URL imageUrlWithSL = PdfGenerator.class.getClassLoader()
					.getResource(imgPath+val + "_" + imgNameDynamicPart + ".jpg");
			URL imageUrlStandard = PdfGenerator.class.getClassLoader()
					.getResource(imgPath+"logo_0.jpg");

			Image image = null;

			if (imageUrl != null && !"".equals(imageUrl.toString())) {
				image = Image.getInstance(imageUrl);
			} else {
				if (imageUrlWithSLAndCountryCode != null
						&& !"".equals(imageUrlWithSLAndCountryCode.toString())) {
					image = Image.getInstance(imageUrlWithSLAndCountryCode);
				} else if (imageUrlWithSL != null
						&& !"".equals(imageUrlWithSL.toString())) {
					image = Image.getInstance(imageUrlWithSL);
				} else if (imageUrlStandard != null
						&& !"".equals(imageUrlStandard.toString())) {
					image = Image.getInstance(imageUrlStandard);
				}
			}

			if (image == null) {
				cell = new PdfPCell(new Paragraph(" "));
			} else {

				if (imageCol.getScalePercent() != 100) {
					image.scalePercent(imageCol.getScalePercent());
				}
				cell = new PdfPCell(image, false);

			}
		} catch (BadElementException e) {
			cell = new PdfPCell(new Paragraph(" "));
			e.printStackTrace();
		} catch (MalformedURLException e) {
			cell = new PdfPCell(new Paragraph(" "));
			e.printStackTrace();
		} catch (IOException e) {
			cell = new PdfPCell(new Paragraph(" "));
			e.printStackTrace();
		}
		cell.setBorder(PdfPCell.NO_BORDER);

		return cell;
	}

	private PdfPTable createForHeaderColumns(List<HeaderColumn> headerColumns,
			int runDirection, Document document) {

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

	/**
	 * @see com.lowagie.text.pdf.PdfPageEventHelper#onCloseDocument(com.lowagie.text.pdf.PdfWriter,
	 *      com.lowagie.text.Document)
	 */
	public void onCloseDocument(PdfWriter writer, Document document) {
		tpl.beginText();
		tpl.setFontAndSize(arial, 12);
		tpl.setTextMatrix(0, 0);
		tpl.showText("" + (writer.getPageNumber() - 1));
		tpl.endText();
	}

	private String getLocalizedStringFromSessionBean(String key) {
		try {
			return generator.get(key);
		} catch (Exception e) {
			throw new RuntimeException("No I18N Map available!");
		}
	}

	public int getMultiDocumentNumber() {
		return multiDocumentNumber;
	}

	public void setMultiDocumentNumber(int multiDocumentNumber) {
		this.multiDocumentNumber = multiDocumentNumber;
	}

	public String getTitle() {
		return title;
	}

	public void setTitle(String title) {
		this.title = title;
	}

	public boolean isHeaderOnEachPage() {
		return headerOnEachPage;
	}

	public void setHeaderOnEachPage(boolean headerOnEachPage) {
		this.headerOnEachPage = headerOnEachPage;
	}

	public Integer getDocumentType() {
		return documentType;
	}

	public void setDocumentType(Integer documentType) {
		this.documentType = documentType;
	}

	public int getImgNameDynamicPart() {
		return imgNameDynamicPart;
	}

	public void setImgNameDynamicPart(int imgNameDynamicPart) {
		this.imgNameDynamicPart = imgNameDynamicPart;
	}

	public String getComment() {
		return comment;
	}

	public void setComment(String comment) {
		this.comment = comment;
	}

	public String getCountry() {
		return country;
	}

	public void setCountry(String country) {
		this.country = country;
	}

	public float getHeaderTableVerticalPosition() {
		return headerTableVerticalPosition;
	}

	public void setHeaderTableVerticalPosition(float headerTableVerticalPosition) {
		this.headerTableVerticalPosition = headerTableVerticalPosition;
	}

	public boolean isNewMultiDocumentPage() {
		return newMultiDocumentPage;
	}

	public void setNewMultiDocumentPage(boolean newMultiDocumentPage) {
		this.newMultiDocumentPage = newMultiDocumentPage;
	}
	
	public String getCommentInEnglish() {
		return commentInEnglish;
	}

	public void setCommentInEnglish(String commentInEnglish) {
		this.commentInEnglish = commentInEnglish;
	}

}