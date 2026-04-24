package net.metrosystems.ufm.common.webservice.vto;

import javax.xml.bind.annotation.XmlType;

@XmlType(propOrder = { "glnSupplier", "glnBuyer", "glnDeliveryParty",
		"glnInvoice", "distGLN", "orderNo", "supplierNo", "date", "deliveryDate",
		"specialText"})
public class VTOOrderHeaderEntity {

	private Long glnSupplier;
	private Long glnBuyer;
	private Long glnDeliveryParty;
	private Long glnInvoice;
	private Long distGLN;
	private Long orderNo;
	private int supplierNo;
	private String timeStamp;
	private String deliveryDate;
	private String specialText;

	public VTOOrderHeaderEntity() {
		super();
		// TODO Auto-generated constructor stub
	}

	public VTOOrderHeaderEntity(Long gln_supplier, Long gln_buyer,
			Long gln_deliveryParty, Long gln_invoice, Long dist_gln,
			Long orderNum, int supplierNum, String date, String delDate,
			String splText) {
		super();
		glnSupplier = gln_supplier;
		glnBuyer = gln_buyer;
		glnDeliveryParty = gln_deliveryParty;
		glnInvoice = gln_invoice;
		distGLN = dist_gln;
		orderNo = orderNum;
		supplierNo = supplierNum;
		timeStamp = date;
		deliveryDate = delDate;
		specialText = splText;
	}

	public Long getGLNSupplier() {
		return glnSupplier;
	}

	public void setGLNSupplier(Long gln_supplier) {
		this.glnSupplier = gln_supplier;
	}

	public Long getGLNBuyer() {
		return glnBuyer;
	}

	public void setGLNBuyer(Long gln_buyer) {
		this.glnBuyer = gln_buyer;
	}

	public Long getGLNDeliveryParty() {
		return glnDeliveryParty;
	}

	public void setGLNDeliveryParty(Long gln_deliveryParty) {
		this.glnDeliveryParty = gln_deliveryParty;
	}

	public Long getGLNInvoice() {
		return glnInvoice;
	}

	public void setGLNInvoice(Long gln_Invoice) {
		this.glnInvoice = gln_Invoice;
	}

	public Long getDistGLN() {
		return distGLN;
	}

	public void setDistGLN(Long dist_gln) {
		this.distGLN = dist_gln;
	}

	public Long getOrderNo() {
		return orderNo;
	}

	public void setOrderNo(Long orderNum) {
		this.orderNo = orderNum;
	}

	public int getSupplierNo() {
		return supplierNo;
	}

	public void setSupplierNo(int supplierNum) {
		this.supplierNo = supplierNum;
	}

	public String getTimeStamp() {
		return timeStamp;
	}

	public void setTimeStamp(String date) {
		this.timeStamp = date;
	}

	public String getDeliveryDate() {
		return deliveryDate;
	}

	public void setDeliveryDate(String delDate) {
		this.deliveryDate = delDate;
	}

	public String getSpecialText() {
		return specialText;
	}

	public void setSpecialText(String splText) {
		this.specialText = splText;
	}

}
