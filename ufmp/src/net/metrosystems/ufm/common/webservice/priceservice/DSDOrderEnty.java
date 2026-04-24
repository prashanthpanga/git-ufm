package net.metrosystems.ufm.common.webservice.priceservice;

import javax.xml.bind.annotation.XmlType;

@XmlType(propOrder = { "storeId", "articleNo", "variant", "salesBundleNo",
		"supplier", "orderNumber", "invoiceBuyingPrice" })
public class DSDOrderEnty {
	private int storeId;
	private int articleNo;
	private int variant;
	private int salesBundleNo;
	private int supplier;
	private Long orderNumber;
	private Float invoiceBuyingPrice;

	public DSDOrderEnty() {
		super();
	}

	public DSDOrderEnty(int sid, int articleNumber, int variantNumber,
			int salesBundleNumber, int supplierNumber, Long orderNo,
			Float invoicePrice) {
		super();
		storeId = sid;
		articleNo = articleNumber;
		variant = variantNumber;
		salesBundleNo = salesBundleNumber;
		supplier = supplierNumber;
		orderNumber = orderNo;
		invoiceBuyingPrice = invoicePrice;
	}

	public int getStoreId() {
		return storeId;
	}

	public void setStoreId(int sid) {
		this.storeId = sid;
	}

	public int getArticleNo() {
		return articleNo;
	}

	public void setArticleNo(int articleNumber) {
		this.articleNo = articleNumber;
	}

	public int getVariant() {
		return variant;
	}

	public void setVariant(int varientNumber) {
		this.variant = varientNumber;
	}

	public int getSalesBundleNo() {
		return salesBundleNo;
	}

	public void setSalesBundleNo(int salesBundleNumber) {
		this.salesBundleNo = salesBundleNumber;
	}

	public int getSupplier() {
		return supplier;
	}

	public void setSupplier(int supplierNumber) {
		this.supplier = supplierNumber;
	}

	public Long getOrderNumber() {
		return orderNumber;
	}

	public void setOrderNumber(Long orderNo) {
		this.orderNumber = orderNo;
	}

	public Float getInvoiceBuyingPrice() {
		return invoiceBuyingPrice;
	}

	public void setInvoiceBuyingPrice(Float invoicePrice) {
		this.invoiceBuyingPrice = invoicePrice;
	}

}
