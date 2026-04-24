package de.mgi.mms.ufm2.reporting.core;

import java.util.Date;



/**
 * Representation of header data content to be exported by PdfGenerator or 
 * ExcelGenerator.
 * 
 * @author dcaumanns
 *
 */
public class HeaderDataReflector {
	private String dc_header;
	private String supplierNumber;
	private String supplierNumberHeader;
	private String supplierName;
	private String supplierStreetAddress;
	private String supplierCityAddress;
	private String supplierGSTRegisterationNumber;
	private String distributionCenterNumber;
	private String distributionCenterNumberAndSIDHeader;
	private String distributionCenterName;
	private String distributionCenterStreetAddress;
	private String distributionCenterCityAddress;
	private String slNumberAndStoreID;
	private String slNumberAndStoreIDHeader;
	private String storeName;
	private String storeStreetAddress;
	private String storeCityAddress;
	private String storeGSTRegisterationNumber;
	private String orderNumber;
	private String orderNumberHeader;
	private Date orderDate;
	private String orderDateHeader;
	private Date deliveryDate;
	private String deliveryDateHeader;
	private String userName;
	private String userStreetAddress;
	private String userCityAddress;
	private Date sysdate;
	private String printDateHeader;
	private String orderStatus;
	private String orderComment;
	private String title;
	private String totalOrderValue;
	private String totalForeignOrderValue;
	private String orderHeading;
	private String notifyHeading;
	private String oldDeliveryDateHeader;
	private String orderUpdateHeader;
	private Boolean isForeignSupplier;
	private String dsdOrderHeading;

	public HeaderDataReflector() {
		
	}	

	public String getTitle() {
		return title;
	}

	public void setTitle(String title) {
		this.title = title;
	}
	public String getdc_header() {
		return dc_header;
	}
	public void setdc_header(String dc_header) {
		this.dc_header=dc_header;
	}
	public String getSupplierNumber() {
		return supplierNumber;
	}

	public void setSupplierNumber(String supplierNumber) {
		this.supplierNumber = supplierNumber;
	}

	public String getSupplierName() {
		return supplierName;
	}

	public void setSupplierName(String supplierName) {
		this.supplierName = supplierName;
	}

	public String getDistributionCenterNumber() {
		return distributionCenterNumber;
	}

	public void setDistributionCenterNumber(String distributionCenterNumber) {
		this.distributionCenterNumber = distributionCenterNumber;
	}

	public String getDistributionCenterName() {
		return distributionCenterName;
	}

	public void setDistributionCenterName(String distributionCenterName) {
		this.distributionCenterName = distributionCenterName;
	}

	public String getOrderNumber() {
		return orderNumber;
	}

	public void setOrderNumber(String orderNumber) {
		this.orderNumber = orderNumber;
	}

	public Date getOrderDate() {
		return orderDate;
	}

	public void setOrderDate(Date orderDate) {
		this.orderDate = orderDate;
	}

	public Date getDeliveryDate() {
		return deliveryDate;
	}

	public void setDeliveryDate(Date deliveryDate) {
		this.deliveryDate = deliveryDate;
	}

	public String getUserName() {
		return userName;
	}

	public void setUserName(String userName) {
		this.userName = userName;
	}

	public Date getSysdate() {
		return sysdate;
	}

	public void setSysdate(Date sysdate) {
		this.sysdate = sysdate;
	}

	public String getSupplierStreetAddress() {
		return supplierStreetAddress;
	}

	public void setSupplierStreetAddress(String supplierStreetAddress) {
		this.supplierStreetAddress = supplierStreetAddress;
	}

	public String getSupplierCityAddress() {
		return supplierCityAddress;
	}

	public void setSupplierCityAddress(String supplierCityAddress) {
		this.supplierCityAddress = supplierCityAddress;
	}

	public String getDistributionCenterStreetAddress() {
		return distributionCenterStreetAddress;
	}

	public void setDistributionCenterStreetAddress(
			String distributionCenterStreetAddress) {
		this.distributionCenterStreetAddress = distributionCenterStreetAddress;
	}

	public String getDistributionCenterCityAddress() {
		return distributionCenterCityAddress;
	}

	public void setDistributionCenterCityAddress(
			String distributionCenterCityAddress) {
		this.distributionCenterCityAddress = distributionCenterCityAddress;
	}
	
	public String getSlNumberAndStoreID() {
		return slNumberAndStoreID;
	}


	public void setSlNumberAndStoreID(String slNumberAndStoreID) {
		this.slNumberAndStoreID = slNumberAndStoreID;
	}

	public String getStoreName() {
		return storeName;
	}

	public void setStoreName(String storeName) {
		this.storeName = storeName;
	}

	public String getStoreStreetAddress() {
		return storeStreetAddress;
	}

	public void setStoreStreetAddress(String storeStreetAddress) {
		this.storeStreetAddress = storeStreetAddress;
	}

	public String getStoreCityAddress() {
		return storeCityAddress;
	}

	public void setStoreCityAddress(String storeCityAddress) {
		this.storeCityAddress = storeCityAddress;
	}

	public String getSupplierGSTRegisterationNumber(){
	    return supplierGSTRegisterationNumber;
	}
	
	public void setSupplierGSTRegisterationNumber(String supplierGSTRegisterationNumber){
	    this.supplierGSTRegisterationNumber = supplierGSTRegisterationNumber;
	}
	
	public String getStoreGSTRegisterationNumber(){
	    return storeGSTRegisterationNumber;
	}
	
	public void setStoreGSTRegisterationNumber(String storeGSTRegisterationNumber){
	    this.storeGSTRegisterationNumber = storeGSTRegisterationNumber;
	}
	
	public String getUserStreetAddress() {
		return userStreetAddress;
	}

	public void setUserStreetAddress(String userStreetAddress) {
		this.userStreetAddress = userStreetAddress;
	}

	public String getUserCityAddress() {
		return userCityAddress;
	}

	public void setUserCityAddress(String userCityAddress) {
		this.userCityAddress = userCityAddress;
	}
	
	public String getOrderStatus() {
		return orderStatus;
	}

	public void setOrderStatus(String orderStatus) {
		this.orderStatus = orderStatus;
	}
	
	public String getOrderComment() {
		return orderComment;
	}

	public void setOrderComment(String orderComment) {
		this.orderComment = orderComment;
	}
	
	public String getSupplierNumberHeader() {
		return supplierNumberHeader;
	}

	public void setSupplierNumberHeader(String supplierNumberHeader) {
		this.supplierNumberHeader = supplierNumberHeader;
	}

	public String getDistributionCenterNumberAndSIDHeader() {
		return distributionCenterNumberAndSIDHeader;
	}

	public void setDistributionCenterNumberAndSIDHeader(String distributionCenterNumberAndSIDHeader) {
		this.distributionCenterNumberAndSIDHeader = distributionCenterNumberAndSIDHeader;
	}
	
	public String getOrderNumberHeader() {
		return orderNumberHeader;
	}

	public void setOrderNumberHeader(String orderNumberHeader) {
		this.orderNumberHeader = orderNumberHeader;
	}

	public String getOrderDateHeader() {
		return orderDateHeader;
	}

	public void setOrderDateHeader(String orderDateHeader) {
		this.orderDateHeader = orderDateHeader;
	}

	public String getDeliveryDateHeader() {
		return deliveryDateHeader;
	}

	public void setDeliveryDateHeader(String deliveryDateHeader) {
		this.deliveryDateHeader = deliveryDateHeader;
	}
	
	public String getDsdOrderHeading() {
		return dsdOrderHeading;
	}
	
	public void setDsdOrderHeading(String dsdOrderHeading) {
		this.dsdOrderHeading = dsdOrderHeading;
	}
	
	public String getPrintDateHeader() {
		return printDateHeader;
	}

	public void setPrintDateHeader(String printDateHeader) {
		this.printDateHeader = printDateHeader;
	}
		
	public String getSlNumberAndStoreIDHeader() {
		return slNumberAndStoreIDHeader;
	}

	public void setSlNumberAndStoreIDHeader(String slNumberAndStoreIDHeader) {
		this.slNumberAndStoreIDHeader = slNumberAndStoreIDHeader;
	}
	
	public String getTotalOrderValue() {
		return totalOrderValue;
	}

	public void setTotalOrderValue(String totalOrderValue) {
		this.totalOrderValue = totalOrderValue;
	}
	
	public String getTotalForeignOrderValue() {
		return totalForeignOrderValue;
	}

	public void setTotalForeignOrderValue(String totalForeignOrderValue) {
		this.totalForeignOrderValue = totalForeignOrderValue;
	}
	
	public String getOrderHeading() {
		return orderHeading;
	}

	public void setOrderHeading(String orderHeading) {
		this.orderHeading = orderHeading;
	}
	public String getNotifyHeading() {
		return notifyHeading;
	}

	public void setNotifyHeading(String notifyHeading) {
		this.notifyHeading = notifyHeading;
	}
	public String getOldDeliveryDateHeader() {
		return oldDeliveryDateHeader;
	}

	public void setOldDeliveryDateHeader(String oldDeliveryDateHeader) {
		this.oldDeliveryDateHeader = oldDeliveryDateHeader;
	}
	
	public String getOrderUpdateHeader() {
		return orderUpdateHeader;
	}

	public void setOrderUpdateHeader(String orderUpdateHeader) {
		this.orderUpdateHeader = orderUpdateHeader;
	}
	
	public Boolean getIsForeignSupplier() {
		return isForeignSupplier;
	}

	public void setIsForeignSupplier(Boolean isForeignSupplier) {
		this.isForeignSupplier = isForeignSupplier;
	}
}