package vo;

import java.io.Serializable;
import java.util.List;
import org.apache.commons.logging.Log;
import org.apache.commons.logging.LogFactory;

import java.lang.reflect.InvocationTargetException;

/**
    
 **/
public abstract class ReportDataVOBase implements Serializable, Cloneable {

    private Log _log = LogFactory.getLog(ReportDataVOBase.class);

    /**
        TODO: You have to add a documentation
     **/
    public ReportDataVOBase() {
        init();
    }

    /**
        
     **/
    public abstract void init();

    private java.lang.Integer _articleNumber;

    /**
    

    [articleNumber]article number

     **/
    public java.lang.Integer getArticleNumber() {
        return _articleNumber;
    }

    public void setArticleNumber(java.lang.Integer p_articleNumber) {
        _articleNumber = p_articleNumber;
    }

    private java.lang.Integer _variantNumber;

    /**
    

    [variantNumber]variant number

     **/
    public java.lang.Integer getVariantNumber() {
        return _variantNumber;
    }

    public void setVariantNumber(java.lang.Integer p_variantNumber) {
        _variantNumber = p_variantNumber;
    }

    private java.lang.Integer _bundleNumber;

    /**
    

    [bundleNumber]The article bundle.

     **/
    public java.lang.Integer getBundleNumber() {
        return _bundleNumber;
    }

    public void setBundleNumber(java.lang.Integer p_bundleNumber) {
        _bundleNumber = p_bundleNumber;
    }

    private java.lang.Integer _subsysArticleNumber;

    /**
    

    [subsysArticleNumber]article number

     **/
    public java.lang.Integer getSubsysArticleNumber() {
        return _subsysArticleNumber;
    }

    public void setSubsysArticleNumber(java.lang.Integer p_subsysArticleNumber) {
        _subsysArticleNumber = p_subsysArticleNumber;
    }

    private java.math.BigInteger _buyingEAN;

    /**
    

    [buyingEAN]article number

     **/
    public java.math.BigInteger getBuyingEAN() {
        return _buyingEAN;
    }

    public void setBuyingEAN(java.math.BigInteger p_buyingEAN) {
        _buyingEAN = p_buyingEAN;
    }

    private java.lang.String _articleDescription;

    /**
    

    [articleDescription]article short description

     **/
    public java.lang.String getArticleDescription() {
        return _articleDescription;
    }

    public void setArticleDescription(java.lang.String p_articleDescription) {
        _articleDescription = p_articleDescription;
    }

    private java.lang.String _variantDescription;

    /**
    

    [variantDescription]variant number

     **/
    public java.lang.String getVariantDescription() {
        return _variantDescription;
    }

    public void setVariantDescription(java.lang.String p_variantDescription) {
        _variantDescription = p_variantDescription;
    }

    private java.lang.String _bundleDescription;

    /**
    

    [bundleDescription]variant number

     **/
    public java.lang.String getBundleDescription() {
        return _bundleDescription;
    }

    public void setBundleDescription(java.lang.String p_bundleDescription) {
        _bundleDescription = p_bundleDescription;
    }

    private java.math.BigDecimal _actualBuyingPrice;

    /**
    

    [actualBuyingPrice]pallet factor

     **/
    public java.math.BigDecimal getActualBuyingPrice() {
        return _actualBuyingPrice;
    }

    public void setActualBuyingPrice(java.math.BigDecimal p_actualBuyingPrice) {
        _actualBuyingPrice = p_actualBuyingPrice;
    }

    private java.math.BigDecimal _actualQuantity;

    /**
    TODO: You have to add a documentation
     **/
    public java.math.BigDecimal getActualQuantity() {
        return _actualQuantity;
    }

    public void setActualQuantity(java.math.BigDecimal p_actualQuantity) {
        _actualQuantity = p_actualQuantity;
    }

    private java.math.BigDecimal _amount;

    /**
    TODO: You have to add a documentation
     **/
    public java.math.BigDecimal getAmount() {
        return _amount;
    }

    public void setAmount(java.math.BigDecimal p_amount) {
        _amount = p_amount;
    }

    private java.lang.String _packType;

    /**
    

    [packType]variant number

     **/
    public java.lang.String getPackType() {
        return _packType;
    }

    public void setPackType(java.lang.String p_packType) {
        _packType = p_packType;
    }

    private java.math.BigDecimal _toBeSl;

    /**
    TODO: You have to add a documentation
     **/
    public java.math.BigDecimal getToBeSl() {
        return _toBeSl;
    }

    public void setToBeSl(java.math.BigDecimal p_toBeSl) {
        _toBeSl = p_toBeSl;
    }

    private java.math.BigDecimal _asIsSl;

    /**
    TODO: You have to add a documentation
     **/
    public java.math.BigDecimal getAsIsSl() {
        return _asIsSl;
    }

    public void setAsIsSl(java.math.BigDecimal p_asIsSl) {
        _asIsSl = p_asIsSl;
    }

    private java.math.BigDecimal _asIs;

    /**
    TODO: You have to add a documentation
     **/
    public java.math.BigDecimal getAsIs() {
        return _asIs;
    }

    public void setAsIs(java.math.BigDecimal p_asIs) {
        _asIs = p_asIs;
    }

    private java.math.BigDecimal _sumAsIs;

    /**
    TODO: You have to add a documentation
     **/
    public java.math.BigDecimal getSumAsIs() {
        return _sumAsIs;
    }

    public void setSumAsIs(java.math.BigDecimal p_sumAsIs) {
        _sumAsIs = p_sumAsIs;
    }

    private java.math.BigInteger _orderNumber;

    /**
    

    [orderNumber]article number

     **/
    public java.math.BigInteger getOrderNumber() {
        return _orderNumber;
    }

    public void setOrderNumber(java.math.BigInteger p_orderNumber) {
        _orderNumber = p_orderNumber;
    }

    private java.math.BigInteger _slHierarchyNumber;

    /**
    

    [slHierarchyNumber]article number

     **/
    public java.math.BigInteger getSlHierarchyNumber() {
        return _slHierarchyNumber;
    }

    public void setSlHierarchyNumber(java.math.BigInteger p_slHierarchyNumber) {
        _slHierarchyNumber = p_slHierarchyNumber;
    }

    private java.util.Date _deliveryDate;

    /**
    

    [deliveryDate]article number

     **/
    public java.util.Date getDeliveryDate() {
        return _deliveryDate;
    }

    public void setDeliveryDate(java.util.Date p_deliveryDate) {
        _deliveryDate = p_deliveryDate;
    }

    private java.lang.Integer _supplierNumber;

    /**
    

    [supplierNumber]article number

     **/
    public java.lang.Integer getSupplierNumber() {
        return _supplierNumber;
    }

    public void setSupplierNumber(java.lang.Integer p_supplierNumber) {
        _supplierNumber = p_supplierNumber;
    }

    private java.util.Date _orderDate;

    /**
    

    [orderDate]article number

     **/
    public java.util.Date getOrderDate() {
        return _orderDate;
    }

    public void setOrderDate(java.util.Date p_orderDate) {
        _orderDate = p_orderDate;
    }

    private java.lang.String _supplierName;

    /**
    

    [supplierName]article number

     **/
    public java.lang.String getSupplierName() {
        return _supplierName;
    }

    public void setSupplierName(java.lang.String p_supplierName) {
        _supplierName = p_supplierName;
    }

    private java.util.ArrayList<vo.ReportStoreVO> _storeData;

    /**
    TODO: You have to add a documentation<BR>
    If this list is not initialized the operation will do create an empty list and returns this. 
    
    @return java.util.ArrayListjava.util.ArrayList<de.mgi.mms.ufm2.vo.print.ReportStoreVO>
     **/
    public java.util.ArrayList<ReportStoreVO> getStoreData() {
        _log.info("get List [storeData]");
        if (_storeData == null) {
            _log.info("List [storeData] not initialized! Create an empty list.");
            _storeData = new java.util.ArrayList<ReportStoreVO>();
        }
        return _storeData;
    }

    /**
        Setter for storeData
        @param java.util.ArrayList<de.mgi.mms.ufm2.vo.print.ReportStoreVO>
     **/
    public void setStoreData(java.util.ArrayList<ReportStoreVO> p_storeData) {
        _storeData = p_storeData;
    }

    /**
        Adds an de.mgi.mms.ufm2.vo.print.ReportStoreVO the list storeData
        @param de.mgi.mms.ufm2.vo.print.ReportStoreVO
     **/
    public void addStoreData(ReportStoreVO p_storeData) {
        getStoreData().add(p_storeData);
    }

   

    /* (non-Javadoc)
     * @see java.lang.Object#clone()
     */
    @Override
    public Object clone() throws CloneNotSupportedException {
        try {
            return org.apache.commons.beanutils.BeanUtils.cloneBean(this);
        }
        catch (IllegalAccessException e) {
            throw new CloneNotSupportedException(e.getMessage());
        }
        catch (InstantiationException e) {
            throw new CloneNotSupportedException(e.getMessage());
        }
        catch (InvocationTargetException e) {
            throw new CloneNotSupportedException(e.getMessage());
        }
        catch (NoSuchMethodException e) {
            throw new CloneNotSupportedException(e.getMessage());
        }

    }

    
}
