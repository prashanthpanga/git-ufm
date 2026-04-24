package vo;

import java.io.Serializable;
import java.util.List;
import org.apache.commons.logging.Log;
import org.apache.commons.logging.LogFactory;

import java.lang.reflect.InvocationTargetException;

/**
    
 **/
public abstract class ReportStoreVOBase implements Serializable, Cloneable {

    private Log _log = LogFactory.getLog(ReportStoreVOBase.class);

    /**
        TODO: You have to add a documentation
     **/
    public ReportStoreVOBase() {
        init();
    }

    /**
        
     **/
    public abstract void init();

    private java.math.BigDecimal _asIsStore;

    /**
    TODO: You have to add a documentation
     **/
    public java.math.BigDecimal getAsIsStore() {
        return _asIsStore;
    }

    public void setAsIsStore(java.math.BigDecimal p_asIsStore) {
        _asIsStore = p_asIsStore;
    }

    private java.math.BigDecimal _toBeStore;

    /**
    TODO: You have to add a documentation
     **/
    public java.math.BigDecimal getToBeStore() {
        return _toBeStore;
    }

    public void setToBeStore(java.math.BigDecimal p_toBeStore) {
        _toBeStore = p_toBeStore;
    }

    private java.lang.String _storeName;

    /**
    

    [storeName]article number

     **/
    public java.lang.String getStoreName() {
        return _storeName;
    }

    public void setStoreName(java.lang.String p_storeName) {
        _storeName = p_storeName;
    }

    private java.math.BigInteger _storeNumber;

    /**
    

    [storeNumber]article number

     **/
    public java.math.BigInteger getStoreNumber() {
        return _storeNumber;
    }

    public void setStoreNumber(java.math.BigInteger p_storeNumber) {
        _storeNumber = p_storeNumber;
    }

  
}
