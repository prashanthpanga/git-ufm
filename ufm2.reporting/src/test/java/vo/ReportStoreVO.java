package vo;

import java.util.List;
import org.apache.commons.logging.Log;
import org.apache.commons.logging.LogFactory;

/**
    TODO: You have to add a documentation
 **/
public class ReportStoreVO extends ReportStoreVOBase implements Comparable<Object> {
    private static final long serialVersionUID = 1143495L;

    private Log log = LogFactory.getLog(ReportStoreVO.class);

    /**
        TODO: You have to add a documentation
     **/
    public void init() {

    }

    /*
        Vergleichsmethode für natürlich geordnete Listen
     */
    public int compareTo(Object obj) {
        /* Ggf. selbst implementieren. Reicht aus für natürliche Sortierung. Will man mehr ist der u.a. Comparator zu implementieren */

        if (!(obj instanceof ReportStoreVO)) {
            return -1;
        }
        ReportStoreVO otherObj = (ReportStoreVO) obj;

        return 0;

    }

    // *********************************************************************
    // Empty implementations from base class
    // *********************************************************************

    // *********************************************************************
    // Customized method block
    // *********************************************************************

    // *********************************************************************
    // Dieser Block ist bei Verwendung dieses Types in einer geordneten Liste 
    // zu implemntieren
    // *********************************************************************
    public class ReportStoreVOComparator implements java.util.Comparator {
        public int compare(Object obj1, Object obj2) {
            return ((ReportStoreVO) obj1).compareTo((ReportStoreVO) obj2);
        }

        public boolean equals(Object obj) {
            return false;
        }
    }
}
