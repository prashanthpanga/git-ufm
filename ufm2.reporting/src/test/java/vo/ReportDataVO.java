package vo;


import org.apache.commons.logging.Log;
import org.apache.commons.logging.LogFactory;

/**
    TODO: You have to add a documentation
 **/
public class ReportDataVO extends ReportDataVOBase implements Comparable<Object> {
    private static final long serialVersionUID = 25670498L;

    private Log log = LogFactory.getLog(ReportDataVO.class);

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

        if (!(obj instanceof ReportDataVO)) {
            return -1;
        }
        ReportDataVO otherObj = (ReportDataVO) obj;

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
    public class ReportDataVOComparator implements java.util.Comparator {
        public int compare(Object obj1, Object obj2) {
            return ((ReportDataVO) obj1).compareTo((ReportDataVO) obj2);
        }

        public boolean equals(Object obj) {
            return false;
        }
    }
}
