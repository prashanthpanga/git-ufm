import java.util.Date;
import java.util.List;


public class TestVO {
    private String firma;
    
    private String sitz;
    
    private Date foundedAt;
    
    private List<DetailVO> angestellte;

    /**
     * @return the firma
     */
    public String getFirma() {
        return firma;
    }

    /**
     * @param firma the firma to set
     */
    public void setFirma(String firma) {
        this.firma = firma;
    }

    /**
     * @return the sitz
     */
    public String getSitz() {
        return sitz;
    }

    /**
     * @param sitz the sitz to set
     */
    public void setSitz(String sitz) {
        this.sitz = sitz;
    }

    /**
     * @return the angestellte
     */
    public List<DetailVO> getAngestellte() {
        return angestellte;
    }

    /**
     * @param angestellte the angestellte to set
     */
    public void setAngestellte(List<DetailVO> angestellte) {
        this.angestellte = angestellte;
    }

	public void setFoundedAt(Date foundedAt) {
		this.foundedAt = foundedAt;
	}

	public Date getFoundedAt() {
		return foundedAt;
	}
    
    
}
