import java.math.BigDecimal;


public class DetailVO {
    private String name;
    private String vorname;
    private BigDecimal alter;
    private String store;
    /**
     * @return the name
     */
    public String getName() {
        return name;
    }
    /**
     * @param name the name to set
     */
    public void setName(String name) {
        this.name = name;
    }
    /**
     * @return the vorname
     */
    public String getVorname() {
        return vorname;
    }
    /**
     * @param vorname the vorname to set
     */
    public void setVorname(String vorname) {
        this.vorname = vorname;
    }
    /**
     * @return the alter
     */
    public BigDecimal getAlter() {
        return alter;
    }
    /**
     * @param alter the alter to set
     */
    public void setAlter(BigDecimal alter) {
        this.alter = alter;
    }
	public void setStore(String store) {
		this.store = store;
	}
	public String getStore() {
		return store;
	}
}
