package net.metrosystems.ufm.common.webservice.fileuploadservice;

import java.util.List;

import com.fasterxml.jackson.annotation.JsonPropertyOrder;

@JsonPropertyOrder({"execId", "artNumber", "varNr","gebiNr","sid","lieferDate","liefNr","projektartikelXdId","processType","lagerLiefNr","errormessage"})
public class FileuploaderrorInfoJson {
	private String execId;
	private String artNumber;
	private String varNr;
	private String gebiNr;
	private String sid;
	private String lieferDate;
	private String liefNr;
	private String projektartikelXdId;
	private String processType;
	private String lagerLiefNr;
	private List<FileuploaderrormessageJson> errormessage;
	
	public FileuploaderrorInfoJson(){
		super();
	}
	
	public FileuploaderrorInfoJson(String execId,String artNumber,String varNr,String gebiNr,String sid,String lieferDate,String liefNr,String projektartikelXdId,String processType,String lagerLiefNr){
		super();
		this.execId = execId;
		this.artNumber = artNumber;
		this.varNr = varNr;
		this.gebiNr = gebiNr;
		this.sid = sid;
		this.lieferDate = lieferDate;
		this.liefNr = liefNr;
		this.projektartikelXdId = projektartikelXdId;
		this.processType = processType;
		this.lagerLiefNr = lagerLiefNr;
						
	}
	
	public String getExecId() {
		return execId;
	}
	public void setExecId(String execId) {
		this.execId = execId;
	}
	
	public String getArtNumber() {
		return artNumber;
	}
	public void setArtNumber(String artNumber) {
		this.artNumber = artNumber;
	}
	
	public String getVarNr() {
		return varNr;
	}
	public void setVarNr(String varNr) {
		this.varNr = varNr;
	}
	
	public String getGebiNr() {
		return gebiNr;
	}
	public void setGebiNr(String gebiNr) {
		this.gebiNr = gebiNr;
	}
	
	
	public String getSid() {
		return sid;
	}
	public void setSid(String sid) {
		this.sid = sid;
	}
	
	public String getLieferDate() {
		return lieferDate;
	}
	public void setLieferDate(String lieferDate) {
		this.lieferDate = lieferDate;
	}
	
	public String getLiefNr() {
		return liefNr;
	}
	public void setLiefNr(String liefNr) {
		this.liefNr = liefNr;
	}
	
	public String getProjektartikelXdId() {
		return projektartikelXdId;
	}
	public void setProjektartikelXdId(String projektartikelXdId) {
		this.projektartikelXdId = projektartikelXdId;
	}
	
	public String getProcessType() {
		return processType;
	}
	public void setProcessType(String processType) {
		this.processType = processType;
	}
	
	public String getLagerLiefNr() {
		return lagerLiefNr;
	}
	public void setLagerLiefNr(String lagerLiefNr) {
		this.lagerLiefNr = lagerLiefNr;
	}
	
	public FileuploaderrorInfoJson(List<FileuploaderrormessageJson> errors) {
		super();
		this.errormessage = errors;	
	}
	
	public void setErrormessage(List<FileuploaderrormessageJson> errors) {
		this.errormessage = errors;
	}

	public List<FileuploaderrormessageJson> getErrormessage() {
		return errormessage;
	}

}
