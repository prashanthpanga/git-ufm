package net.metrosystems.ufm.common.webservice.fileuploadservice;

import java.util.List;

import net.metrosystems.ufm.common.webservice.fileuploadservice.FileuploaderrorInfoJson;

import com.fasterxml.jackson.annotation.JsonPropertyOrder;

@JsonPropertyOrder({"timestamp", "message", "errors"})
public class FileuploadServiceResponseEntity {
	
	private String timestamp;
	private String message;
	private List<FileuploaderrorInfoJson> errors;

	public FileuploadServiceResponseEntity() {
		super();
	}
	
	public FileuploadServiceResponseEntity(List<FileuploaderrorInfoJson> errors) {
		super();
		this.errors = errors;	
	}
	
	public List<FileuploaderrorInfoJson> getErrors() {
		return errors;
	}

	public void setErrors(List<FileuploaderrorInfoJson> errors) {
		this.errors = errors;
	}


	public void setTimestamp(String timestamp) {
		this.timestamp = timestamp;
	}

	public String getTimestamp() {
		return timestamp;
	}

	public void setMessage(String message) {
		this.message = message;
	}

	public String getMessage() {
		return message;
	}

	

}
