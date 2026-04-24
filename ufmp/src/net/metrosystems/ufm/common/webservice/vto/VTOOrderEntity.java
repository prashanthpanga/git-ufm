package net.metrosystems.ufm.common.webservice.vto;

import java.util.List;

import com.fasterxml.jackson.annotation.JsonPropertyOrder;

@JsonPropertyOrder({"headerDataEnty", "lineDataEnty"})
public class VTOOrderEntity {

	private VTOOrderHeaderEntity headerDataEnty;
	private List<VTOOrderLineEntity> lineDataEnty;
	
	public VTOOrderEntity() {
		super();
		// TODO Auto-generated constructor stub
	}

	public VTOOrderEntity(VTOOrderHeaderEntity headerdata, List<VTOOrderLineEntity> linedata) {
		super();
		headerDataEnty = headerdata;
		lineDataEnty = linedata;
	}

	public void setHeaderDataEntity(VTOOrderHeaderEntity headerDataEnty) {
		this.headerDataEnty = headerDataEnty;
	}

	public VTOOrderHeaderEntity getHeaderDataEntity() {
		return headerDataEnty;
	}

	public List<VTOOrderLineEntity> getLineDataEnty() {
		return lineDataEnty;
	}

	public void setLineDataEntity(List<VTOOrderLineEntity> lineData) {
		this.lineDataEnty = lineData;
	}

}
