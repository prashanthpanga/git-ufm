package net.metrosystems.ufm.supplierassignment.entity
import net.metrosystems.base.persistence.DBGlue
import java.sql.ResultSet
import scala.collection.mutable.ListBuffer
import net.metrosystems.base.web.RootApp
import net.metrosystems.ufm.common.calc.ArtVarGeb
import scala.collection.immutable.HashMap
import net.metrosystems.ufm.common.masterdata.ArticleInfoEntity
import net.metrosystems.base.util.UFMLogger._
import net.metrosystems.ufm.common.util.UFMUtils
import java.sql.Connection
import java.sql.PreparedStatement
import java.sql.SQLException
import java.sql.CallableStatement
import net.metrosystems.base.web.RootAppGlue
//import net.metrosystems.ufm.supplierassignment.entity.SupplierAssignmentGlue
import net.metrosystems.base.util.DateUtil

class SuppAssArtExSearchGlue extends DBGlue[SuppAssArtExEntity] {
  
  //var for validation
  var valartnr=""
  var valdesc=""
  var valvarno = ""
  
  log.debug("call SuppAssArtExSearchGlue")
  
  def defaultMapping = (rs: ResultSet) => new SuppAssArtExEntity(
                                                             rs.getInt("sortGrpNr")
		  													,rs.getInt("art_nr")
	  													    ,rs.getString("art_bez")
	  														,rs.getString("sorten_text")
	  														,rs.getInt("var")
	  														,rs.getInt("gebi_nr")
	  														)
  
  def load(id: Int) = _load("", List(id)).head  
  def save() = {}
  def save(entitiy: SuppAssArtExEntity) = {}
  def update(entity: SuppAssArtExEntity) = {}

  def loadAll() = _load("",Nil)
  
  def getExchangeArticles( params: SuppAssSelectedEntity = null
                         , artNr: String
                         , artDesc: String
                         , varNr:String
                         , sgNr:String): ListBuffer[SuppAssArtExEntity] = {
   
    
//  		val filterEntity = new ArtExchangeFilterEntity(if (sgNr != null && sgNr != "") Option(sgNr.toInt) else None
//  		    , if ( artNr != null && artNr != "") Option(artNr) else None
//  		    , if ( varNr != null && varNr != "") Option(varNr.toInt) else None
//  		    , if ( artDesc != null && artDesc != "") Option(UFMUtils.getsubStr(artDesc)) else None 
//  		    )    
//		val suppAssGlue = new SupplierAssignmentGlue()
//		val suppAssArticles = suppAssGlue.loadSuppAssArticle(filterEntity , DateUtil.today, 1, -1, DateUtil.getShiftedDay(DateUtil.today, 1), DateUtil.getShiftedDay(DateUtil.today, 2))  // TODO -1 has to be the correct assortmentNo, also shifted day has to be deliveryDayDC
    
        var hmExArtEntities     = new ListBuffer[SuppAssArtExEntity]
        var hmFilterdArtMD      = new HashMap[ArtVarGeb, ArticleInfoEntity]
    	val con 				= RootApp.datasource.getConnection()
    	var articleMD     		= new scala.collection.immutable.HashMap[ArtVarGeb,ArticleInfoEntity]
    	
    try {
      
      con.setAutoCommit(false)
      
      /** Get the In Memory Article Information */
      try {
        
        articleMD = RootApp.proxyMD.getArticleInfoMap() }
      
      catch {
        case e:Exception => {
          throw new Exception ("SuppAssArtExSearchGlue - In memory data not loaded.Please contact Administrator...") 
        }
      }	

        /** 
         * Get the filtered Articles from the Master Data cache Object 
         * Return Value is: HashMap of [ArtVarGeb,ArticleInfoEntity]
         */
        hmFilterdArtMD =  getFilterArticleInfo( params
                                              , articleMD
                                              , artNr
                                              , artDesc
                                              , varNr
                                              , sgNr)     
		 	
		log.info("==============================================================================")		 	
		log.info(" In Memory Article  size:"+hmFilterdArtMD.toList.size)
		log.info("==============================================================================")
		
		/** get all Articles as hash map*/
		if (hmFilterdArtMD.size > 0 ) hmExArtEntities = getExArtEntities(hmFilterdArtMD)
		 	
		 	
		 	/**building art and dc  relation*/
		 	if(hmExArtEntities.size >0 ) hmExArtEntities = getDCInfo(hmExArtEntities,params)
		 	
		 	/**building art,dc and store relation*/
		 	if(hmExArtEntities.size >0 ) hmExArtEntities = setStoreListToDC(hmExArtEntities,params)

		 	/*
		 	 * update moq and factor for the DC and article
		 	 */
		 	log.debug("Start setMOQAndFactor ...Call=>"+hmExArtEntities.size)

		 	if (hmExArtEntities.size > 0 )setMOQAndFactor( hmExArtEntities,con )

		 	log.debug("End setMOQAndFactor ...  Call=>")			 	

//		 	/*set rem.qty artciles at DG level*/
//		 	if(hmExArtEntities.size >0 )setToalRemQty(hmExArtEntities,con,params)

//		 	debugInfo(hmExArtEntities)
		 	
	  		/* Commit the total transaction */
			con.commit()    		
		} catch {			
			case e:Exception => {
				log.error("getStkOrdEntities operation of Articles is failed:" ,e)
				con.rollback()
				throw e
			}
		} finally {			
			
			if (con != null) con.close()
		}//end of try
	 

		
	hmExArtEntities
   }//end of getExchangeArticles     
  
  
  /**
   * set the valid DC to the articles 
   */
  def getDCInfo (lbExArt:ListBuffer[SuppAssArtExEntity],filter: SuppAssSelectedEntity ): ListBuffer[SuppAssArtExEntity]={
    var resultLb = new  ListBuffer[SuppAssArtExEntity]
    
    /** Get the art, dc, st info from in memory data */
	var artDcStInfoMap = RootApp.proxyMD.getArtDCStoreInfoMap(filter.orderDate)
	var mdResult = artDcStInfoMap.filter(ele => (ele.projStatus.equalsIgnoreCase("IWO") 
		&& ele.projId == filter.projektID && ele.bkCode <= 2 &&
		(filter.orderDate.compareTo(ele.fromDt) >= 0 && filter.orderDate.compareTo(ele.toDt)<=0)
		))
			
	/** Loop through each new art param */
	lbExArt.foreach(newParam => {
	  var artID = ArtVarGeb(newParam.art_no, newParam.varnr, newParam.gebi_nr)
	  var li = mdResult.filter(artDcStTreeTnty => {artDcStTreeTnty.avg.equals(artID)})
	  var lbStoreEntities = new ListBuffer[EXStoreEntity]
	  li.foreach(ele => {
	    val dc = EXDCEntity(ele.dcId)
	    val exEntity = SuppAssArtExEntity( newParam.sortGrpNr
			    						  ,newParam.art_no
			    						  ,newParam.art_bez
			    						  ,newParam.sorten_text
			    		 				  ,newParam.varnr
			    		 				  ,newParam.gebi_nr
			    		 				  ,0
			    		 				  ,false
			    		 				  ,0
			    		 				  ,0
			    		 				  ,0
			    		 				  ,false
			    		 				  ,dc
			    		 				  ,ele.hierLfd
	    	)
		resultLb.append(exEntity)
		})  // end of li.foreach
	}) // end of  lbExArt.foreach
	resultLb		
  } // end of getDCInfo
    
  /**
   * set the stores to the  DC for the exchangeble articles 
   */
  def setStoreListToDC (lbExArt:ListBuffer[SuppAssArtExEntity],filter: SuppAssSelectedEntity ): ListBuffer[SuppAssArtExEntity]={
		val resultLb = new  ListBuffer[SuppAssArtExEntity]
		
		/** prepare the list of article and DC list by grouping AVG and DCNR*/
		val li = lbExArt.groupBy(a=>a.art_no+a.varnr+a.gebi_nr +a.dcEntity.dcNr).values
		
		li.foreach(groupEle=>{
			  var lbStore = new ListBuffer[EXStoreEntity]
			  /* preparing the store list*/
			  groupEle.foreach(artEle => {
				  	lbStore.append(EXStoreEntity(artEle.hierLFD))
			  })
			  	/*preparing the DC with store list*/
			    val dcEnt = EXDCEntity(groupEle(0).dcEntity.dcNr,lbStore)
			    
			    /*preparing article with article ,DC and store info*/
				var exEntity =  SuppAssArtExEntity(
		    						   groupEle(0).sortGrpNr
									  ,groupEle(0).art_no
		    						  ,groupEle(0).art_bez
		    						  ,groupEle(0).sorten_text
		    		 				  ,groupEle(0).varnr
		    		 				  ,groupEle(0).gebi_nr
		    		 				  ,0
		    		 				  ,false
		    		 				  ,0
		    		 				  ,0
		    		 				  ,0
		    		 				  ,false
		    		 				  ,dcEnt
    		 				  	)
			    
			    resultLb.append(exEntity)
		})
		resultLb	  
  } // end of setStoreListToDC
    
  /**
   * Update MOQ and FACTOR for the DC and article
   */
  def setMOQAndFactor(lbExArt:ListBuffer[SuppAssArtExEntity],con: Connection)= {
    val pStmt = con.prepareStatement(hierLfd_VL_Sl_Nr.toString())
    try{
      log.debug(" hierLfd_VL_Sl_Nr.toString():"+hierLfd_VL_Sl_Nr.toString() )
      
      			val lisalesHierLfd = List( new RootAppGlue().vlHierLfd, new RootAppGlue().vl)
      			var lfd = 0; var salesLineNr = 0;
      			if(lisalesHierLfd.size >= 2) { lfd = lisalesHierLfd(0); salesLineNr  = lisalesHierLfd(1) }
      			lbExArt.foreach(eleArt => {
      				/*
      				 * Getting  moq and factor for  the DC and article 
      				 */
      			//  log.debug(" setMOQAndFactor: lfd:"+lfd)
      			// log.debug(" setMOQAndFactor: salesLineNr:"+salesLineNr)
		        val liMoqOrdFact = getMOQAndFactor(eleArt.art_no,eleArt.varnr,eleArt.gebi_nr,eleArt.dcEntity.dcNr,lfd,con)       
				var moq = 1f; var orderFactor = false;
				if(liMoqOrdFact.size >= 2) { moq = liMoqOrdFact(0); orderFactor  = (if(liMoqOrdFact(1) == 0f) false else true) }
				
		        eleArt.dcmoq_= (moq)
		        eleArt.dcMoqFactor_= (orderFactor)
 			  
 			 })// end of article
		    }catch {
		    	case sqlE:SQLException => { 
				log.error("updMOQAndFactor for a given filter criteria is failed:" ,sqlE)
				throw sqlE
		    	}
		    	case e:Exception => {
		 		log.error("updMOQAndFactor for a given filter criteria is failed:" ,e)
				throw e
		    	}
	     	} finally {
	     		if (pStmt != null) pStmt.close()
	     	}//end of finally
  } // end of updMOQAndFactor   

 /**
   * To get the moq and  factor   for that DC and article
   */ 	
	def getMOQAndFactor( artNo: Int, varNo: Int, bundleNo: Int,dcNo:Int,storeHielLfd: Int,con: Connection):  ListBuffer[Float] = {		
	  var liResult = new ListBuffer[Float]()
		try {
			var stmt: CallableStatement = con.prepareCall("{call zb020k01.GET_MIAB_MENGE_VIELFACH(?,?,?,?,?,?,?,?)}")

			/* set the input values */
			stmt.setInt(1, artNo)
			stmt.setInt(2, varNo)
			stmt.setInt(3, bundleNo)
			stmt.setInt(4, storeHielLfd)
			stmt.setInt(5, dcNo)
			stmt.setDate(6, new java.sql.Date(new java.util.Date().getTime()));

			/* Register the output values */
			stmt.registerOutParameter(7, java.sql.Types.INTEGER)
			stmt.registerOutParameter(8, java.sql.Types.INTEGER)

			/* Execute the procedure call */
			stmt.execute();

			/* Fetch the result from the out parameters */
			var moq = stmt.getFloat(7)
			var factor = stmt.getFloat(8)

			liResult.append(moq)
			liResult.append(factor)

		} catch {
			case e: Exception => log.error(" getMOQAndFactor:" ,e)
			throw e
		}

		liResult
	}//end of getMOQAndFactor  


  /* 
   *  Prepare stock order article entities
   */
  def getExArtEntities (artMD: HashMap[ArtVarGeb, ArticleInfoEntity]): ListBuffer[SuppAssArtExEntity] = {
    
    var tempResult: ListBuffer[SuppAssArtExEntity]= new ListBuffer()
    artMD.foreach(ele => {	
      val dc = EXDCEntity(0)
	  val artEntity = SuppAssArtExEntity(
	    						   ele._2.sgNr
	    						  ,ele._2.artno
	    						  ,ele._2.articleDescription
	    						  ,ele._2.sortText
	    		 				  ,ele._2.varno
	    		 				  ,ele._2.gbno
	    		 				  ,0
	    		 				  ,false
	    		 				  ,0
	    		 				  ,0
	    		 				  ,0
	    		 				  ,false
	    		 				  ,dc
	    		 				  ,0
	    		 				  )
		 			tempResult.append(artEntity)
	   }) 
	   tempResult
	}//end of getFilterArticleInfo   
  
  
    def getFilterArticleInfo (params: SuppAssSelectedEntity, artMD: scala.collection.immutable.HashMap[ArtVarGeb, ArticleInfoEntity], artNr:String, artDesc:String,varNr:String,sgNr:String ): HashMap[ArtVarGeb,ArticleInfoEntity] = {
		 var hmResult = new HashMap[ArtVarGeb, ArticleInfoEntity]
    	 
		 log.info(" puar: "+params.puar + " / projektID: " + params.projektID + " / artnr: " + artNr+" / artDesc: "+artDesc +" / varNr: "+varNr)
		 
	    /**
	     * Filtered Articles based on the puar.Assuming PUAR always mandatory
	     */    
	    hmResult = getPuarArtikels(params.puar.toString,artMD)
	    log.info(" get Puar Article " + hmResult.size)

	    /*
	     * Filtered artikels based on the  projektID
	     */
	    if(params.projektID != 0 && !params.projektID.equals("")){
	      hmResult = getArtBsdOnPrjIdSearch(params.projektID,hmResult) // pass hmResult as parameter
	    }	    
	    log.info(" get Project Search " + hmResult.size)	    
    
	    /*
		* Filtered artikels based on the  article NUmber
	    */
	    if(artNr != null && !artNr.equals("")){
	      hmResult = getArtBsdOnArtNoSearch(   artNr.toString ,hmResult) // pass hmResult as parameter
	    }
	    log.info(" get Art_nr Search " + hmResult.size)
    
	    /*
	     *Filtered article based on the  artDesc 
	     * 
	     */
	    if(artDesc != null && !artDesc.equals("")){
	      hmResult = getArtBsdOnArtDescSearch(artDesc,hmResult) // pass hmResult as parameter
	    }
	    log.info(" get Description Search " + hmResult.size)
    
	    
	    /*
	     * Filtered Articles based on the varNr 
	     */
	    if(varNr != null && !varNr.equals("")){
	      hmResult = getArtBsdOnvarNoSearch(UFMUtils.doSplit(varNr.toString),hmResult) // pass hmResult as parameter
	    }	
	    log.info(" get Var Search " + hmResult.size)
	    
	    /*
	     * Filtered Articles based on the sgNo 
	     */
	    if(sgNr != null && !sgNr.equals("")){
	      hmResult = getArtBsdOnsgNoSearch(UFMUtils.doSplit(sgNr.toString),hmResult) // pass hmResult as parameter
	    }
	    log.info(" get S/G Search " + hmResult.size)
	    
      hmResult
  	}//end of getFilterArticleInfo
   
   /* 
	* Get the valid articles based on puar, search from MD
	*/
	def getPuarArtikels(puar: String,artMD: scala.collection.immutable.HashMap[ArtVarGeb, ArticleInfoEntity]): HashMap[ArtVarGeb, ArticleInfoEntity] = {
	  var hmResult = new HashMap[ArtVarGeb, ArticleInfoEntity]	
	      artMD.foreach(ele => if(ele._2.eksg == puar.toInt) {
	      hmResult += (ele._1 -> ele._2) // add to the map
	   })
	   //log.debug("filterrd list size:  "+hmResult.size)
	  hmResult
	}//end of getPuarArtikels  

   /* 
	* Get the valid articles based on project id, search from MD
	*/
	def getArtBsdOnPrjIdSearch(projectID: Int, artMD: HashMap[ArtVarGeb, ArticleInfoEntity]): HashMap[ArtVarGeb, ArticleInfoEntity] = {
	  var hmResult = new HashMap[ArtVarGeb, ArticleInfoEntity]	
	      artMD.foreach(ele => if(ele._2.projId == projectID) {
	      hmResult += (ele._1 -> ele._2) // add to the map
	   })
	   //log.debug("filterrd list size:  "+hmResult.size)
	  hmResult
	}//end of getArtBsdOnPrjidSearch	

	/* 
	 * Get the valid articles based on article numbers, search from MD
	 */
	def getArtBsdOnArtNoSearch(artli: String, artMD: HashMap[ArtVarGeb, ArticleInfoEntity]): HashMap[ArtVarGeb, ArticleInfoEntity] = {
	  var hmResult = new HashMap[ArtVarGeb, ArticleInfoEntity]

	  if(artli !=null && artli.trim() != ""){
		val convertedArtli = UFMUtils.doSplit(artli)	    
	  	if(convertedArtli.contains(',')){
	  	  val arrArtikel: Array[String] = if (convertedArtli.contains(','))convertedArtli.split(',') else  Array("")
		     for ( x <- arrArtikel ) {
		         if(checkIfNumber(x)) {
		    	 	  artMD.foreach(ele => if(ele._2.artno == x.toInt) {
				      hmResult += (ele._1 -> ele._2) // add to the map
		    	  })
		        } 
		      }
	  	} else if (artli.contains('>') || artli.contains('<') || artli.contains('=')) {
	  	  // Article string contains either <=, >=, <, >, or = in the beginning
	  	  val convertedArtli = artli.replaceAll("[>;<;%;=]", "").toInt // now contains only the artNo 
	  	  val operation = UFMUtils.getSubStringBeforeFirstRegExMatch(artli, "[0-9]".r) // contains either <, >, <=, >= or =
	  	  if (operation.equals(">")) artMD.foreach(ele => if(ele._2.artno > convertedArtli) hmResult += (ele._1 -> ele._2) ) 
	  	  if (operation.equals("<")) artMD.foreach(ele => if(ele._2.artno < convertedArtli) hmResult += (ele._1 -> ele._2) )
	  	  if (operation.equals(">=")) artMD.foreach(ele => if(ele._2.artno >= convertedArtli) hmResult += (ele._1 -> ele._2) )
	  	  if (operation.equals("<=")) artMD.foreach(ele => if(ele._2.artno <= convertedArtli) hmResult += (ele._1 -> ele._2) )
	  	  if (operation.equals("=")) artMD.foreach(ele => if(ele._2.artno == convertedArtli) hmResult += (ele._1 -> ele._2) )	  	  
	  	  
	  	} else if (artli.contains('%')) {
	  	  // Article String contains a % at the beginning and/or end
	  	  val convertedArtli = artli.replaceAll("[>;<;%;=]", "") // now contains only the artNo
	  	  var searchCase = 0
	      if (artli.startsWith("%")) searchCase = 1
	      if (artli.endsWith("%")) searchCase += 2
	      // now check which operation is necessary
	      if (searchCase == 1) artMD.foreach(ele => if(ele._2.artno.toString.endsWith(convertedArtli)) hmResult += (ele._1 -> ele._2) )
	      if (searchCase == 2) artMD.foreach(ele => if(ele._2.artno.toString.startsWith(convertedArtli)) hmResult += (ele._1 -> ele._2) )
	      if (searchCase == 3) artMD.foreach(ele => if(ele._2.artno.toString.contains(convertedArtli)) hmResult += (ele._1 -> ele._2) )	      
	  	} 
	  	else {
	  	   if(checkIfNumber(artli)) {
	  		artMD.foreach(ele => if(ele._2.artno == artli.toInt) {
		    hmResult += (ele._1 -> ele._2) // add to the map
		   })
	  	  } 
	  	}
	  }
	  //log.debug("filterrd list size:  "+hmResult.size)
	  hmResult
	}//end of getArtBsdOnArtNocSearch		
	

 	/*
	 * checking the number validity
	 */
 	def checkIfNumber(str:String): Boolean  = {
        try {
            Integer.parseInt(str)
        } catch {
          case ex: NumberFormatException => return false
          case _: NumberFormatException => return false
        }
        return true
    }// end of checkIfNumber 	

    /* 
	 * Get the valid articles based on artikel description, search from MD
	 */
	def getArtBsdOnArtDescSearch(artDesc: String, artMD: HashMap[ArtVarGeb, ArticleInfoEntity]): HashMap[ArtVarGeb, ArticleInfoEntity] = {
	  var hmResult = new HashMap[ArtVarGeb, ArticleInfoEntity]
	  /* Apply article description filter, on master list */
        if (artDesc !=null && artDesc.trim() != "") {
          /* Wild card search */
          if (artDesc.trim().startsWith("%") && artDesc.trim().endsWith("%")) {
            var descCriteria = artDesc
            val resDescCriteria = descCriteria.replaceAll("%", "")
            artMD.foreach(ele => if(ele._2.articleDescription.trim().toLowerCase.contains(resDescCriteria.trim().toLowerCase)) {
   	  			hmResult += (ele._1 -> ele._2) // add to the map
		     })
          } else if (artDesc.trim().startsWith("%")) {          	
            var descCriteria = artDesc
            val resDescCriteria = descCriteria.replaceAll("%", "")
            artMD.foreach(ele => if(ele._2.articleDescription.trim().toLowerCase.endsWith(resDescCriteria.trim().toLowerCase)) {
   	  			hmResult += (ele._1 -> ele._2) // add to the map
		     })            
            
          } else if (artDesc.trim().endsWith("%")) {          	
            var descCriteria = artDesc
            val resDescCriteria = descCriteria.replaceAll("%", "")
            
            artMD.foreach(ele => if(ele._2.articleDescription.trim().toLowerCase.startsWith(resDescCriteria.trim().toLowerCase)) {
   	  			hmResult += (ele._1 -> ele._2) // add to the map
		     })               
		     
          } else {
            var descCriteria = artDesc
            artMD.foreach(ele => if(ele._2.articleDescription.trim.equalsIgnoreCase(descCriteria.trim().toLowerCase)) {
   	  			hmResult += (ele._1 -> ele._2) // add to the map
            })
          }  // end of else 
        }// end of "artDesc" null check
	  

	  hmResult
	}//end of getArtBsdOnArtDescSearch	  	 	
	
	/* 
	 * Get the valid articles based on varNo, search from MD
	 */
	def getArtBsdOnvarNoSearch(varNr: String, artMD: HashMap[ArtVarGeb, ArticleInfoEntity]): HashMap[ArtVarGeb, ArticleInfoEntity] = {
	  var hmResult = new HashMap[ArtVarGeb, ArticleInfoEntity]
	  if(varNr !=null && varNr.trim() != ""){
	    val arrSg: Array[String] = if (varNr.contains(','))varNr.split(',')
	  				   else  Array("")	
	  	if(varNr.contains(',')){
		     for ( x <- arrSg ) {
		       if(checkIfNumber(x)) {
	    	 	  artMD.foreach(ele => if(ele._2.varno == x.toInt) {
			      hmResult += (ele._1 -> ele._2) // add to the map
			     })		
		       } 
		     }
	  	}else {
	  	  if(checkIfNumber(varNr)) {
	  		artMD.foreach(ele => if(ele._2.varno == varNr.toInt) {
		    hmResult += (ele._1 -> ele._2) // add to the map
		   })
	  	  } 
	  	}
	  }
	  //log.debug("filtered list size:  "+hmResult.size)
	  hmResult
	}//end of getArtBsdOnvarNoSearch			
	
	
	/* 
	 * Get the valid articles based on sgNr, search from MD
	 */
	def getArtBsdOnsgNoSearch(sgNr: String, artMD: HashMap[ArtVarGeb, ArticleInfoEntity]): HashMap[ArtVarGeb, ArticleInfoEntity] = {
	  var hmResult = new HashMap[ArtVarGeb, ArticleInfoEntity]
	  if(sgNr !=null && sgNr.trim() != ""){
	    val arrSg: Array[String] = if (sgNr.contains(','))sgNr.split(',')
	  				   else  Array("")	
	  	if(sgNr.contains(',')){
		     for ( x <- arrSg ) {
		       if(checkIfNumber(x)) {
	    	 	  artMD.foreach(ele => if(ele._2.sgNr == x.toInt) {
			      hmResult += (ele._1 -> ele._2) // add to the map
			     })		
		       } 
		     }
	  	}else {
	  	  if(checkIfNumber(sgNr)) {
	  		artMD.foreach(ele => if(ele._2.sgNr == sgNr.toInt) {
		    hmResult += (ele._1 -> ele._2) // add to the map
		   })
	  	  } 
	  	}
	  }
	  //log.debug("filtered list size:  "+hmResult.size)
	  hmResult
	} //end of getArtBsdOnsgNoSearch		

  def setAdditionalArticleInfo(artLi: ListBuffer[SuppAssArtExEntity], con: Connection): Unit = {
    var prst: PreparedStatement = null
    var artMD = ListBuffer[ArticleInfoEntity]()
    /* Get the In Memory Article Information */
    artLi.foreach(artEle => {
      try {
        prst = con.prepareStatement(artInfoQry.toString())
        prst.setInt(1, artEle.art_no)
        prst.setInt(2, artEle.varnr)
        prst.setInt(3, artEle.gebi_nr)
//        prst.setDate(4, DateUtil.toSqlDate(artEle.oldestDelDay))
//        prst.setDate(5, DateUtil.toSqlDate(artEle.oldestDelDay))
//        prst.setDate(6, DateUtil.toSqlDate(artEle.oldestDelDay))
        val rs = prst.executeQuery()
        while (rs.next()) {
          artEle.cbb=(rs.getInt("content_bundle"))
//          artEle.=(rs.getString("varDesc"))
//          artEle.desc_=(rs.getString("artDesc"))
          val sorttext = rs.getString("sorttext")
          val sizetext = rs.getString("sizetext")
          val promotion = rs.getString("promotion")
          artEle.sortText_=(sorttext)
          artEle.sizeText_=(sizetext)
          artEle.promotion_=(promotion)
        } // end of while loop
        if (rs != null) rs.close()
      } catch {
        case sqlE: SQLException => {
          log.error("setArticleInfo  failed:" ,sqlE)
          throw sqlE
        }
        case e: Throwable => {
          log.error("setArticleInfo  failed:" ,e)
          throw e
        }
      } finally {
        if (prst != null) prst.close()
      } //end of try
    })
  }
  
  val artInfoQry = """
                        select 
						  art.art_bez as artDesc 
						 ,art.gebi content_bundle 
						 ,art.sg_nummer  sgNr
    					 ,art.sorten_text || art.groessen_text as varDesc
						,art.sorten_text sorttext
			            ,art.groessen_text sizetext
		  				,pa.werbe_info as promotion
						from zb_artikel_view  art , ZB_PROJEKTARTIKEL_XD pa
						where  1=1
						and rownum  = 1 
						and art.art_nr  = ?
						and art.var     = ?
						and art.gebi_nr = ?
		  				and pa.art_nr = art.art_nr   
            			and pa.var =art.var
            			and pa.gebi_nr=art.gebi_nr
	  				"""
	
 /*
  * Query to get the hier lfd
  */
  val hierLfd_VL_Sl_Nr ="""
                        select  rv.hier_lfd as hierLfd
	  						   ,rv.vl       as salesLineNr
                         from zb_vl zv ,rt_vl2 rv
                        where 1               = 1  
	  					  and zv.hier_lfd= rv.hier_lfd
                          and rv.kz_wws != 899
                          and zv.kz_aktiv = 1 and zv.sub_in_hier_lfd is null 
                          and trunc (sysdate) between trunc(rv.gueltig_ab) and trunc(rv .gueltig_bis) 
                          and ROWNUM < 2 
	  			""" 

 	def debugInfo(artEnt: ListBuffer[SuppAssArtExEntity]) = {
	 	artEnt.foreach(ele => {
	 	  log.info("==================Start Debug Information=======================================")
	 	    
	 	  log.info(" artNr:"+ ele.art_no)
	 	  log.info(" varNr:"+ ele.varnr)
	 	  log.info(" gebiNr:"+ ele.gebi_nr)
	 	  log.info(" dcNr:"+ ele.dcEntity.dcNr)
	 	  ele.dcEntity.stEntities.foreach(stEle =>{
	 	    log.info( " store hierlfd: "+stEle.hierLFD)
	 	  } )
	 	  
	 	  log.info(" hierLfd:"+ ele.hierLFD)
	 	  
	 	  
	 	  log.info("=====================End Debug Information=======================================")
	 	})
	}//end of debugInfo 	    

  
  
}