 $(function(){
	    $(window).resize(function(){
	        var headerHeight = $('#headercols').height();
	        eventHeight = headerHeight + 2;
	        if ($('#refreshPage').length==1){
	        	$('#pagecontent').css('top','2px');
	        }else {
	        	$('#pagecontent').css('top',eventHeight + 'px');
	        }
	    }).resize();    
	});