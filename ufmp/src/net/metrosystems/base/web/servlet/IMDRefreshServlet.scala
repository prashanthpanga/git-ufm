package net.metrosystems.base.web.servlet
import javax.servlet.http.{ HttpServlet, HttpServletRequest, HttpServletResponse }
import net.metrosystems.ufm.common.masterdata.ProxyMD
import net.metrosystems.base.web.RootApp

class IMDRefreshServlet extends HttpServlet {
  val pwd = "jeffaimd$321"

  override def service(req: HttpServletRequest, res: HttpServletResponse) = {
    val out = res.getWriter()
    res.setContentType("text/html")

    try {
      val user = req.getParameter("user")
      if (user != null && user.equals(pwd)) {
        val actualInterval = ProxyMD.IMDRefreshInterval
        val inputInterval = req.getParameter("intervel")
        val actualFlag = ProxyMD.isRefresh
        val refreshFlag = req.getParameter("flag")
        var output = ""
        var message = ""
        if (inputInterval != null) {
          val newIntervel = inputInterval.toInt
          if (actualInterval != newIntervel) {
            ProxyMD.IMDRefreshInterval = newIntervel
            message = "Updated New intervel Now actor checks updates for every" + newIntervel + "mins!!!"
          } else {
            message = "Old and New intervel are same!! No changes are applied!!!"
          }
        }
        if (refreshFlag != null) {
          refreshFlag match {
            case "true" => {
              if (actualFlag) {
                message = "In Memory Refresh arleady running !!!!"
              } else {
                message = "In Memory Refresh started successfully !!!!"
                ProxyMD.isRefresh = true
                RootApp.proxyMD.doArticleRefresh()
                RootApp.proxyMD.doStoreRefresh()
                RootApp.proxyMD.doArtDCStRelRefresh()
              }

            }
            case "false" => {
              if (!actualFlag) {
                message = "In Memory Refresh not running !!!!"
              } else {
                message = "In Memory Refresh stopped successfully !!!!"
                ProxyMD.isRefresh = false
              }

            }
            case "all" => {
              ProxyMD.isRefresh = false
              RootApp.proxyMD.doReloadAll()
              message = "In Memory Reload started successfully !!!!"
            }
          }
        }
        out.println(getDisplayOutput(message))
        out.flush()
        out.close()
      }
    } catch {
      case e: Exception => out.println(e.printStackTrace())
    }

  }

  def getDisplayOutput(output: String = "") = {
    val head = """
      <html>
      <head>
      <META HTTP-EQUIV='PRAGMAS' CONTENT='NO-CACHE'>
      <META HTTP-EQUIV='CACHE-CONTROL' CONTENT='NO-CACHE'>
      </head>
      <body>
         <form method='POST' action='IMDRServlet.do?user=""" + pwd + """ '>            
         <H1>UFM In Memory Data Refresh</H1>
            <table><tr>      
    """
    val col1 = "<td><a href='./IMDRServlet.do?user=" + pwd + "&flag=true'>START</a></td>"
    val col2 = "<td><a href='./IMDRServlet.do?user=" + pwd + "&flag=false'>STOP</a></td>"
    val col3 = "<td><a href='./IMDRServlet.do?user=" + pwd + "&flag=all'>RELOAD</a></td></tr>"
    val col4 = "<tr><td><input type='text' id='intervel' name='intervel' value='" + ProxyMD.IMDRefreshInterval + "' style='width: 50'></td>"
    val col5 = "<td><input type='submit' value='Submit'></td></tr>"
    val body = col1 + col2 + col3 + col4 + col5
    val tail = """
       </tr>
      </table>
      </form></body></html>
    """
    val newText = "<br><p><b>" + output + "</b></p>"
    head + body + newText + tail
  }

}