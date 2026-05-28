import java.sql.*;
public class TryJdbc {
  public static void main(String[] args) {
    String url = "jdbc:oracle:thin:@(DESCRIPTION=(ADDRESS=(PROTOCOL=TCP)(HOST=mdexacs01-ohmwt-scan.exacli.prod1fra.oraclevcn.com)(PORT=1521))(CONNECT_DATA=(SERVICE_NAME=MD23DED_APP.exacli.prod1fra.oraclevcn.com)))";
    String user = "dbart";
    String pw = "europa";
    try {
      DriverManager.setLoginTimeout(15);
      System.out.println("Trying connect to: " + url);
      Connection c = DriverManager.getConnection(url, user, pw);
      System.out.println("Connected OK: autoCommit="+c.getAutoCommit());
      c.close();
    } catch (Exception e) {
      e.printStackTrace();
      System.exit(2);
    }
  }
}