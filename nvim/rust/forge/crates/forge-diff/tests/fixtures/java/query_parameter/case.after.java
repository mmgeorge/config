import java.sql.Connection;
import java.sql.PreparedStatement;
import java.sql.SQLException;

class Records {
    PreparedStatement recent(Connection db, int year) throws SQLException {
        var query = db.prepareStatement(
            "select title from catalog where year >= ? order by year");
        query.setInt(1, year);
        return query;
    }
}
