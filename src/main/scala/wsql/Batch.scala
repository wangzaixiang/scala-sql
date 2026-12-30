package wsql

import java.sql.{Connection, PreparedStatement, SQLType, Types}
import javax.sql.DataSource
import scala.language.experimental.macros

trait Batch[T] {

  var autoCommitCount : Int = 256

  def addBatch(value: T): Unit

  def commit(): Unit

  def close(): Unit

}

object BatchImpl:
  def apply[T](conn: Connection, statement: String, proc: T=>List[JdbcValue[?]|Null]) =
    new BatchImpl[T](conn, statement, false)(proc)

  /** Creates a batch that owns its connection and closes it when `close()` is called. */
  def fromDataSource[T](datasource: DataSource, statement: String, proc: T=>List[JdbcValue[?]|Null]): Batch[T] =
    val conn = datasource.getConnection.nn
    new BatchImpl[T](conn, statement, true)(proc)

class BatchImpl[T](conn: Connection, statement: String, closeConnectionOnClose: Boolean = false)( proc: T => List[JdbcValue[?]|Null] ) extends Batch[T] {

  val stmt: PreparedStatement =
    try conn.prepareStatement(statement).nn
    catch
      case ex: Throwable =>
        if closeConnectionOnClose then conn.close()
        throw ex

  var toBeCommit = 0

  def addBatch(value: T): Unit =
    val args: Seq[JdbcValue[?]|Null] = proc(value)
    var idx = 1

    while( idx <= args.size )
      val para = args(idx-1)
      if(para == null) stmt.setNull(idx, Types.CHAR)
      else para.passIn(stmt, idx)

      idx += 1

    stmt.addBatch()
    toBeCommit += 1
    if(toBeCommit >= autoCommitCount)
      stmt.executeBatch()
      toBeCommit = 0


  override def commit(): Unit =
    if(toBeCommit > 0)
      stmt.executeBatch()
      toBeCommit = 0

  override def close(): Unit =
    try
      commit()
    finally
      try stmt.close()
      finally
        if closeConnectionOnClose then conn.close()

}
