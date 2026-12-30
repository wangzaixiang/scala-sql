package wsql

import java.sql.{PreparedStatement, ResultSet}

/**
 *
 */
trait DbEnum:
  val id: Int
  val name: String

  override def toString: String = s"$id:$name"
  override def hashCode() = id

  override def equals(obj: scala.Any): Boolean =
    obj match
      case null => false
      case other: DbEnum =>
        (this eq other) || (getClass.isInstance(other) && other.id == this.id)
      case _ => false


class DbEnumJdbcValueAccessor[T <: DbEnum](valueOf: Int => T) extends JdbcValueAccessor[T]:
    override def passIn(stmt: PreparedStatement, index: Int, value: T): Unit = stmt.setInt(index, value.id)

    override def passOut(rs: ResultSet, index: Int) = valueOf( rs.getInt(index) )

    override def passOut(rs: ResultSet, name: String): T = valueOf( rs.getInt(name) )
