utility scala-sql
=================

scala-sql 是一个轻量级的 Scala JDBC 库，基于 Scala 3.9.0 LTS，提供类型安全、简洁的 Scala API。
- 没有新概念。你会用 JDBC，就会发现 scala-sql 很自然。只需要 1-2 小时，你就会完全熟悉。
- Scala 风格，强类型支持、case class / NamedTuple 支持（不可变风格）。
- 可以通过 `JdbcValueAccessor` 扩展新数据类型。
- 通过 macro 提供强大的类型支持。
- 编译时期的 SQL 语法检查。
- 提供 `Row` 类型，无需定义 case class 也可以读取数据。
- 提供强类型的 batch API。
- 提供 `BeanBuilder`，在编译期安全地转换 case class 与 NamedTuple。


# 基本用法
scala-sql 为 `java.sql.Connection` & `java.sql.DataSource` 提供了如下增强的方法:
- executeUpdate
  ```scala
    dataSource executeUpdate sql"""update table set name = ${name} and age = ${age} where id = ${id}"""
  ```
  你可以理解上面的代码等同于如下的Java代码:
  ```java
    DataSource dataSource = ...;
    Connection conn = null;
    PreparedStatement ps = null;
    try {
      conn = dataSource.getConnection();
      ps = conn.prepareStatement("update table set name = ? and age = ? where id = ?")
      ps.setString(1, name);
      ps.setInt(2, age);
      ps.setInt(3, id);
    
      ps.executeUpdate
    }
    finally {
      try {
          if(ps != null) ps.close();
      }
      catch(SQLException ex){}
      try {
          if(conn != null) conn.close();
      }
      catch(SQLException ex) {}
    }
  }
    ```
  这个例子给出了 scala-sql 的最基本用法，他就是一个JDBC的简单封装，而没有引入更多的概念。
  
  在这个例子中，展示了scala-sql的最重要的一个特性：sql插值。他有如下特点：
  - `${expr}` 不是字符串拼接，而是作为参数传递，因此，使用插值，没有SQL注入风险。
  - `${expr}` 是强类型检查的。诸如 `java.sql.Connection` 或者 `java.swing.JFrame` 这样的值，在编译期间就会报错。
  - scala-sql 支持基本的数据类型，包括：`boolean`, `byte`, `short`, `int`, `float`,
  `double`, `string`, `java.math.BigDecimal`, `java.sql.Date`, `java.sql.Time`, `java.sql.Timestamp` 等.
  - 支持 scala友好的数据类型 `scala.BigDecimal`, 
  - 支持 `scala.Option[T]` 这里T是上述合法的类型。
  - 可以扩展支持新的类型 T，只需要提供一个隐士值 `JdbcValueAccessor[T]` 就可以像上述的基本类型一样的作为 `${expr}`传递给sql，以及使用在下面
  需要映射的`case class`中。
  - 如果你使用 SQL"" 字符串插值，还可以享受到在编译期间的SQL语法检查功能。 这个检查功能是通过连接到编译时期的一个数据库进行验证的，可以检查
  包括语法、字段名在列的一系列错误。
    
- rows
  ```scala
    case class User(name: String, age: Int)
  
    val users: List[User] = dataSource.rows[User](sql"select * from users where name like ${name}")
  ```
  scala-sql 提供了一个简单的 ORM 机制，在这个例子中，我们只需要定义一个 `case class`，就可以完成从ResultSet到 case class的映射工作。而且，
  有别于其他的框架，scala-sql是通过 Macro，在编译时期就自动生成了从 ResultSet 到 Case Class 的转换代码，不会使用到反射方式，性能非常高。

  `rows[T](sql)` 这里的 T 可以是：
  - Case Class，宏会在编译期自动生成 `ResultSetMapper`。
  - NamedTuple，字段标签与 ResultSet 列标签匹配（不一致时使用 SQL 别名）：
    ```scala
    type UserRow = (id: Int, name: String, active: Boolean)
    val rows = dataSource.rows[UserRow](sql"select id, name, is_active as active from users")
    ```
  - `Row`，可以理解为离线的 ResultSet 行，提供 `getInt(index)`、`getString(name)` 等 API。
  - 基础类型，单列查询可直接使用 `rows[Int](sql"select count(*) from users")`，支持 `Byte/Short/Int/Long/Float/Double/BigDecimal/String/Date/Timestamp` 以及 `String | Null` 等可空类型。

- eachRow
  ```scala
  dataSource.eachRow(sql"select * from users where name like ${name}") { u: User =>
    ...
  }
  ```
  与 `rows` 相似，在迭代中执行代码，而不是返回 `List[T]`；同样支持 Case Class、NamedTuple、`Row` 和基础类型。
- [batch 处理](docs/batch.md)
  scala-sql提供了一种友好的方式来处理batch insert/update.
  ```scala
  case class User(name:String, age:Int, email: String)

  def main(args: Array[String]): Unit = {

    val conn = SampleDB.conn

    // 代码块接收 User 作为参数，返回一个字符串插值。目前，仅支持在代码块的最后一个表达式是字符串插值。但前面代码可以自由，例如，进行必要的计算。
    // 返回的 batch 对象，后续可以使用 addBatch(user: User) 来处理单行的插入，并以成批的方式进行提交。
    // 也可以设置 autoCommitCount（批次提交记录数） 或者手动 commit 提交一批数据。
    val batch = conn.createBatch[User] { u =>
      val name = u.name.toUpperCase()
      sql"insert into users(name, age, email) values(${name}, ${u.age}, ${u.email})"
    }
    
    val users = User("u1", 10, "u1") :: User("u2", 20, "u2") :: Nil

    users.foreach { u =>
      batch.addBatch(u)
    }

    batch.close()

    // print the rows for test
    conn.rows[User]("select * from users").foreach(println)

  }
  ```
  scala-sql 还提供 `conn.createMysqlBatch` 方式，支持 MySQL 的特定语法：`insert into table set col1=?, col2 =?`，并在编译期转化为 `insert into table (col1, col2) values(?,?)` 的形式，使其也具备批量提交的能力。
  `dataSource.createBatch` / `createMysqlBatch` 返回的 batch 会持有连接，并在 `batch.close()` 时关闭；`conn.createBatch` / `createMysqlBatch` 的连接仍由调用方管理。
- generateKey
- withStatement
  ```scala
  dataSource.withStatement { stmt: Statement => ...
  }
  ```
- withPreparedStatement
- withConnection
  ```scala
  dataSource.withConnection { conn: Connection => ...
  }
  ```
- withTransaction
  ```scala
  dataSource.withTransaction { conn: Connection => ...
  }
  ```

# NamedTuple 与 BeanBuilder
Scala 3 的 `NamedTuple` 可以直接用于 `rows`、`row`、`eachRow` 和 `BeanBuilder`：

```scala
case class User(id: Int, name: String, active: Boolean)
type UserRow = (id: Int, name: String, active: Boolean)

val users = dataSource.rows[UserRow](sql"select id, name, is_active as active from users")
val row: UserRow = BeanBuilder.build[UserRow](User(1, "Alice", true))
val user: User = BeanBuilder.build[User](row)
```

`BeanBuilder.build[T](sources...)(additions...)` 按字段名在 case class 与 NamedTuple 之间转换，支持嵌套结构、`Option`、集合以及自身/互递归类型。

# 编译期语法检查
scala-sql 可以在编译时对源代码中的sql"statement"进行语法检查，诸如SQL语法错误，或者错误的表名、字段名拼写错误等，可以自动检查出来
1. 在当前目录下编辑 scala-sql.properties 文件。 
2. 设置 default.url, default.user, default.password, default.driver 信息，使之指向一个用于进行类型检查的数据库。
3. 使用 SQL"" 插值。
4. 如果我们的项目中会访问多个数据库，我们可以在最外层的类上加上 `@db(name="some")` 注释, 在配置文件中定义：`some.url, some.user, some.password, some.driver` 

# JdbcValue[T]， JdbcValueAccessor[T]
scala-sql defines type class `JdbcValueAccessor[T]`, any type which has an implicit context bound of `JdbcValueAccessor`
can be passed into query, and passed out from ResultSet. 
This include:
- primary SQL types, such as `byte`, `short`, `int`, `string`, `date`, `time`, `timestamp`, `BigDecimal`
- scala types: such as `scala.BigDecimal`
- optional types. Now you can pass a `Option[BigDecimal]` into statement which will auto support the `null`
- customize your type via define a implicit value `JdbcValueAccessor[T]`

# ResultSetMapper[T]
scala-sql define type class `ResultSetMapper[T]`, any type which has an implicit context of `ResultSetMapper`
can be mapped to a ResulSet, thus, can be used in the `rows[T]`, `row[T]`, `eachRow[T]` operations.

instead of writing the ResultSetMapper yourself, scala-sql provide a Macro which automate generate the
mapper for Case Class. 

So, does it support all `Case Class` ? of couse not, eg. you Case class `case class User(name: String, url: URL)` is not supported because the url field is not compatible with SQL. the scala-sql Macro provide a stronger type check mechanism for ensure the `Case Class` is able to mapping from ResultSet. 

sbt 依赖:
=====
```sbt
libraryDependencies += "com.github.wangzaixiang" %% "wsql" % "3.0.0-RC2"
```
