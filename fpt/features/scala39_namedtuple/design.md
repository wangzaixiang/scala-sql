# Feature: scala39_namedtuple

## 背景

当前 `scala-sql` 使用 Scala 3.3.3 编译。目标是升级到 Scala 3.9.0 LTS，并在升级后的编译器基础上增加 Scala 3 NamedTuple 支持。

## 目标

1. 将 `build.sbt` 的 Scala 版本升级到 3.9.0 LTS，并保证现有代码、宏与测试在 3.9.0 下编译和运行通过。
2. 为 NamedTuple 提供与现有 case class 一致的数据访问能力：
   - `ResultSetMapper` 可以从 `ResultSet` 按字段标签映射到 NamedTuple。
   - `BeanBuilder` 支持以 NamedTuple 作为源对象或目标类型进行字段映射。
   - 与现有 `sql"..."`、`rows[T]`、`row[T]` 等 API 组合使用。

## 范围

- 升级 `build.sbt` 的 `scalaVersion`、必要时的 sbt/插件版本及 `scalacOptions`。
- 修复 Scala 3.9 编译器升级带来的源码/宏兼容问题，不改变已有公共 API 的行为。
- 新增 NamedTuple 的 `ResultSetMapper` 与 `BeanBuilder` 支持及对应测试。
- 不改变既有 case class 映射、SQL 参数绑定和 `Row` 行为。

## 设计要点

### Scala 3.9 升级

- 使用 `sbt` 全量编译与测试作为升级验收。
- 保持 `-Yexplicit-nulls` 不变，使用 `String|Null` 等既有类型约定。
- 若 3.9 的宏/反射 API 有变更，优先最小化修改且保持生成代码的性能特征。

### NamedTuple 映射

- 反射 API 实验与实现参考见 [`namedtuple_reflection.md`](./namedtuple_reflection.md)。
- 通过 Scala 3 的 NamedTuple 类型与 `Tuple`/`NamedTuple` API 读取字段标签与值。
- `ResultSetMapper[NamedTuple]`：
  - 按字段标签对应的列名从 `ResultSet` 读取值。
  - 默认 `IdentityMapping`；`@UseColumnMapper` 写在 NamedTuple 类型别名上时，需要通过显式 `given ResultSetMapper[Alias] = ResultSetMapper.derived[Alias]` 保留别名信息（`material` 自动派生会在隐式解析时展开别名）。
  - 复用已有 `JdbcValueAccessor[T]` 与 `Option`/默认语义（NamedTuple 无默认值）。
- `BeanBuilder`：
  - NamedTuple 作为源对象时按标签提供字段。
  - NamedTuple 作为目标类型时按标签构造。
  - 与 case class 之间以及 NamedTuple 之间保持已有转换规则（直接匹配、Option、集合、嵌套转换）。
  - 支持自身/互递归类型（如 `case class Node(next: Option[Node])`、`case class A(a: Option[(a: A)])`）：产品类型转换使用局部 lazy 转换函数作为递归边界，避免宏在展开期无限递归，并在运行时递归构建任意深度的嵌套值。
  - `BeanBuilder.build` 的 `sources` 参数由 `AnyRef*` 放宽为 `Any*`（NamedTuple 静态上不满足 `AnyRef`，仅满足其 `AnyNamedTuple` 上界）；这是源码兼容的扩展。
  - 注意：直接把 NamedTuple 字面量作为 `BeanBuilder.build[T](...)` 的 varargs 参数时，编译器会将其适配为底层 Tuple 而丢失标签；应先用带 NamedTuple 类型的变量/别名持有，再传入（例如 `val nt: (name: String, age: Int) = (...); BeanBuilder.build[T](nt)`）。
  - `DataSourceOps.createBatch` / `createMysqlBatch` 直接通过宏生成 DataSource 批次，由批次持有连接并在 `Batch.close()` 时关闭；`ConnectionOps` 版本仍由调用方管理连接。

## 非目标

- 不支持 NamedTuple 的运行时反射/动态字段名。
- 不修改现有 `joinRowsN`/`joinRowN` 的签名。

## 验收标准

- `sbt test` 在 Scala 3.9.0 下全部通过，无新增编译告警。
- 新增 NamedTuple 测试覆盖：
  - 简单类型/可空/Option 字段的 ResultSet 映射；
  - column 名与标签不一致时的错误处理（缺失列行为与 case class 一致）；
  - NamedTuple 与 case class 之间的 BeanBuilder 转换；
  - 缺失字段、嵌套 NamedTuple/集合等边界情况。
- 每个 Phase 完成后更新 `task_list.md` 并按规范提交。
