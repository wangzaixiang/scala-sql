# NamedTuple 反射实验记录（Scala 3.9.0 LTS）

本文档记录在正式修改 `ResultSetMapper` / `BeanBuilder` 之前，对 Scala 3.9.0 LTS NamedTuple 反射能力的验证结果。实验均通过 `scala.quoted` / `quotes.reflect` 临时 probe 宏完成，probe 代码已删除。

## 结论摘要

1. NamedTuple 在 Scala 3.9.0 提供 `scala.deriving.Mirror.ProductOf`，现有 `ResultSetMapper.material[T: Mirror.ProductOf]` 与 `BeanBuilder.build[T: Mirror.ProductOf]` 泛型入口可以直接命中 NamedTuple。
2. 但现有宏实现依赖 case class 的 `symbol.caseFields` / `companionClass` / `Select.unique(term, field)`，NamedTuple 均不支持；必须在宏中增加 NamedTuple 分支。
3. NamedTuple 类型可通过 `TypeRepr.of[T].dealias` 精确识别为 `AppliedType(scala.NamedTuple$.NamedTuple, List(namesTuple, valuesTuple))`。
4. 字段标签与字段类型可直接从 names/values 两个 tuple 类型提取；字段值读取在宏中不能使用 `Select.unique`，但可以通过 `asInstanceOf[Tuple].productElement(i)` 安全读取。
5. 构造 NamedTuple 可通过 `Mirror.ProductOf[T].fromProduct(tuple)` 完成（已编译并运行通过）；字面量 AST 使用 `NamedTuple.build[Names]()(TupleN(...))`。

---

## 1. 类型表示与识别

实测环境：Scala 3.9.0 LTS。

| 输入类型 `T` | `TypeRepr.of[T]` | `TypeRepr.of[T].dealias` |
|---|---|---|
| `(name: String, age: Int)` | `AppliedType` | `NamedTuple[Tuple2["name", "age"], Tuple2[String, Int]]` |
| `type NT = (name: String, age: Int)` | `TypeRef`（指向别名） | 同上，`dealias` 后为 `AppliedType` |
| `NamedTuple.Empty` | `TypeRef` | `NamedTuple[EmptyTuple, EmptyTuple]` |
| `(id: Int, name: String \| Null, tags: Option[String])` | `AppliedType` | `NamedTuple[Tuple3["id", "name", "tags"], Tuple3[Int, String \| Null, Option[String]]]` |

识别方式：

```scala
TypeRepr.of[T].dealias match
  case AppliedType(tycon, List(namesTpe, valuesTpe))
    if tycon.typeSymbol.fullName == "scala.NamedTuple$.NamedTuple" =>
    // NamedTuple
  case _ =>
    // 其他类型
```

补充实测：

- 外层类型构造器 `tycon.typeSymbol.fullName == "scala.NamedTuple$.NamedTuple"`，`owner == "scala.NamedTuple$"`。
- 字段名 tuple 的结构为 `Tuple1[...]` / `Tuple2[...]` / `Tuple3[...]`，元素是 `ConstantType(StringConstant("name"))`。
- 字段值 tuple 的元素是字段类型 `TypeRepr`，包含 `String | Null`、`Option[String]` 等。
- 空 NamedTuple 的 names/values 均为 `scala.Tuple$package.EmptyTuple`（`CachedTermRef`），实现时需单独处理或按空 tuple 递归。
- 实现上建议递归展开 tuple 类型，兼容 `TupleN`、`*:`、`EmptyTuple`，不要只依赖 `TupleN` 分支。

## 2. Symbol 行为（与 case class 的差异）

| 类型 | `TypeTree.of[T].symbol` | `Flags.Case` | `caseFields` | `companionModule.exists` |
|---|---|---|---|---|
| 直接写 `(name: String, age: Int)` | `<none>` | `false` | `List()` | `false` |
| 类型别名 `type NT = (...)` | 别名 symbol（如 `probe.ProbeModel$.NT`） | `false` | `List()` | `false` |

这解释了为什么当前宏会在 NamedTuple 上失败：

```scala
// ResultSetMapperMacros.scala
val sym = TypeTree.of[T].symbol
val comp = sym.companionClass
val module = Ref(sym.companionModule) // <-- NamedTuple: AssertionError: expected a term symbol
```

`@UseColumnMapper` 注解实验：

```scala
@wsql.UseColumnMapper(classOf[wsql.Camel2UnderscoreMapper])
type NT2 = (userName: String, userId: Int)
```

- 在 `TypeTree.of[T].symbol`（未 dealias 的别名 symbol）上可以读到 `sym.annotations == List(wsql.UseColumnMapper)`。
- `tpe.typeSymbol.annotations` 同样可读到该注解。
- 直接写出的匿名 NamedTuple 类型没有注解。

结论：若要支持 NamedTuple 类型的列名映射注解，应在 `dealias` 之前从原始类型/别名 symbol 提取注解；否则默认使用 `IdentityMapping`。

补充实测（实现阶段）：`rows[MappedRow]` 走 `ResultSetMapper.material` 自动派生时，隐式解析会把类型别名 `MappedRow` 展开为底层 NamedTuple 类型，别名上的注解随之丢失；若通过显式 `given ResultSetMapper[MappedRow] = ResultSetMapper.derived[MappedRow]` 并在作用域内 `import ...given`，则宏内的 `T` 保留别名 symbol，可正确读取 `@UseColumnMapper`。因此 NamedTuple 默认使用 `IdentityMapping`，自定义 mapper 需显式 given。

## 3. Mirror API

实测 `summon[Mirror.ProductOf[(name: String, age: Int)]]` 可解析，镜像信息如下：

```text
MirroredType      = (name: String, age: Int)
MirroredMonoType  = (name: String, age: Int)
MirroredLabel     = "NamedTuple"
MirroredElemTypes = (String, Int)          // 类型层面为 String *: Int *: EmptyTuple
MirroredElemLabels = ("name", "age")       // 类型层面为 "name" *: "age" *: EmptyTuple
```

验证行为：

```scala
val m = summon[Mirror.ProductOf[(name: String, age: Int)]]
compiletime.constValueTuple[m.MirroredElemLabels]  // => ("name", "age")
val nt = m.fromProduct(("x", 1))                   // => (name = "x", age = 1)
nt.name  // "x"
nt.age   // 1
```

宏中生成构造代码的最小可行方式（已编译并运行）：

```scala
val mirror = Expr.summon[Mirror.ProductOf[T]].get
'{ $mirror.fromProduct(Tuple.fromArray(Array[Any]($a, $b))) }
```

`Mirror.ProductOf.fromProduct` 的返回类型是 `MirroredMonoType =:= T`，可用 `asExprOf[T]`（或 `'{ ... }.asExprOf[T]`）得到 `Expr[T]`。

另一种构造方式来自编译器对 NamedTuple 字面量的脱糖，AST 为：

```scala
NamedTuple.build[("name", "age")]()(Tuple2(v1, v2))
```

即 `NamedTuple.build[Names]()(tuple)`。实现时可在“最小可行方案（`fromProduct` + `Tuple.fromArray`）”与“避免每行 Array 分配（直接构造 `TupleN.apply` / `NamedTuple.build`）”之间选择；前者已实测通过，后者可进一步优化。

## 4. 字段值读取与运行时表示

在普通 Scala 代码中 NamedTuple 支持字段访问与 `.toTuple`：

```scala
val nt: (name: String, age: Int) = (name = "Alice", age = 30)
nt.name
nt.age
nt.toTuple
```

但 quotes 反射层面与源码语法不同：

- `Select.unique(term, "name")` **失败**：`value name is not a member of (name: String, age: Int)`。
- `Select.unique(term, "toTuple")` **失败**：`value toTuple is not a member ...`（提示可 import 扩展方法 `NamedTuple.toTuple`）。
- 编译器对 `nt.name` 的 AST 脱糖为：`NamedTuple.apply` + `NamedTupleDecomposition.apply` + opaque 类型 cast，并不是真实成员方法。

实测可用的宏内读取方案：

```scala
val tuple = '{ $term.asInstanceOf[Tuple] }
val elem  = '{ $tuple.productElement($idx) }
'{ $elem.asInstanceOf[R] }
```

运行时验证：

- `nt == ("Alice", 30)` 为 `true`，`nt.hashCode == ("Alice", 30).hashCode`。
- `nt.asInstanceOf[Tuple]` 后 `productArity == 2`。
- NamedTuple 的静态类型不是 `Product`（`val p: Product = nt` 编译失败），但运行时表示就是底层 Tuple，因此转成 `Tuple` 后按索引读取是安全的。
- `NamedTuple` 定义是不透明类型，底层就是值 tuple：`opaque type NamedTuple[N <: Tuple, +V <: Tuple] = V`。

## 5. 对两个宏实现的具体影响

### 5.1 ResultSetMapper

入口不变：

- `ResultSetMapper.material`（自动派生）和 `ResultSetMapper.derived`（显式派生）都调用 `ResultSetMapperMacros.resultSetMapperImpl[T]`。
- 不需要新增单独的 `given ResultSetMapper[NamedTuple[...]]`，避免与 `material[T: Mirror.ProductOf]` 产生隐式优先级/歧义。

需要在 `resultSetMapperImpl` 最早处分支：

1. 保存原始 `origTpe = TypeRepr.of[T]`、`origSym = TypeTree.of[T].symbol`。
2. 判断 `origTpe.dealias` 是否为 NamedTuple（见第 1 节）。
3. NamedTuple 分支：
   - 列名 mapper：从 `origTpe`/别名 symbol 读取 `@UseColumnMapper`，否则 `IdentityMapping`。
   - 从 names tuple 提取标签、从 values tuple 提取字段类型（递归展开至 `TupleN` / `*:` / `EmptyTuple`）。
   - 对每个字段复用现有逻辑：
     - `Option[T]`：无默认值，缺列返回 `None`，使用 `withDefaultOptionAnyVal` / `withDefaultOptionAnyRef`；
     - 非 `Option`：使用 `withoutDefault[ft](columnName, rs)`；
     - 无 `JdbcValueAccessor[ft]` 时编译期报告错误。
   - 构造结果：`Mirror.ProductOf[T].fromProduct(tuple)` 或 `NamedTuple.build`。
   - 空 NamedTuple 单独处理为零字段结果。
4. 非 NamedTuple 继续走现有 case class 分支，行为不变。

### 5.2 BeanBuilder

现有 `BuilderMacros.buildCaseClassImpl` 有四处假设 case class：

- `assert(TypeTree.of[T].symbol.flags.is(Flags.Case))`（目标类型检查）。
- `sourceFields` 只保留 `_.tpe.typeSymbol.flags.is(Flags.Case)` 的源对象（NamedTuple 源会被过滤掉）。
- 源字段取值使用 `Select.unique(term, name)`（NamedTuple 会失败）。
- 目标构造使用 `Select(New(TypeTree.of[T]), primaryConstructor)`（NamedTuple 无构造器 symbol）。

实现阶段补充实测：

- 宏参数中的局部变量 `val nt: (id: Int, name: String)` 在 `term.tpe` 中表现为单例类型 `nt.type`（`TermRef`），必须使用 `term.tpe.widen` 后再 `dealias`/识别 NamedTuple；直接 `term.tpe.dealias` 仍停留在 `TermRef`。
- `sources` 参数原为 `AnyRef*`，但 NamedTuple 静态类型不满足 `AnyRef`（其不透明类型上界为 `AnyNamedTuple`），会导致 `BeanBuilder.build[User](nt)` 无法通过重载解析；需放宽为 `Any*`。
- 直接把 NamedTuple 字面量作为 varargs 参数传入 `BeanBuilder.build[T]((name = "x", age = 1))` 时，编译器在向 `Any*` 适配时会将其类型变为底层 `Tuple2`，标签信息在 AST 中丢失；先赋给带 NamedTuple 类型的变量再传入可保留标签。`Wrapper` 等 case class 字段中的 NamedTuple 因字段声明类型明确，可正常保留。

需要补充：

- 目标/源类型统一判断“是否 NamedTuple”（`dealias` 后 `AppliedType` + 构造器符号判断）。
- 源 NamedTuple：按标签取字段类型，值表达式使用 `term.asInstanceOf[Tuple].productElement(i).asInstanceOf[T_i]`。
- 目标 NamedTuple：
  - 字段标签来自类型；无默认参数与 companion。
  - 缺失 `Option` 字段仍默认 `None`；缺失非 `Option` 字段编译期报错。
  - 构造使用 `Mirror.ProductOf[T].fromProduct(tuple)` / `NamedTuple.build`。
- `tryBuildExpr` 中的递归转换：
  - 增加 NamedTuple ↔ NamedTuple、case class ↔ NamedTuple 的转换分支；
  - 集合 `mapElement` / `mapContainerAndElement` 通过 `tryBuildFunc` 进入 `tryBuildExpr`，补充后会自动支持 `Seq[NamedTuple]`、`List[CaseClass]` 等转换。
  - 现有 `caseClassConvert` 只判断 `Flags.Case`，NamedTuple 需要纳入。
- `BeanBuilder.build[T: Mirror.ProductOf]` 公开签名无需修改（NamedTuple 有 `Mirror.ProductOf`）。

## 6. 后续实现注意事项

- 保持 `-Yexplicit-nulls` 不放松；NamedTuple 转 `Tuple` 是表示层安全转换。
- NamedTuple 无默认参数、无 companion，不能复用 `defaultParamsForCaseClass`。
- 注意 tuple arity：`Tuple1`/`Tuple2`/`Tuple3` 已实测；实现时统一递归展开，兼容空 tuple、`*:` 及其他 arity。
- `ResultSetMapper` 的 `@UseColumnMapper` 对 NamedTuple 类型别名可行（实验已验证注解可见），但正式实现需保证从 `dealias` 之前的 symbol 读取。
- 现有 `sql"..."` / `JdbcValueAccessor` / `Row` / `Batch` / `joinRowsN` 不需要修改。
