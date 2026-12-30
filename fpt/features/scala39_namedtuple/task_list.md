# scala39_namedtuple Task List

**Git Branch**: `feature/scala39_namedtuple`
**Base Branch**: `master`
**Status**: ⏳ 进行中
**Created**: 2026-12-30
**Last Updated**: 2026-12-30

---

## Phase 1: Scala 3.9.0 LTS 升级与回归 (⏳ 进行中)
- **状态**: ⏳ 进行中
- **产出**: `build.sbt`、编译兼容修复、`src/test/scala/scala39_namedtuple/phase_1_upgrade.scala`
- **验收标准**: 项目在 Scala 3.9.0 LTS 下编译通过，现有测试和升级验证测试全部通过

| Task | 描述 | 状态 |
|------|------|------|
| 1    | 升级构建配置到 Scala 3.9.0 LTS | ✅   |
| 2    | 适配 Scala 3.9 编译器/宏兼容问题 | ✅   |
| 3    | 全量回归测试与升级验证用例 | ⏸️  |

## Phase 2: NamedTuple 支持 (⏸️ 待开始)
- **状态**: ⏸️ 待开始
- **产出**: `ResultSetMapper` NamedTuple 派生、`BeanBuilder` NamedTuple 支持、`src/test/scala/scala39_namedtuple/phase_2_namedtuple.scala`
- **验收标准**: NamedTuple 可被 `rows[T]`/`row[T]` 映射，且可与 case class 双向使用 `BeanBuilder.build`

| Task | 描述 | 状态 |
|------|------|------|
| 1    | ResultSetMapper 支持 NamedTuple | ⏸️  |
| 2    | BeanBuilder 支持 NamedTuple 源/目标 | ⏸️  |
| 3    | NamedTuple 集成/边界测试 | ⏸️  |
