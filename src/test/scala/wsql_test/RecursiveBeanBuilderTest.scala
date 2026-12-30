package wsql_test

import org.scalatest.funsuite.AnyFunSuite
import wsql.BeanBuilder

class RecursiveBeanBuilderTest extends AnyFunSuite:

  test("self-recursive case class with Option and deep nesting") {
    case class NodeA(value: Int, next: Option[NodeA])
    case class NodeB(value: Int, next: Option[NodeB])

    val source = NodeA(1, Some(NodeA(2, Some(NodeA(3, Some(NodeA(4, None)))))))
    val expected = NodeB(1, Some(NodeB(2, Some(NodeB(3, Some(NodeB(4, None)))))))
    assert(BeanBuilder.build[NodeB](source) == expected)
  }

  test("recursive case class through NamedTuple fields") {
    case class A(value: Int, a: Option[(a: A)])
    case class B(value: Int, a: Option[(a: B)])

    val source = A(1, Some((a = A(2, Some((a = A(3, None)))))))
    val expected = B(1, Some((a = B(2, Some((a = B(3, None)))))))
    assert(BeanBuilder.build[B](source) == expected)
  }

  test("mutually recursive case classes") {
    case class ArticleA(name: String, author: Option[AuthorA])
    case class AuthorA(name: String, articles: Option[ArticleA])
    case class ArticleB(name: String, author: Option[AuthorB])
    case class AuthorB(name: String, articles: Option[ArticleB])

    val source = ArticleA("post", Some(AuthorA("alice", Some(ArticleA("reply", None)))))
    val expected = ArticleB("post", Some(AuthorB("alice", Some(ArticleB("reply", None)))))
    assert(BeanBuilder.build[ArticleB](source) == expected)
  }

  test("recursive collection fields") {
    case class TreeA(name: String, children: List[TreeA])
    case class TreeB(name: String, children: List[TreeB])

    val source = TreeA("root", List(TreeA("a", Nil), TreeA("b", List(TreeA("c", Nil)))))
    val expected = TreeB("root", List(TreeB("a", Nil), TreeB("b", List(TreeB("c", Nil)))))
    assert(BeanBuilder.build[TreeB](source) == expected)
  }

  test("recursive NamedTuple to case class conversion") {
    case class EntryA(id: Int, next: Option[(entry: EntryA)])
    case class EntryB(id: Int, next: Option[(entry: EntryB)])

    val source = EntryA(1, Some((entry = EntryA(2, None))))
    val expected = EntryB(1, Some((entry = EntryB(2, None))))
    assert(BeanBuilder.build[EntryB](source) == expected)
  }
