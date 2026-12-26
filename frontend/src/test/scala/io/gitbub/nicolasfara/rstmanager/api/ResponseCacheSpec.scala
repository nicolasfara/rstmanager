package io.gitbub.nicolasfara.rstmanager.api

import scala.collection.mutable
import scala.concurrent.{ ExecutionContext, Future, Promise }

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers

/** Unit tests for the GET response cache of the API client: sharing, expiry, and invalidation by the mutations. */
final class ResponseCacheSpec extends AnyFunSuite with Matchers:

  // Runs the completion callbacks at once, so a test sees the cache updated as soon as it answers a request.
  private given ExecutionContext = new ExecutionContext:
    def execute(runnable: Runnable): Unit = runnable.run()
    def reportFailure(cause: Throwable): Unit = ()

  /** A fake server: every fetch is a pending request the test answers by index. */
  private final class Server:
    val requests: mutable.ListBuffer[Promise[String]] = mutable.ListBuffer.empty
    def calls: Int = requests.size
    def fetch(): Future[String] =
      val request = Promise[String]()
      requests += request
      request.future
    def answer(index: Int, value: String): Unit =
      val _ = requests(index).success(value)

  private final class Fixture:
    var clock = 0.0
    val server = Server()
    // "fail" stands for an error response, which is never cached.
    val cache: ResponseCache[String] = ResponseCache[String](500.0, () => clock, _ != "fail")
    def get(key: String): Future[String] = cache.get(key)(() => server.fetch())

  private def valueOf(response: Future[String]): Option[String] = response.value.flatMap(_.toOption)

  test("identical requests in flight share one fetch"):
    val f = Fixture()
    val first = f.get("a")
    val second = f.get("a")
    f.server.calls shouldBe 1
    f.server.answer(0, "x")
    valueOf(first) shouldBe Some("x")
    valueOf(second) shouldBe Some("x")

  test("a successful response is served from the cache until it expires, then fetched again"):
    val f = Fixture()
    val _ = f.get("a")
    f.server.answer(0, "x")
    f.clock = 499
    valueOf(f.get("a")) shouldBe Some("x")
    f.server.calls shouldBe 1
    f.clock = 500
    val _ = f.get("a")
    f.server.calls shouldBe 2

  test("a response that is not cacheable is fetched again"):
    val f = Fixture()
    val _ = f.get("a")
    f.server.answer(0, "fail")
    val _ = f.get("a")
    f.server.calls shouldBe 2

  test("an invalidation drops the cached responses"):
    val f = Fixture()
    val _ = f.get("a")
    f.server.answer(0, "x")
    f.cache.invalidate()
    val _ = f.get("a")
    f.server.calls shouldBe 2

  test("after an invalidation, a request in flight is neither joined nor cached"):
    val f = Fixture()
    val before = f.get("a")
    f.cache.invalidate()
    val after = f.get("a")
    f.server.calls shouldBe 2
    // The older request answers with the data from before the mutation: it neither replaces the newer request in flight nor gets cached.
    f.server.answer(0, "old")
    valueOf(before) shouldBe Some("old")
    val joined = f.get("a")
    f.server.calls shouldBe 2
    f.server.answer(1, "new")
    valueOf(after) shouldBe Some("new")
    valueOf(joined) shouldBe Some("new")
    valueOf(f.get("a")) shouldBe Some("new")
    f.server.calls shouldBe 2

  test("a request answering after a mutation completed meanwhile is not cached"):
    val f = Fixture()
    val _ = f.get("a")
    f.cache.invalidate()
    f.server.answer(0, "old")
    f.cache.cachedKeys shouldBe Set.empty[String]
    val _ = f.get("a")
    f.server.calls shouldBe 2

  test("the expired responses are dropped when a new one is cached"):
    val f = Fixture()
    val _ = f.get("a")
    f.server.answer(0, "x")
    f.clock = 600
    val _ = f.get("b")
    f.server.answer(1, "y")
    f.cache.cachedKeys shouldBe Set("b")

  test("clear forgets the requests in flight too"):
    val f = Fixture()
    val _ = f.get("a")
    f.cache.clear()
    val _ = f.get("a")
    f.server.calls shouldBe 2
end ResponseCacheSpec
