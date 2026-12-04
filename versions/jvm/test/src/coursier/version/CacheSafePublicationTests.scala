package coursier.version

import java.lang.reflect.Modifier
import java.util.concurrent.{CountDownLatch, Executors, TimeUnit}

import utest._

import scala.concurrent.{Await, ExecutionContext, Future}
import scala.concurrent.duration._

// JVM only: relies on Java reflection and threads.
//
// Version and VersionConstraint.Lazy lazily compute and cache their parsed form in
// private vars, which may be shared between threads (coursier resolves in parallel).
// These fields must be @volatile, so that the cached values are safely published
// under the Java Memory Model.
object CacheSafePublicationTests extends TestSuite {

  private def assertVolatile(clazz: Class[_], fieldName: String): Unit = {
    val field = clazz.getDeclaredField(fieldName)
    assert(Modifier.isVolatile(field.getModifiers))
  }

  val tests = Tests {
    test("cache fields are volatile") {
      assertVolatile(classOf[Version], "items0")
      assertVolatile(classOf[Version], "semanticItems0")
      assertVolatile(classOf[VersionConstraint.Lazy], "parsed0")
    }

    test("concurrent access") {
      val threads = 8
      val rounds  = 2000
      val pool    = Executors.newFixedThreadPool(threads)
      implicit val ec: ExecutionContext = ExecutionContext.fromExecutorService(pool)
      try {
        val reprs = (0 until rounds).map(i => s"1.$i.0-RC${i % 7}")
        val expectedItems = reprs.map(r => Version(r).items)
        val constraintStrs = (0 until rounds).map(i => s"[1.$i,2.$i)")
        val expectedIntervals =
          constraintStrs.map(s => VersionConstraint.Lazy(s).interval)
        val ref = Version("1.0")

        for (round <- 0 until rounds) {
          // fresh, shared instances, whose caches are populated concurrently
          val version    = Version(reprs(round))
          val constraint = VersionConstraint.Lazy(constraintStrs(round))
          val latch      = new CountDownLatch(1)
          val futures = (0 until threads).map { _ =>
            Future {
              latch.await()
              (
                version.items,
                version.compareSemantic(ref),
                constraint.interval
              )
            }
          }
          latch.countDown()
          val results = Await.result(Future.sequence(futures), 30.seconds)
          val expectedCmp = Version(reprs(round)).compareSemantic(ref)
          for ((items, cmp, interval) <- results) {
            assert(items == expectedItems(round))
            assert(cmp == expectedCmp)
            assert(interval == expectedIntervals(round))
          }
        }
      }
      finally {
        pool.shutdown()
        pool.awaitTermination(10L, TimeUnit.SECONDS)
      }
    }
  }
}
