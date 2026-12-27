package coursier.tests

import java.net.{InetAddress, ServerSocket}
import java.nio.charset.StandardCharsets

import coursier.cache.{CacheDefaults, CacheUrl, FileCache}
import coursier.util.{InMemoryRepository, Task}
import utest._

object InMemoryRepositoryTests extends TestSuite {

  /** Rejects HEAD requests, redirects `/redirect/…` to `/…` and `/loop` to itself, and only has
    * `/found`. `/head-loop` is redirected to itself for HEAD requests too.
    */
  private def withServer[T](f: String => T): T = {
    val server = new ServerSocket(0, 50, InetAddress.getByName("127.0.0.1"))
    val thread = new Thread("in-memory-repository-tests") {
      setDaemon(true)
      override def run(): Unit =
        try
          while (true) {
            val socket = server.accept()
            try {
              val in = socket.getInputStream
              val b  = new StringBuilder
              var c  = 0
              while (!b.endsWith("\r\n\r\n") && { c = in.read(); c >= 0 })
                b.append(c.toChar)
              val response = b.result().split(" ").take(2) match {
                case Array("GET", "/found") => "200 OK"
                case Array("GET", "/loop")  => "302 Found\r\nLocation: /loop"
                case Array(_, "/head-loop") => "302 Found\r\nLocation: /head-loop"
                case Array("GET", path) if path.startsWith("/redirect/") =>
                  s"302 Found\r\nLocation: ${path.stripPrefix("/redirect")}"
                case Array("GET", _) => "404 Not Found"
                case _               => "405 Method Not Allowed"
              }
              val fullResponse =
                s"HTTP/1.1 $response\r\nContent-Length: 0\r\nConnection: close\r\n\r\n"
              socket.getOutputStream.write(fullResponse.getBytes(StandardCharsets.US_ASCII))
              socket.getOutputStream.flush()
            }
            finally socket.close()
          }
        catch {
          case _: java.net.SocketException => // server closed
        }
    }
    thread.start()
    try f(s"http://127.0.0.1:${server.getLocalPort}")
    finally server.close()
  }

  val tests = Tests {
    test("fall back to GET if HEAD is rejected") {
      withServer { base =>
        def exists(path: String): Boolean =
          InMemoryRepository.exists(CacheUrl.url(base + path), false, None)
        assert(exists("/found"))
        assert(!exists("/missing"))
        assert(exists("/redirect/found"))
        assert(!exists("/redirect/missing"))
      }
    }
    test("too many redirections") {
      withServer { base =>
        val cache = FileCache[Task](CacheDefaults.location).copy(maxRedirections = Some(2))
          .asInstanceOf[FileCache[Nothing]]
        for (path <- Seq("/loop", "/head-loop")) {
          val url = CacheUrl.url(base + path)
          assert(!InMemoryRepository.exists(url, false, None))
          assert(!InMemoryRepository.exists(url, false, Some(cache)))
        }
      }
    }
  }
}
