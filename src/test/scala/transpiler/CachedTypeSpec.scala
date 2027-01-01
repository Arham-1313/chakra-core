package transpiler

import java.io.{ByteArrayOutputStream, PrintStream}
import java.net.{InetAddress, InetSocketAddress, ServerSocket, SocketTimeoutException}
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.Files
import java.util.Base64
import java.util.concurrent.atomic.AtomicInteger
import java.util.concurrent.{CountDownLatch, TimeUnit}

import com.sun.net.httpserver.{HttpExchange, HttpServer}
import scala.concurrent.duration._

import org.scalatest.BeforeAndAfterEach
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import transpiler.format.CustomException
import transpiler.format.specs.{Footer, Header}
import transpiler.format.types.{FooterType, HeaderType}
import transpiler.format.utils.{JSONConfig, SpecUtils, StringLanguageOutputWriter => ioWriter}

class CachedTypeSpec extends AnyFlatSpec with Matchers with BeforeAndAfterEach {

  private var server: HttpServer = _
  private var slowLatch: CountDownLatch = _
  private val baseComponents =
    new String(Files.readAllBytes(java.nio.file.Paths.get("components.json")), UTF_8)

  private val headerRequests = new AtomicInteger(0)
  private val footerRequests = new AtomicInteger(0)
  private val errorRequests = new AtomicInteger(0)

  private def baseUrl: String = s"http://127.0.0.1:${server.getAddress.getPort}"

  private def sendResponse(exchange: HttpExchange, status: Int, body: String): Unit = {
    val bytes = body.getBytes(UTF_8)
    exchange.getResponseHeaders.set("Content-Type", "text/html; charset=UTF-8")
    exchange.sendResponseHeaders(status, bytes.length.toLong)
    val out = exchange.getResponseBody
    try out.write(bytes)
    finally out.close()
  }

  private def writeTempConfig(
      headerUrl: String = s"$baseUrl/header",
      footerUrl: String = s"$baseUrl/footer",
      memcachedHost: Option[String] = Some("")
  ): java.nio.file.Path = {
    var json = baseComponents
      .replace("\"<URL To the Default Header>\"", s"\"$headerUrl\"")
      .replace("\"<URL To the Default Footer>\"", s"\"$footerUrl\"")
    memcachedHost match {
      case Some(host) =>
        json = json.replaceAll(
          "\"memcached_host\"\\s*:\\s*\"[^\"]*\"",
          s""""memcached_host": "$host""""
        )
      case None =>
        json = json.replaceAll("\"memcached_host\"\\s*:\\s*\"[^\"]*\",?", "")
    }
    val path = Files.createTempFile("components-cached-spec", ".json")
    Files.write(path, json.getBytes(UTF_8))
    path
  }

  private def loadConfig(
      headerUrl: String = s"$baseUrl/header",
      footerUrl: String = s"$baseUrl/footer",
      memcachedHost: Option[String] = Some("")
  ): Unit = {
    val path = writeTempConfig(headerUrl, footerUrl, memcachedHost)
    try JSONConfig.createConfig(path.toString)
    finally Files.deleteIfExists(path)
  }

  private def unusedLocalPort(): String = {
    val socket = new ServerSocket(0, 1, InetAddress.getLoopbackAddress)
    try s"127.0.0.1:${socket.getLocalPort}"
    finally socket.close()
  }

  private def captureStreams[A](thunk: => A): (A, String, String) = {
    val origOut = System.out
    val origErr = System.err
    val outBuf = new ByteArrayOutputStream()
    val errBuf = new ByteArrayOutputStream()
    val outStream = new PrintStream(outBuf, true, "UTF-8")
    val errStream = new PrintStream(errBuf, true, "UTF-8")
    try {
      System.setOut(outStream)
      System.setErr(errStream)
      val result = Console.withOut(outStream) {
        Console.withErr(errStream) {
          thunk
        }
      }
      outStream.flush()
      errStream.flush()
      (result, outBuf.toString("UTF-8"), errBuf.toString("UTF-8"))
    } finally {
      System.setOut(origOut)
      System.setErr(origErr)
    }
  }

  override def beforeEach(): Unit = {
    ioWriter.clear()
    SpecUtils.reset()
    headerRequests.set(0)
    footerRequests.set(0)
    errorRequests.set(0)
    slowLatch = new CountDownLatch(1)

    server = HttpServer.create(new InetSocketAddress(InetAddress.getLoopbackAddress, 0), 0)
    server.createContext(
      "/header",
      exchange => {
        headerRequests.incrementAndGet()
        sendResponse(exchange, 200, "<header>Site Header</header>")
      }
    )
    server.createContext(
      "/footer",
      exchange => {
        footerRequests.incrementAndGet()
        sendResponse(exchange, 200, "<footer>{{CONTACT_EMAIL|default@example.org}}</footer>")
      }
    )
    server.createContext(
      "/error-500",
      exchange => {
        errorRequests.incrementAndGet()
        sendResponse(exchange, 500, "Internal failure")
      }
    )
    server.createContext(
      "/error-404",
      exchange => {
        errorRequests.incrementAndGet()
        sendResponse(exchange, 404, "Not found")
      }
    )
    server.createContext(
      "/slow",
      exchange => {
        slowLatch.await(5, TimeUnit.SECONDS)
        try sendResponse(exchange, 200, "<header>Too Late</header>")
        catch { case _: java.io.IOException => () }
      }
    )
    server.start()
  }

  override def afterEach(): Unit = {
    if (slowLatch != null) slowLatch.countDown()
    if (server != null) server.stop(0)
    ioWriter.clear()
    SpecUtils.reset()
    JSONConfig.createConfig("components.json")
  }

  private def renderHeaderAndFooter(): (String, String, String) = {
    val (_, stdout, stderr) = captureStreams {
      new HeaderType(Nil).write(new Header(s"$baseUrl/header"))
      new FooterType(Nil).write(new Footer(""))
    }
    (ioWriter.result, stdout, stderr)
  }

  private def runMainToStdout(
      xml: String,
      configPath: java.nio.file.Path,
      headerUrl: String
  ): (Int, String, String, String) = {
    val menu = Base64.getEncoder.encodeToString("[]".getBytes(UTF_8))
    val errCapture = new ByteArrayOutputStream()
    val (exitCode, stdout, stderr) = captureStreams {
      Main.run(
        Array(
          "-i",
          xml,
          "--stdin-input",
          "-c",
          configPath.toString,
          "-m",
          menu,
          "--write-stdout",
          "-h",
          headerUrl
        ),
        new PrintStream(errCapture, true, "UTF-8")
      )
    }
    (exitCode, stdout, stderr, errCapture.toString("UTF-8"))
  }

  "HeaderType and FooterType" should "fetch and render cleanly when memcached_host is blank" in {
    loadConfig(memcachedHost = Some(""))
    val (html, stdout, stderr) = renderHeaderAndFooter()
    html should include("<header>Site Header</header>")
    html should include("<footer>default@example.org</footer>")
    stdout shouldBe empty
    stderr shouldBe empty
  }

  it should "skip Memcached when memcached_host is omitted from an older components.json" in {
    loadConfig(memcachedHost = None)
    val (html, stdout, stderr) = renderHeaderAndFooter()
    html should include("<header>Site Header</header>")
    html should include("<footer>default@example.org</footer>")
    stdout shouldBe empty
    stderr shouldBe empty
  }

  "CachedType" should "throw CustomException on 500 and 404 without retrying" in {
    loadConfig(memcachedHost = Some(""))
    val err500 = the[CustomException] thrownBy new HeaderType(Nil).write(
      new Header(s"$baseUrl/error-500")
    )
    err500.getMessage should include("500")
    errorRequests.get() shouldBe 1

    errorRequests.set(0)
    val err404 = the[CustomException] thrownBy new HeaderType(Nil).write(
      new Header(s"$baseUrl/error-404")
    )
    err404.getMessage should include("404")
    errorRequests.get() shouldBe 1
  }

  it should "time out on a stalled server" in {
    loadConfig(memcachedHost = Some(""))
    val headerType = new HeaderType(Nil) {
      override protected def socketTimeoutMs: Int = 300
    }
    val started = System.nanoTime()
    a[SocketTimeoutException] should be thrownBy headerType.write(new Header(s"$baseUrl/slow"))
    (System.nanoTime() - started).nanos should be < 2.seconds
  }

  it should "keep stdout clean on --write-stdout when Memcached is unreachable" in {
    val deadHost = unusedLocalPort()
    val configPath = writeTempConfig(memcachedHost = Some(deadHost))
    val xml = "<HTML><Head title=\"Test\"></Head><Body><Header/><Footer/></Body></HTML>"
    try {
      val (exitCode, stdout, stderr, _) = runMainToStdout(xml, configPath, s"$baseUrl/header")
      exitCode shouldBe 0
      stdout.trim should startWith("<!DOCTYPE html>")
      stdout should include("<header>Site Header</header>")
      stdout should include("<footer>default@example.org</footer>")
      stdout should not include "Error Caching Content"
      stderr should include("Error Caching Content")
    } finally Files.deleteIfExists(configPath)
  }

  it should "propagate non-2xx errors and keep stdout clean when Memcached is unreachable" in {
    val deadHost = unusedLocalPort()
    val configPath = writeTempConfig(
      headerUrl = s"$baseUrl/error-500",
      footerUrl = s"$baseUrl/footer",
      memcachedHost = Some(deadHost)
    )
    val xml = "<HTML><Head title=\"Test\"></Head><Body><Header/></Body></HTML>"
    try {
      val (exitCode, stdout, _, errOut) = runMainToStdout(xml, configPath, s"$baseUrl/error-500")
      exitCode shouldBe 1
      stdout should not include "Error Caching Content"
      errOut should include("500")
      errorRequests.get() shouldBe 1
    } finally Files.deleteIfExists(configPath)
  }
}
