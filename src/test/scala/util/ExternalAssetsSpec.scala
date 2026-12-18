package util

import java.io.{BufferedReader, InputStreamReader}
import java.net.ServerSocket
import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}

import org.specs2.mutable.Specification

class ExternalAssetsSpec extends Specification {

  /** Serves one HTTP response on a loopback port for the duration of `body`, passing it the base URL. */
  private def withServer(status: Int, content: String, delayMs: Long = 0)(
      body: String => org.specs2.execute.Result
  ) = {
    val server = new ServerSocket(0)
    val thread = new Thread(() => {
      try {
        val socket = server.accept()
        try {
          val in = new BufferedReader(new InputStreamReader(socket.getInputStream, StandardCharsets.UTF_8))
          var line = in.readLine()
          while (line != null && line.nonEmpty) {
            line = in.readLine()
          }
          if (delayMs > 0) Thread.sleep(delayMs)
          val bytes = content.getBytes(StandardCharsets.UTF_8)
          val out = socket.getOutputStream
          out.write(
            s"HTTP/1.1 $status X\r\nContent-Length: ${bytes.length}\r\nConnection: close\r\n\r\n"
              .getBytes(StandardCharsets.UTF_8)
          )
          out.write(bytes)
          out.flush()
        } finally {
          socket.close()
        }
      } catch {
        case _: Exception => ()
      }
    })
    thread.setDaemon(true)
    thread.start()
    try {
      body(s"http://127.0.0.1:${server.getLocalPort}")
    } finally {
      server.close()
    }
  }

  private def read(path: Path): String =
    new String(Files.readAllBytes(path), StandardCharsets.UTF_8)

  "ExternalAssets.fetch" should {

    "return a cached file without fetching" in {
      val dir = Files.createTempDirectory("external-assets-spec")
      Files.createDirectories(dir.resolve("sub"))
      Files.writeString(dir.resolve("sub/asset.json"), "cached")
      val result = ExternalAssets.fetch("sub/asset.json", "http://127.0.0.1:1/asset.json", dir)
      result.map(read) must beRight("cached")
    }

    "download and cache a missing file" in {
      val dir = Files.createTempDirectory("external-assets-spec")
      val source = Files.createTempFile("external-assets-source", ".json")
      Files.writeString(source, "downloaded")
      val result = ExternalAssets.fetch("sub/asset.json", source.toUri.toString, dir)
      (result.map(read) must beRight("downloaded")) and
        (read(dir.resolve("sub/asset.json")) must beEqualTo("downloaded"))
    }

    "return Left when the fetch fails" in {
      val dir = Files.createTempDirectory("external-assets-spec")
      withServer(404, "nope") { base =>
        (ExternalAssets.fetch("asset.json", s"$base/asset.json", dir) must beLeft) and
          (Files.exists(dir.resolve("asset.json")) must beFalse)
      }
    }

    "return Left instead of hanging when the server stalls" in {
      val dir = Files.createTempDirectory("external-assets-spec")
      withServer(200, "too late", delayMs = 2000) { base =>
        ExternalAssets.fetch("asset.json", s"$base/asset.json", dir, readTimeoutMs = 100) must beLeft
      }
    }
  }
}
