// Copyright (c) 2013-2020 Rob Norris and Contributors
// This software is licensed under the MIT License (MIT).
// For more information see LICENSE or https://opensource.org/licenses/MIT

package doobie.util

import doobie.util.io.IOActions
import zio.Task
import zio.ZIO
import zio.interop.catz.asyncInstance
import zio.test.ZIOSpecDefault
import zio.test.assertTrue

import java.io.ByteArrayInputStream
import java.io.ByteArrayOutputStream
import java.io.File
import java.io.IOException
import java.io.InputStream
import java.io.OutputStream
import java.nio.charset.StandardCharsets
import java.nio.file.Files
import java.util.concurrent.CountDownLatch
import java.util.concurrent.atomic.AtomicBoolean

object IOActionsSuite extends ZIOSpecDefault {

  private val io = new IOActions[Task](using asyncInstance[Any])

  override val spec = suite("IOActions")(
    test("copyStream copies all bytes") {
      val payload = "the quick brown fox jumps over the lazy dog".getBytes(StandardCharsets.UTF_8)
      val is = new ByteArrayInputStream(payload)
      val os = new ByteArrayOutputStream()

      io.copyStream(new Array[Byte](8))(is, os).map { _ =>
        assertTrue(os.toByteArray.sameElements(payload))
      }
    },
    test("copyStreamToFile and copyFileToStream round-trip bytes") {
      ZIO.scoped {
        for {
          file <- tempFile
          payload = "file copy test payload 1234567890".getBytes(StandardCharsets.UTF_8)
          _ <- io.copyStreamToFile(8, file, new ByteArrayInputStream(payload))
          os = new ByteArrayOutputStream()
          _ <- io.copyFileToStream(8, file, os)
          fileBytes <- ZIO.attemptBlocking(Files.readAllBytes(file.toPath))
        } yield {
          assertTrue(fileBytes.sameElements(payload)) &&
          assertTrue(os.toByteArray.sameElements(payload))
        }
      }
    },
    test("copyStream interrupts a blocked InputStream read on fiber interruption") {
      val readStarted = new CountDownLatch(1)
      val interrupted = new AtomicBoolean(false)
      val release = new CountDownLatch(1)
      val slowIs = new InputStream {
        override def read(): Int = read(new Array[Byte](1), 0, 1)
        override def read(b: Array[Byte], off: Int, len: Int): Int = {
          readStarted.countDown()
          try {
            release.await()
            -1
          } catch {
            case e: InterruptedException =>
              interrupted.set(true)
              throw new IOException("interrupted", e)
          }
        }
      }
      val os = new ByteArrayOutputStream()

      (for {
        fiber <- io.copyStream(new Array[Byte](16))(slowIs, os).fork
        _ <- ZIO.attemptBlocking(readStarted.await())
        exit <- fiber.interrupt
      } yield {
        assertTrue(exit.isInterrupted) &&
        assertTrue(interrupted.get())
      }).ensuring(ZIO.succeed(release.countDown()))
    },
    test("copyStream interrupts a blocked OutputStream write on fiber interruption") {
      val writeStarted = new CountDownLatch(1)
      val interrupted = new AtomicBoolean(false)
      val release = new CountDownLatch(1)
      val is = new ByteArrayInputStream("data".getBytes(StandardCharsets.UTF_8))
      val slowOs = new OutputStream {
        override def write(b: Int): Unit = write(Array(b.toByte), 0, 1)
        override def write(b: Array[Byte], off: Int, len: Int): Unit = {
          writeStarted.countDown()
          try {
            release.await()
          } catch {
            case e: InterruptedException =>
              interrupted.set(true)
              throw new IOException("interrupted", e)
          }
        }
      }

      (for {
        fiber <- io.copyStream(new Array[Byte](16))(is, slowOs).fork
        _ <- ZIO.attemptBlocking(writeStarted.await())
        exit <- fiber.interrupt
      } yield {
        assertTrue(exit.isInterrupted) &&
        assertTrue(interrupted.get())
      }).ensuring(ZIO.succeed(release.countDown()))
    },
  )

  private def tempFile: ZIO[zio.Scope, Throwable, File] = {
    ZIO.acquireRelease(
      ZIO.attemptBlocking(File.createTempFile("doobie-io", ".tmp")),
    )(file => ZIO.attemptBlocking(file.delete()).ignoreLogged)
  }

}
