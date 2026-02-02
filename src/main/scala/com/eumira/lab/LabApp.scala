/**
 * LabApp.scala
 * @author
 *   Gerardo Jaramillo
 */

package com.eumira.lab

import cats.effect.Async
import cats.effect.IO
import cats.effect.IOApp
import com.comcast.ip4s._
import org.http4s.HttpApp
import org.http4s.HttpRoutes
import org.http4s.StaticFile
import org.http4s.Uri
import org.http4s.dsl.Http4sDsl
import org.http4s.ember.server.EmberServerBuilder
import org.http4s.headers.`Cache-Control`

object LabApp extends IOApp.Simple {

  private def isAsset(path: Uri.Path): Boolean =
    path.segments.lastOption.exists { seg =>
      seg.encoded.contains(".")
    }

  private def isSafe(path: Uri.Path): Boolean =
    !path.toString.contains("..")

  private val cacheHeader =
    `Cache-Control`.parse("public, max-age=31536000, inmutable").toOption.get

  def staticResource[F[_]: Async](): HttpApp[F] = {
    val dsl = new Http4sDsl[F]() {}
    import dsl._
    HttpRoutes
      .of[F] {
        case req @ GET -> path if (isSafe(path) && isAsset(path)) =>
          StaticFile
            .fromResource(path.toString.stripPrefix("/"), Some(req))
            .map(_.putHeaders(cacheHeader))
            .getOrElseF(NotFound())
        case req @ GET -> Root => {
          StaticFile
            .fromResource("index.html", Some(req))
            .getOrElseF(NotFound())
        }
        case req @ GET -> Root / path =>
          StaticFile
            .fromResource("/" + path, Some(req))
            .getOrElseF(NotFound())
      }
      .orNotFound
  }

  def run: IO[Unit] = {
    val host = host"0.0.0.0"
    val port = port"8080"
    EmberServerBuilder
      .default[IO]
      .withHost(host)
      .withPort(port)
      .withHttpApp(staticResource[IO]())
      .build
      .useForever
  }

}
