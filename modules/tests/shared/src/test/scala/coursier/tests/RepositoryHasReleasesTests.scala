package coursier.tests

import coursier.Repositories
import coursier.core.{ArtifactSource, Repository}
import coursier.maven.{MavenRepository, SbtMavenRepository}
import coursier.params.{MavenMirror, MavenSettingsMirror, TreeMirror}
import coursier.tests.TestUtil._
import coursier.tests.compatibility._
import coursier.util.StringInterpolators._
import coursier.version.VersionConstraint
import utest._

import scala.concurrent.Future

object RepositoryHasReleasesTests extends TestSuite {

  private val module = mod"acme:lib"

  private def repository(hasReleases: Option[Boolean], versions: String*): TestRepository =
    TestRepository(
      versions
        .map { v =>
          val proj = Project(module, v)
          ((proj.module, VersionConstraint.fromVersion(proj.version0)), proj)
        }
        .toMap,
      hasReleases
    )

  private val releases       = repository(Some(true), "1.0", "1.1")
  private val snapshots      = repository(Some(false), "1.0", "1.1", "1.2-SNAPSHOT")
  private val releasesToo    = repository(None, "1.0", "1.1")
  private val snapshotsToo   = repository(None, "1.2-SNAPSHOT", "1.3-SNAPSHOT")
  private val timestamped    = "1.2-20260101.120000-1"
  private val timestampedToo = repository(None, timestamped)

  private def fetch(
    repositories: Seq[Repository],
    version: String
  ): Future[Either[Seq[String], (ArtifactSource, Project)]] =
    Platform.fetch(repositories)(Seq((module, VersionConstraint(version))))
      .map(_.head._2)
      .future()

  private def fetchedFrom(repositories: Seq[Repository], version: String): Future[Repository] =
    fetch(repositories, version).map {
      case Left(errors) => sys.error(s"Error fetching $version: $errors")
      case Right((repo, _)) =>
        repo match {
          case r: Repository => r
          case other         => sys.error(s"Unexpected artifact source: $other")
        }
    }

  private def errors(repositories: Seq[Repository], version: String): Future[Seq[String]] =
    fetch(repositories, version).map {
      case Left(errors) => errors
      case Right(res)   => sys.error(s"Expected an error fetching $version, got $res")
    }

  val tests = Tests {

    test("releaseVersionNotLookedForInSnapshotRepository") {
      fetchedFrom(Seq(snapshots, releases), "1.0").map { repo =>
        assert(repo == releases)
      }
    }

    test("snapshotVersionNotLookedForInReleaseRepository") {
      fetchedFrom(Seq(releases, snapshotsToo), "1.2-SNAPSHOT").map { repo =>
        assert(repo == snapshotsToo)
      }
    }

    test("timestampedSnapshotVersionNotLookedForInReleaseRepository") {
      errors(Seq(releases), timestamped).map { errors0 =>
        assert(errors0.length == 1)
        assert(errors0.head.contains("only has releases"))
      }
    }

    test("timestampedSnapshotVersionLookedForInSnapshotRepository") {
      fetchedFrom(Seq(releases, timestampedToo), timestamped).map { repo =>
        assert(repo == timestampedToo)
      }
    }

    test("repositoryWithBothKindsOfVersions") {
      for {
        releaseRepo  <- fetchedFrom(Seq(releasesToo, releases), "1.0")
        snapshotRepo <- fetchedFrom(Seq(snapshotsToo, snapshots), "1.2-SNAPSHOT")
      } yield {
        assert(releaseRepo == releasesToo)
        assert(snapshotRepo == snapshotsToo)
      }
    }

    test("errorPerRepository") {
      errors(Seq(snapshots, releasesToo, releases), "2.0").map { errors0 =>
        assert(errors0.length == 3)
        assert(errors0.head.contains("only has snapshots"))
        assert(errors0.drop(1).forall(_ == "Not found"))
      }
    }

    test("latestReleaseNotLookedForInSnapshotRepository") {
      for {
        latestRelease <- fetchedFrom(Seq(snapshots, releases), "latest.release")
        latestStable  <- fetchedFrom(Seq(snapshots, releases), "latest.stable")
      } yield {
        assert(latestRelease == releases)
        assert(latestStable == releases)
      }
    }

    test("predefinedRepositories") {
      assert(Repositories.central.hasReleases == Some(true))
      assert(Repositories.centralGcs.hasReleases == Some(true))
      assert(Repositories.google.hasReleases == Some(true))
      assert(Repositories.centralMavenSnapshots.hasReleases == Some(false))
      assert(Repositories.sonatype("releases").hasReleases == Some(true))
      assert(Repositories.sonatype("snapshots").hasReleases == Some(false))
      assert(Repositories.sonatype("public").hasReleases == None)
      assert(Repositories.sbtPlugin("releases").hasReleases == Some(true))
      assert(Repositories.jitpack.hasReleases == None)
      assert(Repositories.clojars.hasReleases == None)
      assert(MavenRepository("https://repo.example.com/maven").hasReleases == None)
    }

    test("sbtMavenRepositoryFromMavenRepository") {
      assert(SbtMavenRepository(Repositories.central).hasReleases == Some(true))
      assert(SbtMavenRepository(Repositories.centralMavenSnapshots).hasReleases == Some(false))
    }

    test("mirrors") {
      val mirrorUrl = "https://nexus.example.com/repository/maven-public"
      test("mavenMirrorResets") {
        val mirrored = MavenMirror(Seq("*"), mirrorUrl).matches(Repositories.central)
        assert(mirrored.map(_.hasReleases) == Some(None))
      }
      test("mavenSettingsMirrorResets") {
        val mirrored = MavenSettingsMirror("*", mirrorUrl).matches(Repositories.central)
        assert(mirrored.map(_.hasReleases) == Some(None))
      }
      test("treeMirrorKeeps") {
        val mirrored =
          TreeMirror(Seq(Repositories.central.root), mirrorUrl).matches(Repositories.central)
        assert(mirrored.map(_.hasReleases) == Some(Some(true)))
      }
    }
  }
}
