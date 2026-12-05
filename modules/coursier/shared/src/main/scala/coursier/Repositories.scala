package coursier

import coursier.internal.SharedRepositories
import coursier.ivy.IvyRepository

object Repositories extends SharedRepositories {

  /** Value of `hasReleases` for a repository named `name` on a repository manager (Nexus…)
    *
    * Only the names of the repositories that are known to be releases-only or snapshots-only on the
    * repository managers below get a value.
    */
  private def hasReleasesFromName(name: String): Option[Boolean] =
    name match {
      case "releases"                      => Some(true)
      case "snapshots" | "maven-snapshots" => Some(false)
      case _                               => None
    }

  def central: MavenRepository =
    MavenRepository("https://repo1.maven.org/maven2").copy(hasReleases = Some(true))
  def centralMavenSnapshots: MavenRepository =
    centralRepository("maven-snapshots")
  def centralRepository(name: String): MavenRepository =
    MavenRepository(s"https://central.sonatype.com/repository/$name")
      .copy(hasReleases = hasReleasesFromName(name))
  def sonatype(name: String): MavenRepository =
    MavenRepository(s"https://oss.sonatype.org/content/repositories/$name")
      .copy(hasReleases = hasReleasesFromName(name))
  def sonatypeS01(name: String): MavenRepository =
    MavenRepository(s"https://s01.oss.sonatype.org/content/repositories/$name")
      .copy(hasReleases = hasReleasesFromName(name))
  def bintray(id: String): MavenRepository =
    MavenRepository(s"https://dl.bintray.com/$id")
  def bintray(owner: String, repo: String): MavenRepository =
    bintray(s"$owner/$repo")
  def bintrayIvy(id: String): IvyRepository =
    IvyRepository.fromPattern(
      s"https://dl.bintray.com/${id.stripSuffix("/")}/" +:
        coursier.ivy.Pattern.default
    )
  def typesafe(id: String): MavenRepository =
    MavenRepository(s"https://repo.typesafe.com/typesafe/$id")
      .copy(hasReleases = hasReleasesFromName(id))
  def typesafeIvy(id: String): IvyRepository =
    IvyRepository.fromPattern(
      s"https://repo.typesafe.com/typesafe/ivy-$id/" +:
        coursier.ivy.Pattern.default
    ).copy(hasReleases = hasReleasesFromName(id))
  def sbtPlugin(id: String): IvyRepository =
    IvyRepository.fromPattern(
      s"https://repo.scala-sbt.org/scalasbt/sbt-plugin-$id/" +:
        coursier.ivy.Pattern.default
    ).copy(hasReleases = hasReleasesFromName(id))
  def sbtMaven(id: String): MavenRepository =
    MavenRepository(s"https://repo.scala-sbt.org/scalasbt/maven-$id")
      .copy(hasReleases = hasReleasesFromName(id))
  def scalaIntegration: MavenRepository =
    MavenRepository("https://scala-ci.typesafe.com/artifactory/scala-integration")
  def jitpack: MavenRepository =
    MavenRepository("https://jitpack.io")
  def clojars: MavenRepository =
    MavenRepository("https://repo.clojars.org")
  def jcenter: MavenRepository =
    MavenRepository("https://jcenter.bintray.com").copy(hasReleases = Some(true))
  def google: MavenRepository =
    MavenRepository("https://maven.google.com").copy(hasReleases = Some(true))

  // https://storage-download.googleapis.com/maven-central/index.html
  def centralGcs: MavenRepository =
    MavenRepository("https://maven-central.storage-download.googleapis.com/maven2")
      .copy(hasReleases = Some(true))
  def centralGcsEu: MavenRepository =
    MavenRepository("https://maven-central-eu.storage-download.googleapis.com/maven2")
      .copy(hasReleases = Some(true))
  def centralGcsAsia: MavenRepository =
    MavenRepository("https://maven-central-asia.storage-download.googleapis.com/maven2")
      .copy(hasReleases = Some(true))

  def apache(id: String): MavenRepository =
    MavenRepository(s"https://repository.apache.org/content/repositories/$id")
      .copy(hasReleases = hasReleasesFromName(id))
}
