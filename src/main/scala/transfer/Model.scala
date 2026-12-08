package transfer

import java.time.LocalDateTime

case class SourceFile(
                       relativePath: String,
                       absolutePath: String,
                       size: Long,
                       offset: Long,
                       checksum: String,
                       lastModified: Long = 0L
                     )

case class Media(
                  number: Int,
                  name: String,
                  path: String,
                  totalSpace: Long,
                  reservedSpace: Long,
                  limitSpace: Long
                ) {
  def availableSpace: Long = math.min(totalSpace - reservedSpace, limitSpace)
}

case class Part(
                 number: Int,
                 fileName: String,
                 mediaNumber: Int,
                 size: Long,
                 checksum: String
               )

case class Plan(
                 setName: String,
                 totalSize: Long,
                 parts: List[Part],
                 mediaList: List[Media]
               )

case class Manifest(
                     setId: String,
                     name: String,
                     createdAt: LocalDateTime,
                     mediaCount: Int,
                     mediaNames: List[String],
                     parts: List[Part],
                     sourceFiles: List[SourceFile],
                     emptyDirs: List[String],
                     completed: Boolean,
                     partsWritten: Int
                   ) {
  def isComplete: Boolean = completed && partsWritten >= parts.size
}

case class Session(
                    setId: Option[String],
                    setName: Option[String],
                    sources: List[SourceFile],
                    emptyDirs: List[String],
                    media: List[Media],
                    plan: Option[Plan],
                    lastManifest: Option[String]
                  )