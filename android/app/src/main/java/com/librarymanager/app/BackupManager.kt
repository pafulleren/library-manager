package com.librarymanager.app

import android.content.Context
import android.net.Uri
import java.io.File
import java.io.FileInputStream
import java.io.FileOutputStream
import java.util.zip.ZipEntry
import java.util.zip.ZipInputStream
import java.util.zip.ZipOutputStream

object BackupManager {

    private val SQLITE_HEADER = "SQLite format 3\u0000".toByteArray(Charsets.US_ASCII)

    /**
     * Stops the server so SQLite flushes its WAL cleanly, zips library.db and covers/
     * to the chosen destination URI, then restarts the server.
     */
    fun exportToUri(context: Context, destUri: Uri): Result<Unit> {
        return try {
            ServerService.stopProcessBlocking()
            val dataDir = AppPrefs.dataDir(context)
            val dbFile = File(dataDir, "library.db")
            if (!dbFile.exists()) {
                ServerService.start(context)
                return Result.failure(IllegalStateException("No database found yet to export."))
            }

            context.contentResolver.openOutputStream(destUri)?.use { rawOut ->
                ZipOutputStream(rawOut).use { zos ->
                    addFile(zos, dbFile, "library.db")
                    val coversDir = File(dataDir, "covers")
                    if (coversDir.isDirectory) {
                        coversDir.listFiles()?.sortedBy { it.name }?.forEach { f ->
                            if (f.isFile && !f.name.startsWith(".")) {
                                addFile(zos, f, "covers/${f.name}")
                            }
                        }
                    }
                }
            } ?: return Result.failure(IllegalStateException("Could not open destination file."))

            ServerService.start(context)
            Result.success(Unit)
        } catch (t: Throwable) {
            ServerService.start(context)
            Result.failure(t)
        }
    }

    /**
     * Validates a backup zip (must contain a valid SQLite library.db and no traversal paths),
     * stops the server, replaces library.db + covers/, and restarts the server.
     */
    fun importFromUri(context: Context, srcUri: Uri): Result<Unit> {
        val staging = File(context.cacheDir, "backup-import-${System.currentTimeMillis()}")
        return try {
            staging.mkdirs()
            var hasDb = false
            context.contentResolver.openInputStream(srcUri)?.use { rawIn ->
                ZipInputStream(rawIn).use { zis ->
                    var entry: ZipEntry? = zis.nextEntry
                    while (entry != null) {
                        val name = entry.name
                        if (!entry.isDirectory && (name == "library.db" || isSafeCoverPath(name))) {
                            val outFile = File(staging, name)
                            outFile.parentFile?.mkdirs()
                            FileOutputStream(outFile).use { fos ->
                                zis.copyTo(fos)
                            }
                            if (name == "library.db") hasDb = true
                        }
                        zis.closeEntry()
                        entry = zis.nextEntry
                    }
                }
            } ?: return Result.failure(IllegalStateException("Could not open selected backup file."))

            val stagedDb = File(staging, "library.db")
            if (!hasDb || !isValidSqlite(stagedDb)) {
                return Result.failure(IllegalArgumentException("Backup does not contain a valid library.db"))
            }

            ServerService.stopProcessBlocking()
            val dataDir = AppPrefs.dataDir(context)
            File(dataDir, "library.db").delete()
            File(dataDir, "library.db-wal").delete()
            File(dataDir, "library.db-shm").delete()
            stagedDb.copyTo(File(dataDir, "library.db"), overwrite = true)

            val stagedCovers = File(staging, "covers")
            val targetCovers = File(dataDir, "covers")
            targetCovers.deleteRecursively()
            targetCovers.mkdirs()
            if (stagedCovers.isDirectory) {
                stagedCovers.listFiles()?.forEach { f ->
                    if (f.isFile) f.copyTo(File(targetCovers, f.name), overwrite = true)
                }
            }

            ServerService.start(context)
            Result.success(Unit)
        } catch (t: Throwable) {
            ServerService.start(context)
            Result.failure(t)
        } finally {
            staging.deleteRecursively()
        }
    }

    private fun isSafeCoverPath(name: String): Boolean {
        if (!name.startsWith("covers/")) return false
        val rest = name.removePrefix("covers/")
        return rest.isNotEmpty() && !rest.contains('/') && !rest.contains('\\') && rest != "." && rest != ".."
    }

    private fun isValidSqlite(file: File): Boolean {
        if (!file.exists() || file.length() < SQLITE_HEADER.size) return false
        val header = ByteArray(SQLITE_HEADER.size)
        FileInputStream(file).use { it.read(header) }
        return header.contentEquals(SQLITE_HEADER)
    }

    private fun addFile(zos: ZipOutputStream, file: File, entryName: String) {
        zos.putNextEntry(ZipEntry(entryName))
        FileInputStream(file).use { it.copyTo(zos) }
        zos.closeEntry()
    }
}
