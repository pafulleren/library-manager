package com.librarymanager.app

import android.content.Context
import android.os.Environment
import java.io.File

object AppPrefs {
    private const val PREFS_NAME = "library_manager_prefs"
    private const val KEY_LIBRARY_DIR = "library_dir"
    private const val KEY_LAN_ENABLED = "lan_enabled"
    private const val KEY_PORT = "port"
    private const val KEY_SETUP_DONE = "setup_done"

    const val DEFAULT_PORT = 8080

    private fun prefs(context: Context) =
        context.getSharedPreferences(PREFS_NAME, Context.MODE_PRIVATE)

    fun dataDir(context: Context): File = File(context.filesDir, "data").apply { mkdirs() }

    fun appLibraryDir(context: Context): File {
        val base = context.getExternalFilesDir(null) ?: context.filesDir
        return File(base, "library").apply { mkdirs() }
    }

    fun defaultSuggestedLibraryDir(context: Context): String {
        val books = File(Environment.getExternalStorageDirectory(), "Books")
        return if (books.exists() && books.isDirectory) {
            books.absolutePath
        } else {
            appLibraryDir(context).absolutePath
        }
    }

    fun getLibraryDir(context: Context): String {
        val stored = prefs(context).getString(KEY_LIBRARY_DIR, null)
        return if (!stored.isNullOrBlank()) stored else appLibraryDir(context).absolutePath
    }

    fun setLibraryDir(context: Context, path: String) {
        prefs(context).edit().putString(KEY_LIBRARY_DIR, path.trim()).apply()
    }

    fun isLanEnabled(context: Context): Boolean =
        prefs(context).getBoolean(KEY_LAN_ENABLED, false)

    fun setLanEnabled(context: Context, enabled: Boolean) {
        prefs(context).edit().putBoolean(KEY_LAN_ENABLED, enabled).apply()
    }

    fun getPort(context: Context): Int =
        prefs(context).getInt(KEY_PORT, DEFAULT_PORT).coerceIn(1024, 65535)

    fun setPort(context: Context, port: Int) {
        prefs(context).edit().putInt(KEY_PORT, port.coerceIn(1024, 65535)).apply()
    }

    fun isSetupDone(context: Context): Boolean =
        prefs(context).getBoolean(KEY_SETUP_DONE, false)

    fun setSetupDone(context: Context, done: Boolean) {
        prefs(context).edit().putBoolean(KEY_SETUP_DONE, done).apply()
    }
}
