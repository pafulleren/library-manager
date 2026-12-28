package com.librarymanager.app

import android.app.Notification
import android.app.NotificationChannel
import android.app.NotificationManager
import android.app.PendingIntent
import android.app.Service
import android.content.Context
import android.content.Intent
import android.content.pm.ServiceInfo
import android.os.Build
import android.os.IBinder
import androidx.core.app.NotificationCompat
import java.io.File
import java.io.FileOutputStream
import java.net.HttpURLConnection
import java.net.Inet4Address
import java.net.NetworkInterface
import java.net.ServerSocket
import java.net.URL
import java.util.concurrent.CopyOnWriteArrayList
import java.util.concurrent.Executors
import java.util.concurrent.TimeUnit

class ServerService : Service() {

    sealed class State {
        data object Stopped : State()
        data object Starting : State()
        data class Running(val port: Int, val lanEnabled: Boolean) : State()
        data class Error(val message: String) : State()
    }

    companion object {
        private const val CHANNEL_ID = "library_manager_server"
        private const val NOTIF_ID = 1001
        private const val ACTION_START = "com.librarymanager.app.ACTION_START"
        private const val ACTION_RESTART = "com.librarymanager.app.ACTION_RESTART"
        private const val ACTION_STOP = "com.librarymanager.app.ACTION_STOP"

        @Volatile
        var currentState: State = State.Stopped
            private set

        @Volatile
        private var activeProcess: Process? = null

        private val lock = Any()
        private val executor = Executors.newSingleThreadExecutor()
        private val listeners = CopyOnWriteArrayList<(State) -> Unit>()

        fun addListener(listener: (State) -> Unit) {
            listeners.add(listener)
            listener(currentState)
        }

        fun removeListener(listener: (State) -> Unit) {
            listeners.remove(listener)
        }

        private fun updateState(state: State) {
            currentState = state
            for (l in listeners) {
                try {
                    l(state)
                } catch (_: Throwable) {
                }
            }
        }

        fun start(context: Context) {
            val intent = Intent(context, ServerService::class.java).setAction(ACTION_START)
            if (Build.VERSION.SDK_INT >= Build.VERSION_CODES.O) {
                context.startForegroundService(intent)
            } else {
                context.startService(intent)
            }
        }

        fun restart(context: Context) {
            val intent = Intent(context, ServerService::class.java).setAction(ACTION_RESTART)
            if (Build.VERSION.SDK_INT >= Build.VERSION_CODES.O) {
                context.startForegroundService(intent)
            } else {
                context.startService(intent)
            }
        }

        fun stop(context: Context) {
            context.stopService(Intent(context, ServerService::class.java))
        }

        /** Synchronously stops the running child process (used before backup export/import). */
        fun stopProcessBlocking() {
            synchronized(lock) {
                val p = activeProcess
                activeProcess = null
                if (p != null) {
                    p.destroy()
                    try {
                        if (!p.waitFor(3, TimeUnit.SECONDS)) {
                            p.destroyForcibly()
                            p.waitFor(2, TimeUnit.SECONDS)
                        }
                    } catch (_: InterruptedException) {
                        p.destroyForcibly()
                    }
                }
                updateState(State.Stopped)
            }
        }

        fun localLanIp(): String? {
            return try {
                val ifaces = NetworkInterface.getNetworkInterfaces() ?: return null
                for (iface in ifaces.toList()) {
                    if (!iface.isUp || iface.isLoopback) continue
                    for (addr in iface.inetAddresses.toList()) {
                        if (addr is Inet4Address && !addr.isLoopbackAddress && addr.isSiteLocalAddress) {
                            return addr.hostAddress
                        }
                    }
                }
                null
            } catch (_: Throwable) {
                null
            }
        }
    }

    override fun onBind(intent: Intent?): IBinder? = null

    override fun onCreate() {
        super.onCreate()
        ensureNotificationChannel()
    }

    override fun onStartCommand(intent: Intent?, flags: Int, startId: Int): Int {
        when (intent?.action) {
            ACTION_STOP -> {
                executor.execute {
                    stopProcessBlocking()
                    stopSelf()
                }
                return START_NOT_STICKY
            }
            ACTION_RESTART -> {
                promoteForeground("Restarting library server…")
                executor.execute {
                    stopProcessBlocking()
                    launchServer()
                }
                return START_STICKY
            }
            else -> {
                promoteForeground("Starting library server…")
                executor.execute {
                    val running = synchronized(lock) { activeProcess?.isAlive == true }
                    if (!running) {
                        launchServer()
                    } else {
                        val st = currentState
                        if (st is State.Running) {
                            updateNotification(st)
                        }
                    }
                }
                return START_STICKY
            }
        }
    }

    override fun onDestroy() {
        executor.execute { stopProcessBlocking() }
        super.onDestroy()
    }

    private fun launchServer() {
        updateState(State.Starting)
        try {
            val binary = File(applicationInfo.nativeLibraryDir, "liblibrarymanager.so")
            if (!binary.exists()) {
                val msg = "Bundled server binary not found at ${binary.absolutePath}"
                updateState(State.Error(msg))
                updateNotificationText(msg)
                return
            }

            val dataDir = AppPrefs.dataDir(this)
            val libraryDir = File(AppPrefs.getLibraryDir(this)).apply {
                if (!exists()) mkdirs()
            }
            val caFile = ensureCaBundle()
            val lan = AppPrefs.isLanEnabled(this)
            val host = if (lan) "0.0.0.0" else "127.0.0.1"
            val port = pickAvailablePort(AppPrefs.getPort(this))

            val cmd = listOf(
                binary.absolutePath,
                "--host", host,
                "--port", port.toString(),
                "--data-dir", dataDir.absolutePath,
                "--library-dir", libraryDir.absolutePath,
            )

            val pb = ProcessBuilder(cmd)
            pb.redirectErrorStream(true)
            if (caFile != null && caFile.exists()) {
                pb.environment()["SSL_CERT_FILE"] = caFile.absolutePath
            }
            pb.environment()["HOME"] = filesDir.absolutePath
            pb.environment()["TMPDIR"] = cacheDir.absolutePath

            val process = pb.start()
            val logTail = StringBuilder()
            Thread {
                try {
                    process.inputStream.bufferedReader().useLines { lines ->
                        lines.forEach { line ->
                            synchronized(logTail) {
                                if (logTail.length > 2000) logTail.delete(0, 1000)
                                logTail.append(line).append('\n')
                            }
                        }
                    }
                } catch (_: Throwable) {
                }
            }.apply {
                isDaemon = true
                start()
            }

            synchronized(lock) {
                activeProcess = process
            }

            if (waitForHealth(port, process)) {
                val runningState = State.Running(port = port, lanEnabled = lan)
                updateState(runningState)
                updateNotification(runningState)
            } else {
                val details = synchronized(logTail) { logTail.toString().trim() }
                val msg = if (details.isNotEmpty()) {
                    "Server failed to start:\n$details"
                } else {
                    "Server did not respond on port $port"
                }
                stopProcessBlocking()
                updateState(State.Error(msg))
                updateNotificationText("Server failed to start")
            }
        } catch (t: Throwable) {
            val msg = "Failed to start server: ${t.message ?: t.javaClass.simpleName}"
            updateState(State.Error(msg))
            updateNotificationText(msg)
        }
    }

    private fun ensureCaBundle(): File? {
        val out = File(filesDir, "ca-certificates.crt")
        if (out.exists() && out.length() > 0) return out
        return try {
            assets.open("ca-certificates.crt").use { input ->
                FileOutputStream(out).use { output ->
                    input.copyTo(output)
                }
            }
            out
        } catch (_: Throwable) {
            null
        }
    }

    private fun pickAvailablePort(preferred: Int): Int {
        return try {
            ServerSocket(preferred).use { preferred }
        } catch (_: Throwable) {
            ServerSocket(0).use { it.localPort }
        }
    }

    private fun waitForHealth(port: Int, process: Process): Boolean {
        val deadline = System.currentTimeMillis() + 15_000L
        val url = URL("http://127.0.0.1:$port/api/health")
        while (System.currentTimeMillis() < deadline) {
            if (!process.isAlive) return false
            try {
                val conn = (url.openConnection() as HttpURLConnection).apply {
                    connectTimeout = 500
                    readTimeout = 500
                    requestMethod = "GET"
                }
                try {
                    if (conn.responseCode == 200) return true
                } finally {
                    conn.disconnect()
                }
            } catch (_: Throwable) {
            }
            try {
                Thread.sleep(120)
            } catch (_: InterruptedException) {
                return false
            }
        }
        return false
    }

    private fun ensureNotificationChannel() {
        if (Build.VERSION.SDK_INT >= Build.VERSION_CODES.O) {
            val nm = getSystemService(NotificationManager::class.java)
            val ch = NotificationChannel(
                CHANNEL_ID,
                getString(R.string.notif_channel_name),
                NotificationManager.IMPORTANCE_LOW
            ).apply {
                description = getString(R.string.notif_channel_desc)
            }
            nm.createNotificationChannel(ch)
        }
    }

    private fun buildNotification(text: String): Notification {
        val openIntent = PendingIntent.getActivity(
            this,
            0,
            Intent(this, MainActivity::class.java),
            PendingIntent.FLAG_IMMUTABLE or PendingIntent.FLAG_UPDATE_CURRENT
        )
        val settingsIntent = PendingIntent.getActivity(
            this,
            1,
            Intent(this, SettingsActivity::class.java),
            PendingIntent.FLAG_IMMUTABLE or PendingIntent.FLAG_UPDATE_CURRENT
        )
        val stopIntent = PendingIntent.getService(
            this,
            2,
            Intent(this, ServerService::class.java).setAction(ACTION_STOP),
            PendingIntent.FLAG_IMMUTABLE or PendingIntent.FLAG_UPDATE_CURRENT
        )
        return NotificationCompat.Builder(this, CHANNEL_ID)
            .setSmallIcon(R.drawable.ic_stat_book)
            .setContentTitle(getString(R.string.app_name))
            .setContentText(text)
            .setOngoing(true)
            .setContentIntent(openIntent)
            .addAction(0, "Settings", settingsIntent)
            .addAction(0, "Stop", stopIntent)
            .build()
    }

    private fun promoteForeground(text: String) {
        val notif = buildNotification(text)
        if (Build.VERSION.SDK_INT >= Build.VERSION_CODES.Q) {
            startForeground(NOTIF_ID, notif, ServiceInfo.FOREGROUND_SERVICE_TYPE_DATA_SYNC)
        } else {
            startForeground(NOTIF_ID, notif)
        }
    }

    private fun updateNotification(state: State.Running) {
        val text = if (state.lanEnabled) {
            val ip = localLanIp()
            if (ip != null) "LAN: http://$ip:${state.port}" else "Listening on port ${state.port}"
        } else {
            "Running locally on port ${state.port}"
        }
        updateNotificationText(text)
    }

    private fun updateNotificationText(text: String) {
        val nm = getSystemService(NotificationManager::class.java)
        nm.notify(NOTIF_ID, buildNotification(text))
    }
}
