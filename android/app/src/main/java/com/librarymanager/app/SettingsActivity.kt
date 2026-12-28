package com.librarymanager.app

import android.app.Activity
import android.content.Intent
import android.net.Uri
import android.os.Build
import android.os.Bundle
import android.os.Environment
import android.provider.Settings
import android.view.ViewGroup.LayoutParams.MATCH_PARENT
import android.view.ViewGroup.LayoutParams.WRAP_CONTENT
import android.widget.LinearLayout
import android.widget.ScrollView
import android.widget.TextView
import android.widget.Toast
import androidx.activity.result.contract.ActivityResultContracts
import androidx.appcompat.app.AlertDialog
import androidx.appcompat.app.AppCompatActivity
import com.google.android.material.appbar.MaterialToolbar
import com.google.android.material.button.MaterialButton
import com.google.android.material.card.MaterialCardView
import com.google.android.material.materialswitch.MaterialSwitch
import java.util.concurrent.Executors

class SettingsActivity : AppCompatActivity() {

    companion object {
        const val EXTRA_FIRST_RUN = "first_run"
    }

    private var firstRun = false
    private val bg = Executors.newSingleThreadExecutor()

    private lateinit var permStatus: TextView
    private lateinit var permButton: MaterialButton
    private lateinit var libraryPathText: TextView
    private lateinit var lanSwitch: MaterialSwitch
    private lateinit var serverStatusText: TextView

    private val serverListener: (ServerService.State) -> Unit = { state ->
        runOnUiThread { renderServerStatus(state) }
    }

    private val folderPickerLauncher =
        registerForActivityResult(ActivityResultContracts.StartActivityForResult()) { result ->
            if (result.resultCode == Activity.RESULT_OK) {
                val chosen = result.data?.getStringExtra(FolderPickerActivity.EXTRA_SELECTED_PATH)
                if (!chosen.isNullOrBlank()) {
                    AppPrefs.setLibraryDir(this, chosen)
                    libraryPathText.text = chosen
                    if (!firstRun) {
                        ServerService.restart(this)
                        Toast.makeText(this, "Library folder updated — restarting server", Toast.LENGTH_SHORT).show()
                    }
                }
            }
        }

    private val exportBackupLauncher =
        registerForActivityResult(ActivityResultContracts.CreateDocument("application/zip")) { uri ->
            if (uri != null) runBackupExport(uri)
        }

    private val importBackupLauncher =
        registerForActivityResult(ActivityResultContracts.OpenDocument()) { uri ->
            if (uri != null) confirmBackupImport(uri)
        }

    override fun onCreate(savedInstanceState: Bundle?) {
        super.onCreate(savedInstanceState)
        firstRun = intent.getBooleanExtra(EXTRA_FIRST_RUN, false)

        if (firstRun && !AppPrefs.isSetupDone(this)) {
            AppPrefs.setLibraryDir(this, AppPrefs.defaultSuggestedLibraryDir(this))
        }

        val outer = LinearLayout(this).apply {
            orientation = LinearLayout.VERTICAL
            layoutParams = LinearLayout.LayoutParams(MATCH_PARENT, MATCH_PARENT)
            fitsSystemWindows = true
        }

        val toolbar = MaterialToolbar(this).apply {
            title = if (firstRun) "Welcome to Library Manager" else getString(R.string.settings_title)
        }
        outer.addView(toolbar)
        if (!firstRun) {
            setSupportActionBar(toolbar)
            supportActionBar?.setDisplayHomeAsUpEnabled(true)
            toolbar.setNavigationOnClickListener { finish() }
        }

        val scroll = ScrollView(this).apply {
            layoutParams = LinearLayout.LayoutParams(MATCH_PARENT, 0, 1f)
        }
        val content = LinearLayout(this).apply {
            orientation = LinearLayout.VERTICAL
            val pad = dp(16)
            setPadding(pad, dp(8), pad, pad)
        }

        // 1. Storage permission card
        content.addView(buildCard("Storage access") { body ->
            permStatus = TextView(this).apply { textSize = 14f }
            permButton = MaterialButton(this, null, com.google.android.material.R.attr.materialButtonOutlinedStyle).apply {
                text = "Grant All files access"
                layoutParams = topMargin(8)
                setOnClickListener { requestAllFilesPermission() }
            }
            body.addView(permStatus)
            body.addView(permButton)
        })

        // 2. Library folder card
        content.addView(buildCard("Library folder") { body ->
            body.addView(TextView(this).apply {
                text = "Your EPUB files stay in place and are never modified or moved."
                textSize = 13f
            })
            libraryPathText = TextView(this).apply {
                text = AppPrefs.getLibraryDir(this@SettingsActivity)
                textSize = 13f
                typeface = android.graphics.Typeface.MONOSPACE
                layoutParams = topMargin(8)
            }
            body.addView(libraryPathText)

            val row = LinearLayout(this).apply {
                orientation = LinearLayout.HORIZONTAL
                layoutParams = topMargin(10)
            }
            val chooseBtn = MaterialButton(this).apply {
                text = "Choose folder"
                setOnClickListener {
                    val intent = Intent(this@SettingsActivity, FolderPickerActivity::class.java)
                        .putExtra(FolderPickerActivity.EXTRA_INITIAL_PATH, AppPrefs.getLibraryDir(this@SettingsActivity))
                    folderPickerLauncher.launch(intent)
                }
            }
            val appFolderBtn = MaterialButton(this, null, com.google.android.material.R.attr.materialButtonOutlinedStyle).apply {
                text = "Use app folder"
                layoutParams = LinearLayout.LayoutParams(WRAP_CONTENT, WRAP_CONTENT).apply {
                    marginStart = dp(8)
                }
                setOnClickListener {
                    val path = AppPrefs.appLibraryDir(this@SettingsActivity).absolutePath
                    AppPrefs.setLibraryDir(this@SettingsActivity, path)
                    libraryPathText.text = path
                    if (!firstRun) ServerService.restart(this@SettingsActivity)
                }
            }
            row.addView(chooseBtn)
            row.addView(appFolderBtn)
            body.addView(row)
        })

        // 3. Server & LAN access card
        content.addView(buildCard("Server & network") { body ->
            lanSwitch = MaterialSwitch(this).apply {
                text = "Allow LAN access (0.0.0.0:${AppPrefs.getPort(this@SettingsActivity)})"
                isChecked = AppPrefs.isLanEnabled(this@SettingsActivity)
                setOnCheckedChangeListener { _, checked ->
                    AppPrefs.setLanEnabled(this@SettingsActivity, checked)
                    if (!firstRun) ServerService.restart(this@SettingsActivity)
                }
            }
            serverStatusText = TextView(this).apply {
                textSize = 13f
                layoutParams = topMargin(6)
            }
            body.addView(lanSwitch)
            body.addView(serverStatusText)

            if (!firstRun) {
                val restartBtn = MaterialButton(this, null, com.google.android.material.R.attr.materialButtonOutlinedStyle).apply {
                    text = "Restart server"
                    layoutParams = topMargin(10)
                    setOnClickListener { ServerService.restart(this@SettingsActivity) }
                }
                body.addView(restartBtn)
            }
        })

        // 4. Data backup card
        if (!firstRun) {
            content.addView(buildCard("Data backup (database & covers)") { body ->
                body.addView(TextView(this).apply {
                    text = "Export or restore your catalogue metadata, reading progress, settings, and covers."
                    textSize = 13f
                })
                val row = LinearLayout(this).apply {
                    orientation = LinearLayout.HORIZONTAL
                    layoutParams = topMargin(10)
                }
                val exportBtn = MaterialButton(this, null, com.google.android.material.R.attr.materialButtonOutlinedStyle).apply {
                    text = "Export .zip"
                    setOnClickListener { exportBackupLauncher.launch("library-manager-backup.zip") }
                }
                val importBtn = MaterialButton(this, null, com.google.android.material.R.attr.materialButtonOutlinedStyle).apply {
                    text = "Import .zip"
                    layoutParams = LinearLayout.LayoutParams(WRAP_CONTENT, WRAP_CONTENT).apply {
                        marginStart = dp(8)
                    }
                    setOnClickListener { importBackupLauncher.launch(arrayOf("application/zip", "application/octet-stream")) }
                }
                row.addView(exportBtn)
                row.addView(importBtn)
                body.addView(row)
            })
        }

        if (firstRun) {
            val startBtn = MaterialButton(this).apply {
                text = "Start Library Manager"
                layoutParams = LinearLayout.LayoutParams(MATCH_PARENT, WRAP_CONTENT).apply {
                    topMargin = dp(16)
                }
                setOnClickListener {
                    AppPrefs.setSetupDone(this@SettingsActivity, true)
                    ServerService.start(this@SettingsActivity)
                    startActivity(
                        Intent(this@SettingsActivity, MainActivity::class.java)
                            .addFlags(Intent.FLAG_ACTIVITY_CLEAR_TOP or Intent.FLAG_ACTIVITY_NEW_TASK)
                    )
                    finish()
                }
            }
            content.addView(startBtn)
        }

        scroll.addView(content)
        outer.addView(scroll)
        setContentView(outer)
    }

    override fun onStart() {
        super.onStart()
        ServerService.addListener(serverListener)
    }

    override fun onStop() {
        ServerService.removeListener(serverListener)
        super.onStop()
    }

    override fun onResume() {
        super.onResume()
        refreshPermissionStatus()
    }

    private fun hasAllFilesAccess(): Boolean {
        return if (Build.VERSION.SDK_INT >= Build.VERSION_CODES.R) {
            Environment.isExternalStorageManager()
        } else {
            true
        }
    }

    private fun refreshPermissionStatus() {
        if (hasAllFilesAccess()) {
            permStatus.text = "All files access is granted. You can point Library Manager at any folder on internal storage or SD card."
            permButton.isEnabled = false
            permButton.text = "All files access granted"
        } else {
            permStatus.text = "Grant All files access to scan an existing Books folder on your device, or use the app-private folder instead."
            permButton.isEnabled = true
            permButton.text = "Grant All files access"
        }
    }

    private fun requestAllFilesPermission() {
        if (Build.VERSION.SDK_INT >= Build.VERSION_CODES.R) {
            val intent = Intent(Settings.ACTION_MANAGE_APP_ALL_FILES_ACCESS_PERMISSION).apply {
                data = Uri.parse("package:$packageName")
            }
            try {
                startActivity(intent)
            } catch (_: Throwable) {
                startActivity(Intent(Settings.ACTION_MANAGE_ALL_FILES_ACCESS_PERMISSION))
            }
        }
    }

    private fun renderServerStatus(state: ServerService.State) {
        serverStatusText.text = when (state) {
            is ServerService.State.Stopped -> "Status: Stopped"
            is ServerService.State.Starting -> "Status: Starting…"
            is ServerService.State.Running -> {
                if (state.lanEnabled) {
                    val ip = ServerService.localLanIp() ?: "device-ip"
                    "Status: Running — http://$ip:${state.port}"
                } else {
                    "Status: Running locally on http://127.0.0.1:${state.port}"
                }
            }
            is ServerService.State.Error -> "Status: Error — ${state.message}"
        }
    }

    private fun runBackupExport(uri: Uri) {
        Toast.makeText(this, "Exporting backup…", Toast.LENGTH_SHORT).show()
        bg.execute {
            val res = BackupManager.exportToUri(this, uri)
            runOnUiThread {
                res.fold(
                    onSuccess = { Toast.makeText(this, "Backup exported.", Toast.LENGTH_LONG).show() },
                    onFailure = { Toast.makeText(this, "Export failed: ${it.message}", Toast.LENGTH_LONG).show() }
                )
            }
        }
    }

    private fun confirmBackupImport(uri: Uri) {
        AlertDialog.Builder(this)
            .setTitle("Import backup?")
            .setMessage("This replaces the current database and cached covers, then restarts the server. Your EPUB files are untouched.")
            .setPositiveButton("Import") { _, _ ->
                Toast.makeText(this, "Importing backup…", Toast.LENGTH_SHORT).show()
                bg.execute {
                    val res = BackupManager.importFromUri(this, uri)
                    runOnUiThread {
                        res.fold(
                            onSuccess = { Toast.makeText(this, "Backup restored.", Toast.LENGTH_LONG).show() },
                            onFailure = { Toast.makeText(this, "Import failed: ${it.message}", Toast.LENGTH_LONG).show() }
                        )
                    }
                }
            }
            .setNegativeButton("Cancel", null)
            .show()
    }

    private fun buildCard(title: String, populate: (LinearLayout) -> Unit): MaterialCardView {
        val card = MaterialCardView(this).apply {
            layoutParams = LinearLayout.LayoutParams(MATCH_PARENT, WRAP_CONTENT).apply {
                bottomMargin = dp(12)
            }
            radius = dp(12).toFloat()
            strokeWidth = dp(1)
        }
        val body = LinearLayout(this).apply {
            orientation = LinearLayout.VERTICAL
            val pad = dp(16)
            setPadding(pad, pad, pad, pad)
        }
        body.addView(TextView(this).apply {
            text = title
            textSize = 16f
            setTypeface(null, android.graphics.Typeface.BOLD)
            layoutParams = LinearLayout.LayoutParams(MATCH_PARENT, WRAP_CONTENT).apply {
                bottomMargin = dp(6)
            }
        })
        populate(body)
        card.addView(body)
        return card
    }

    private fun topMargin(dpVal: Int) =
        LinearLayout.LayoutParams(WRAP_CONTENT, WRAP_CONTENT).apply { topMargin = dp(dpVal) }

    private fun dp(v: Int): Int = (v * resources.displayMetrics.density).toInt()
}
