package com.librarymanager.app

import android.app.Activity
import android.content.Intent
import android.os.Bundle
import android.os.Environment
import android.view.ViewGroup.LayoutParams.MATCH_PARENT
import android.view.ViewGroup.LayoutParams.WRAP_CONTENT
import android.widget.ArrayAdapter
import android.widget.HorizontalScrollView
import android.widget.LinearLayout
import android.widget.ListView
import android.widget.TextView
import android.widget.Toast
import androidx.appcompat.app.AppCompatActivity
import com.google.android.material.appbar.MaterialToolbar
import com.google.android.material.button.MaterialButton
import java.io.File

/**
 * Simple POSIX directory browser that always yields a real filesystem path for
 * the bundled server binary (no SAF content:// URI quirks).
 */
class FolderPickerActivity : AppCompatActivity() {

    companion object {
        const val EXTRA_INITIAL_PATH = "initial_path"
        const val EXTRA_SELECTED_PATH = "selected_path"
    }

    private lateinit var currentDir: File
    private lateinit var pathView: TextView
    private lateinit var listView: ListView
    private lateinit var upButton: MaterialButton
    private var subdirs: List<File> = emptyList()

    override fun onCreate(savedInstanceState: Bundle?) {
        super.onCreate(savedInstanceState)

        val initial = intent.getStringExtra(EXTRA_INITIAL_PATH)
        currentDir = initial?.let { File(it) }?.takeIf { it.isDirectory }
            ?: Environment.getExternalStorageDirectory()

        val root = LinearLayout(this).apply {
            orientation = LinearLayout.VERTICAL
            layoutParams = LinearLayout.LayoutParams(MATCH_PARENT, MATCH_PARENT)
            fitsSystemWindows = true
        }

        val toolbar = MaterialToolbar(this).apply {
            title = getString(R.string.pick_folder_title)
        }
        root.addView(toolbar)
        setSupportActionBar(toolbar)
        supportActionBar?.setDisplayHomeAsUpEnabled(true)
        toolbar.setNavigationOnClickListener { finish() }

        // Quick storage root buttons (Internal, SD cards, App folder).
        val rootsScroll = HorizontalScrollView(this).apply {
            isHorizontalScrollBarEnabled = false
        }
        val rootsRow = LinearLayout(this).apply {
            orientation = LinearLayout.HORIZONTAL
            val pad = dp(12)
            setPadding(pad, dp(4), pad, dp(4))
        }
        for ((label, dir) in discoverStorageRoots()) {
            val btn = MaterialButton(this, null, com.google.android.material.R.attr.materialButtonOutlinedStyle).apply {
                text = label
                layoutParams = LinearLayout.LayoutParams(WRAP_CONTENT, WRAP_CONTENT).apply {
                    marginEnd = dp(8)
                }
                setOnClickListener { navigateTo(dir) }
            }
            rootsRow.addView(btn)
        }
        rootsScroll.addView(rootsRow)
        root.addView(rootsScroll)

        // Current path + Up button.
        val navRow = LinearLayout(this).apply {
            orientation = LinearLayout.HORIZONTAL
            val pad = dp(12)
            setPadding(pad, dp(4), pad, dp(8))
        }
        upButton = MaterialButton(this, null, com.google.android.material.R.attr.materialButtonOutlinedStyle).apply {
            text = "Up"
            setOnClickListener {
                currentDir.parentFile?.let { navigateTo(it) }
            }
        }
        pathView = TextView(this).apply {
            textSize = 13f
            layoutParams = LinearLayout.LayoutParams(0, WRAP_CONTENT, 1f).apply {
                marginStart = dp(8)
            }
        }
        navRow.addView(upButton)
        navRow.addView(pathView)
        root.addView(navRow)

        // Subdirectory list.
        listView = ListView(this).apply {
            layoutParams = LinearLayout.LayoutParams(MATCH_PARENT, 0, 1f)
            setOnItemClickListener { _, _, position, _ ->
                subdirs.getOrNull(position)?.let { navigateTo(it) }
            }
        }
        root.addView(listView)

        // Confirm bar.
        val footer = LinearLayout(this).apply {
            orientation = LinearLayout.HORIZONTAL
            val pad = dp(12)
            setPadding(pad, dp(8), pad, pad)
        }
        val cancelBtn = MaterialButton(this, null, com.google.android.material.R.attr.materialButtonOutlinedStyle).apply {
            text = "Cancel"
            setOnClickListener { finish() }
        }
        val selectBtn = MaterialButton(this).apply {
            text = "Use this folder"
            layoutParams = LinearLayout.LayoutParams(0, WRAP_CONTENT, 1f).apply {
                marginStart = dp(8)
            }
            setOnClickListener {
                if (!currentDir.canRead()) {
                    Toast.makeText(
                        this@FolderPickerActivity,
                        "Cannot read this folder — grant All files access first.",
                        Toast.LENGTH_LONG
                    ).show()
                } else {
                    setResult(
                        Activity.RESULT_OK,
                        Intent().putExtra(EXTRA_SELECTED_PATH, currentDir.absolutePath)
                    )
                    finish()
                }
            }
        }
        footer.addView(cancelBtn)
        footer.addView(selectBtn)
        root.addView(footer)

        setContentView(root)
        navigateTo(currentDir)
    }

    private fun navigateTo(dir: File) {
        currentDir = dir
        pathView.text = dir.absolutePath
        upButton.isEnabled = dir.parentFile != null
        val entries = dir.listFiles()
            ?.filter { it.isDirectory && !it.name.startsWith(".") }
            ?.sortedBy { it.name.lowercase() }
            ?: emptyList()
        subdirs = entries
        val labels = entries.map { it.name }
        listView.adapter = ArrayAdapter(this, android.R.layout.simple_list_item_1, labels)
    }

    private fun discoverStorageRoots(): List<Pair<String, File>> {
        val roots = mutableListOf<Pair<String, File>>()
        val internal = Environment.getExternalStorageDirectory()
        if (internal.exists()) {
            roots.add("Internal storage" to internal)
        }
        // Discover removable SD card mount points from /storage/<UUID>/Android/data/...
        getExternalFilesDirs(null).drop(1).filterNotNull().forEachIndexed { idx, appDir ->
            val path = appDir.absolutePath
            val marker = "/Android/data/"
            val cut = path.indexOf(marker)
            if (cut > 0) {
                val volRoot = File(path.substring(0, cut))
                if (volRoot.exists() && volRoot.absolutePath != internal.absolutePath) {
                    val name = if (idx == 0) "SD card" else "SD card ${idx + 1}"
                    roots.add(name to volRoot)
                }
            }
        }
        roots.add("App folder" to AppPrefs.appLibraryDir(this))
        return roots
    }

    private fun dp(v: Int): Int = (v * resources.displayMetrics.density).toInt()
}
