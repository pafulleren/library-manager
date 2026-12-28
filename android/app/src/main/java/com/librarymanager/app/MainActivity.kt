package com.librarymanager.app

import android.Manifest
import android.annotation.SuppressLint
import android.app.Activity
import android.app.DownloadManager
import android.content.Intent
import android.content.pm.PackageManager
import android.net.Uri
import android.os.Build
import android.os.Bundle
import android.os.Environment
import android.view.Gravity
import android.view.KeyEvent
import android.view.View
import android.view.ViewGroup.LayoutParams.MATCH_PARENT
import android.view.ViewGroup.LayoutParams.WRAP_CONTENT
import android.webkit.CookieManager
import android.webkit.JavascriptInterface
import android.webkit.URLUtil
import android.webkit.ValueCallback
import android.webkit.WebChromeClient
import android.webkit.WebResourceRequest
import android.webkit.WebView
import android.webkit.WebViewClient
import android.widget.FrameLayout
import android.widget.LinearLayout
import android.widget.ProgressBar
import android.widget.TextView
import android.widget.Toast
import androidx.activity.OnBackPressedCallback
import androidx.activity.result.contract.ActivityResultContracts
import androidx.appcompat.app.AppCompatActivity
import androidx.core.content.ContextCompat
import com.google.android.material.button.MaterialButton

class MainActivity : AppCompatActivity() {

    private lateinit var webView: WebView
    private lateinit var loadingPanel: LinearLayout
    private lateinit var statusText: TextView
    private lateinit var settingsFallbackBtn: MaterialButton

    private var loadedPort: Int? = null
    private var filePathCallback: ValueCallback<Array<Uri>>? = null

    private val notifPermLauncher =
        registerForActivityResult(ActivityResultContracts.RequestPermission()) { _ -> }

    private val fileChooserLauncher =
        registerForActivityResult(ActivityResultContracts.StartActivityForResult()) { result ->
            val cb = filePathCallback
            filePathCallback = null
            if (cb == null) return@registerForActivityResult
            val uris = if (result.resultCode == Activity.RESULT_OK && result.data != null) {
                WebChromeClient.FileChooserParams.parseResult(result.resultCode, result.data)
            } else {
                null
            }
            cb.onReceiveValue(uris)
        }

    private val serverListener: (ServerService.State) -> Unit = { state ->
        runOnUiThread { onServerState(state) }
    }

    @SuppressLint("SetJavaScriptEnabled")
    override fun onCreate(savedInstanceState: Bundle?) {
        super.onCreate(savedInstanceState)

        if (!AppPrefs.isSetupDone(this)) {
            startActivity(
                Intent(this, SettingsActivity::class.java)
                    .putExtra(SettingsActivity.EXTRA_FIRST_RUN, true)
            )
            finish()
            return
        }

        if (Build.VERSION.SDK_INT >= Build.VERSION_CODES.TIRAMISU &&
            ContextCompat.checkSelfPermission(this, Manifest.permission.POST_NOTIFICATIONS) !=
            PackageManager.PERMISSION_GRANTED
        ) {
            notifPermLauncher.launch(Manifest.permission.POST_NOTIFICATIONS)
        }

        val container = FrameLayout(this).apply {
            layoutParams = FrameLayout.LayoutParams(MATCH_PARENT, MATCH_PARENT)
            fitsSystemWindows = true
        }

        webView = WebView(this).apply {
            layoutParams = FrameLayout.LayoutParams(MATCH_PARENT, MATCH_PARENT)
            visibility = View.GONE
            settings.javaScriptEnabled = true
            settings.domStorageEnabled = true
            settings.databaseEnabled = true
            settings.allowFileAccess = false
            settings.allowContentAccess = true
            CookieManager.getInstance().setAcceptCookie(true)
            CookieManager.getInstance().setAcceptThirdPartyCookies(this, false)

            addJavascriptInterface(AndroidBridge(), "AndroidBridge")

            webViewClient = object : WebViewClient() {
                override fun shouldOverrideUrlLoading(
                    view: WebView?,
                    request: WebResourceRequest?
                ): Boolean {
                    // Never intercept subframe loads (e.g. foliate-js blob: chapter iframes).
                    if (request == null || !request.isForMainFrame) return false
                    val uri = request.url ?: return false
                    if (uri.scheme == "blob" || uri.scheme == "data" || uri.scheme == "about") {
                        return false
                    }
                    return if (uri.host == "127.0.0.1" || uri.host == "localhost") {
                        false
                    } else {
                        try {
                            startActivity(Intent(Intent.ACTION_VIEW, uri))
                        } catch (_: Throwable) {
                        }
                        true
                    }
                }
            }

            webChromeClient = object : WebChromeClient() {
                override fun onShowFileChooser(
                    webView: WebView?,
                    callback: ValueCallback<Array<Uri>>?,
                    fileChooserParams: FileChooserParams?
                ): Boolean {
                    filePathCallback?.onReceiveValue(null)
                    filePathCallback = callback
                    val intent = fileChooserParams?.createIntent()
                        ?: Intent(Intent.ACTION_GET_CONTENT).apply {
                            addCategory(Intent.CATEGORY_OPENABLE)
                            type = "*/*"
                        }
                    return try {
                        fileChooserLauncher.launch(intent)
                        true
                    } catch (_: Throwable) {
                        filePathCallback = null
                        false
                    }
                }
            }

            setDownloadListener { url, userAgent, contentDisposition, mimeType, _ ->
                try {
                    val req = DownloadManager.Request(Uri.parse(url)).apply {
                        val cookies = CookieManager.getInstance().getCookie(url)
                        if (!cookies.isNullOrEmpty()) addRequestHeader("Cookie", cookies)
                        addRequestHeader("User-Agent", userAgent)
                        val filename = URLUtil.guessFileName(url, contentDisposition, mimeType)
                        setTitle(filename)
                        setNotificationVisibility(DownloadManager.Request.VISIBILITY_VISIBLE_NOTIFY_COMPLETED)
                        setDestinationInExternalPublicDir(Environment.DIRECTORY_DOWNLOADS, filename)
                    }
                    val dm = getSystemService(DownloadManager::class.java)
                    dm.enqueue(req)
                    Toast.makeText(this@MainActivity, "Download started", Toast.LENGTH_SHORT).show()
                } catch (t: Throwable) {
                    Toast.makeText(this@MainActivity, "Download failed: ${t.message}", Toast.LENGTH_LONG).show()
                }
            }
        }

        loadingPanel = LinearLayout(this).apply {
            orientation = LinearLayout.VERTICAL
            gravity = Gravity.CENTER
            val pad = (24 * resources.displayMetrics.density).toInt()
            setPadding(pad, pad, pad, pad)
            layoutParams = FrameLayout.LayoutParams(MATCH_PARENT, MATCH_PARENT)
        }
        loadingPanel.addView(ProgressBar(this).apply {
            layoutParams = LinearLayout.LayoutParams(WRAP_CONTENT, WRAP_CONTENT)
        })
        statusText = TextView(this).apply {
            text = "Starting Library Manager…"
            gravity = Gravity.CENTER
            layoutParams = LinearLayout.LayoutParams(WRAP_CONTENT, WRAP_CONTENT).apply {
                topMargin = (12 * resources.displayMetrics.density).toInt()
            }
        }
        settingsFallbackBtn = MaterialButton(this).apply {
            text = "Open Android Settings"
            visibility = View.GONE
            layoutParams = LinearLayout.LayoutParams(WRAP_CONTENT, WRAP_CONTENT).apply {
                topMargin = (16 * resources.displayMetrics.density).toInt()
            }
            setOnClickListener {
                startActivity(Intent(this@MainActivity, SettingsActivity::class.java))
            }
        }
        loadingPanel.addView(statusText)
        loadingPanel.addView(settingsFallbackBtn)

        container.addView(webView)
        container.addView(loadingPanel)
        setContentView(container)

        onBackPressedDispatcher.addCallback(this, object : OnBackPressedCallback(true) {
            override fun handleOnBackPressed() {
                if (webView.visibility == View.VISIBLE && webView.canGoBack()) {
                    webView.goBack()
                } else {
                    isEnabled = false
                    onBackPressedDispatcher.onBackPressed()
                }
            }
        })

        ServerService.start(this)
    }

    override fun onStart() {
        super.onStart()
        ServerService.addListener(serverListener)
    }

    override fun onStop() {
        ServerService.removeListener(serverListener)
        super.onStop()
    }

    override fun dispatchKeyEvent(event: KeyEvent): Boolean {
        val url = if (::webView.isInitialized) webView.url ?: "" else ""
        val inReader = Regex("/books/\\d+/read$").containsMatchIn(url)
        if (inReader && (event.keyCode == KeyEvent.KEYCODE_VOLUME_DOWN || event.keyCode == KeyEvent.KEYCODE_VOLUME_UP)) {
            if (event.action == KeyEvent.ACTION_DOWN) {
                val key = if (event.keyCode == KeyEvent.KEYCODE_VOLUME_DOWN) "ArrowRight" else "ArrowLeft"
                webView.evaluateJavascript(
                    "window.dispatchEvent(new KeyboardEvent('keydown', { key: '$key', bubbles: true }));",
                    null
                )
            }
            return true
        }
        return super.dispatchKeyEvent(event)
    }

    private fun onServerState(state: ServerService.State) {
        when (state) {
            is ServerService.State.Stopped -> {
                loadingPanel.visibility = View.VISIBLE
                webView.visibility = View.GONE
                statusText.text = "Starting Library Manager…"
                settingsFallbackBtn.visibility = View.GONE
                ServerService.start(this)
            }
            is ServerService.State.Starting -> {
                loadingPanel.visibility = View.VISIBLE
                webView.visibility = View.GONE
                statusText.text = "Starting Library Manager…"
                settingsFallbackBtn.visibility = View.GONE
            }
            is ServerService.State.Running -> {
                loadingPanel.visibility = View.GONE
                webView.visibility = View.VISIBLE
                if (loadedPort != state.port) {
                    loadedPort = state.port
                    webView.loadUrl("http://127.0.0.1:${state.port}/")
                }
            }
            is ServerService.State.Error -> {
                loadingPanel.visibility = View.VISIBLE
                webView.visibility = View.GONE
                statusText.text = state.message
                settingsFallbackBtn.visibility = View.VISIBLE
            }
        }
    }

    private inner class AndroidBridge {
        @JavascriptInterface
        fun openSettings() {
            runOnUiThread {
                startActivity(Intent(this@MainActivity, SettingsActivity::class.java))
            }
        }
    }
}
