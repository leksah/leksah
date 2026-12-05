package org.leksah.remote

import android.annotation.SuppressLint
import android.app.Activity
import android.app.AlertDialog
import android.content.ClipboardManager
import android.content.Context
import android.content.Intent
import android.graphics.Bitmap
import android.net.Uri
import android.os.Bundle
import android.text.InputType
import android.view.MotionEvent
import android.view.ViewGroup
import android.webkit.CookieManager
import android.webkit.WebChromeClient
import android.webkit.WebResourceError
import android.webkit.WebResourceRequest
import android.webkit.WebResourceResponse
import android.webkit.WebView
import android.webkit.WebViewClient
import android.widget.EditText
import android.widget.LinearLayout
import android.widget.Toast

// Leksah for Android: a remote client for the leksah IDE running on your Mac
// (or Linux machine).
//
// leksah's UI is a web page served by leksah itself, so this app is a full
// screen WebView pointed at it.  Nothing of the IDE runs on the phone.
//
// Pairing: on the machine running leksah, `leksah-cmd remote enable` makes a
// token and prints a URL such as http://my-mac.local:3367/?leksah-token=….
// Paste it into the dialog this app shows.  The app opens it on every launch;
// leksah exchanges the token for a cookie and redirects to the IDE.  A
// three-finger tap brings the dialog back (to reload or change server).
class MainActivity : Activity() {
    private lateinit var web: WebView
    private val prefs by lazy { getSharedPreferences("leksah", Context.MODE_PRIVATE) }

    @SuppressLint("SetJavaScriptEnabled", "ClickableViewAccessibility")
    override fun onCreate(savedInstanceState: Bundle?) {
        super.onCreate(savedInstanceState)
        web = WebView(this)
        web.layoutParams = ViewGroup.LayoutParams(
            ViewGroup.LayoutParams.MATCH_PARENT, ViewGroup.LayoutParams.MATCH_PARENT)
        web.setBackgroundColor(getColor(R.color.leksah_bg))
        web.settings.apply {
            javaScriptEnabled = true
            domStorageEnabled = true
            mediaPlaybackRequiresUserGesture = false
        }
        CookieManager.getInstance().setAcceptCookie(true)
        web.webViewClient = Client()
        web.webChromeClient = WebChromeClient()
        setContentView(web)

        // A three-finger tap: the most fingers down at once in one gesture.
        var fingers = 0
        web.setOnTouchListener { _, ev ->
            when (ev.actionMasked) {
                MotionEvent.ACTION_DOWN -> fingers = 1
                MotionEvent.ACTION_POINTER_DOWN -> fingers = maxOf(fingers, ev.pointerCount)
                MotionEvent.ACTION_UP -> { if (fingers >= 3) showMenu(); fingers = 0 }
            }
            false
        }

        val url = prefs.getString(KEY, null)
        if (url == null) askForServer(null) else web.loadUrl(url)
    }

    override fun onPause() {
        super.onPause()
        CookieManager.getInstance().flush()
    }

    private fun showMenu() {
        AlertDialog.Builder(this)
            .setTitle(Uri.parse(prefs.getString(KEY, "") ?: "").host ?: "Leksah")
            .setItems(arrayOf("Reload", "Change server…")) { _, which ->
                when (which) {
                    0 -> prefs.getString(KEY, null)?.let { web.loadUrl(it) }
                    1 -> askForServer(null)
                }
            }
            .show()
    }

    private fun askForServer(problem: String?) {
        val field = EditText(this).apply {
            hint = "http://my-mac.local:3367/?leksah-token=…"
            inputType = InputType.TYPE_CLASS_TEXT or InputType.TYPE_TEXT_VARIATION_URI
            setText(prefs.getString(KEY, ""))
        }
        val box = LinearLayout(this).apply {
            orientation = LinearLayout.VERTICAL
            setPadding(48, 16, 48, 0)
            addView(field)
        }
        val message = (problem?.let { "$it\n\n" } ?: "") +
            "On the machine running leksah, run `leksah-cmd remote enable` (or " +
            "`leksah-cmd remote url` if it is already on) and paste one of the URLs " +
            "it prints. The phone must be on the same network."
        val dialog = AlertDialog.Builder(this)
            .setTitle("Connect to leksah")
            .setMessage(message)
            .setView(box)
            .setPositiveButton("Connect", null)
            .setNeutralButton("Paste", null)
            .setCancelable(prefs.contains(KEY))
            .create()
        dialog.setOnShowListener {
            dialog.getButton(AlertDialog.BUTTON_NEUTRAL).setOnClickListener {
                val clip = (getSystemService(CLIPBOARD_SERVICE) as ClipboardManager).primaryClip
                clip?.getItemAt(0)?.coerceToText(this)?.let { field.setText(it) }
            }
            dialog.getButton(AlertDialog.BUTTON_POSITIVE).setOnClickListener {
                val url = parse(field.text.toString())
                if (url == null) {
                    Toast.makeText(this, "That is not a leksah pairing URL: it needs a " +
                        "host and a leksah-token.", Toast.LENGTH_LONG).show()
                } else {
                    prefs.edit().putString(KEY, url).apply()
                    dialog.dismiss()
                    web.loadUrl(url)
                }
            }
        }
        dialog.show()
    }

    private inner class Client : WebViewClient() {
        override fun shouldOverrideUrlLoading(view: WebView, req: WebResourceRequest): Boolean {
            // Links to anywhere but leksah open in the browser.
            val server = Uri.parse(prefs.getString(KEY, "") ?: "").host
            if (req.url.host != server && req.url.scheme in listOf("http", "https")) {
                startActivity(Intent(Intent.ACTION_VIEW, req.url))
                return true
            }
            return false
        }

        override fun onPageStarted(view: WebView, url: String, favicon: Bitmap?) {}

        override fun onReceivedHttpError(view: WebView, req: WebResourceRequest,
                                         resp: WebResourceResponse) {
            if (req.isForMainFrame && resp.statusCode == 403) {
                askForServer("leksah turned this phone away: remote access is off, or " +
                    "the token has changed. Get a new URL with `leksah-cmd remote url`.")
            }
        }

        override fun onReceivedError(view: WebView, req: WebResourceRequest,
                                     err: WebResourceError) {
            if (!req.isForMainFrame) return
            val host = req.url.host
            view.loadDataWithBaseURL(null, """
                <html><body style="background:#1f1f21;color:#bbb;font-family:sans-serif;
                  padding:15vh 8vw;text-align:center">
                <p>Could not reach leksah at $host.</p><p>${err.description}</p>
                <p>Is leksah running with remote access on, and is the phone on the same
                network? Tap with three fingers to reload or change server.</p>
                </body></html>""".trimIndent(), "text/html", "utf-8", null)
        }
    }

    companion object {
        private const val KEY = "pairing-url"

        fun parse(text: String): String? {
            val uri = Uri.parse(text.trim())
            if (uri.scheme !in listOf("http", "https") || uri.host.isNullOrEmpty()) return null
            val token = uri.getQueryParameter("leksah-token") ?: return null
            return if (token.length >= 32) uri.toString() else null
        }
    }
}
