package org.leksah.remote

import android.annotation.SuppressLint
import android.app.Activity
import android.app.AlertDialog
import android.content.ClipboardManager
import android.content.Context
import android.content.Intent
import android.graphics.Bitmap
import android.net.Uri
import android.net.http.SslCertificate
import android.net.http.SslError
import android.os.Build
import android.os.Bundle
import android.os.Handler
import android.os.Looper
import android.text.InputType
import android.view.Gravity
import android.view.MotionEvent
import android.view.View
import android.view.ViewGroup
import android.view.WindowInsets
import android.webkit.CookieManager
import android.webkit.SslErrorHandler
import android.webkit.WebChromeClient
import android.webkit.WebResourceError
import android.webkit.WebResourceRequest
import android.webkit.WebResourceResponse
import android.webkit.WebView
import android.webkit.WebViewClient
import android.widget.EditText
import android.widget.FrameLayout
import android.widget.LinearLayout
import android.widget.ProgressBar
import android.widget.TextView
import android.widget.Toast
import com.google.mlkit.vision.barcode.common.Barcode
import com.google.mlkit.vision.codescanner.GmsBarcodeScannerOptions
import com.google.mlkit.vision.codescanner.GmsBarcodeScanning
import java.net.URL
import java.security.MessageDigest
import java.security.cert.CertificateException
import java.security.cert.X509Certificate
import javax.net.ssl.HttpsURLConnection
import javax.net.ssl.SSLContext
import javax.net.ssl.SSLException
import javax.net.ssl.TrustManager
import javax.net.ssl.X509TrustManager
import kotlin.concurrent.thread

// Leksah for Android: a remote client for the leksah IDE running on your Mac
// (or Linux machine).
//
// leksah's UI is a web page served by leksah itself, so this app is a full
// screen WebView pointed at it.  Nothing of the IDE runs on the phone.
//
// Pairing: leksah's Workspace ▸ Pair a Phone… shows a QR code holding a
// one-time code, org.leksah.remote://HOST:PORT/?leksah-pair=CODE&leksah-cert=FP.
// Scan it with Scan QR Code here, or with the phone's camera (which opens the
// link in this app).  The app trades the code for the remote-access token with
// POST https://HOST:PORT/leksah-pair over a connection pinned to FP, and keeps
// the https pairing URL that token makes.  Or paste the URL `leksah-cmd remote
// url` prints.  The app opens the URL on every launch; leksah exchanges the
// token for a cookie and redirects to the IDE.  The app accepts leksah's
// certificate only if its SHA-256 fingerprint is the leksah-cert in the URL.
// A three-finger tap brings up a menu (reload, change server).
class MainActivity : Activity() {
    private lateinit var web: WebView
    private lateinit var status: LinearLayout
    private lateinit var statusTitle: TextView
    private lateinit var statusDetail: TextView
    private val prefs by lazy { getSharedPreferences("leksah", Context.MODE_PRIVATE) }
    // The page now loading failed the pin check (onPageCommitVisible).
    private var pageRejected = false
    private val main = Handler(Looper.getMainLooper())
    private var away = false
    private var startPoll: Runnable? = null

    @SuppressLint("SetJavaScriptEnabled", "ClickableViewAccessibility")
    override fun onCreate(savedInstanceState: Bundle?) {
        super.onCreate(savedInstanceState)
        web = WebView(this)
        web.setBackgroundColor(getColor(R.color.leksah_bg))
        web.settings.apply {
            javaScriptEnabled = true
            domStorageEnabled = true
            mediaPlaybackRequiresUserGesture = false
            // leksah's page sees "LeksahRemote/" and uses its narrow (phone)
            // layout at any width, landscape included.
            userAgentString = "$userAgentString LeksahRemote/${BuildConfig.VERSION_NAME}"
        }
        CookieManager.getInstance().setAcceptCookie(true)
        web.webViewClient = Client()
        web.webChromeClient = WebChromeClient()

        val root = FrameLayout(this)
        root.setBackgroundColor(getColor(R.color.leksah_bg))
        root.addView(web, FrameLayout.LayoutParams(
            ViewGroup.LayoutParams.MATCH_PARENT, ViewGroup.LayoutParams.MATCH_PARENT))
        root.addView(buildStatusView(), FrameLayout.LayoutParams(
            ViewGroup.LayoutParams.WRAP_CONTENT, ViewGroup.LayoutParams.WRAP_CONTENT, Gravity.CENTER))
        // Android 15 draws an app targeting it edge to edge: the WebView would
        // run under the status bar (leksah's title bar and ☰ behind the clock)
        // and under the keyboard, which no longer resizes the window
        // (adjustResize).  Keep the page inside the system bars, the display
        // cutout and the keyboard; the page then sees the keyboard as a
        // smaller viewport, as the terminal key bar expects.
        if (Build.VERSION.SDK_INT >= Build.VERSION_CODES.R) {
            root.setOnApplyWindowInsetsListener { v, insets ->
                val bars = insets.getInsets(
                    WindowInsets.Type.systemBars() or WindowInsets.Type.displayCutout())
                val ime = insets.getInsets(WindowInsets.Type.ime())
                v.setPadding(bars.left, bars.top, bars.right, maxOf(bars.bottom, ime.bottom))
                WindowInsets.CONSUMED
            }
        }
        setContentView(root)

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

        // A pairing link from the camera (org.leksah.remote://…) wins over a
        // saved server.  (A URL saved by an older build, before remote access
        // was HTTPS, doesn't parse: ask for a new one.)
        if (!acceptIntent(intent)) {
            val url = prefs.getString(KEY, null)?.let { parse(it) }
            if (url == null) askForServer(null) else open(url)
        }
    }

    override fun onNewIntent(intent: Intent) {
        super.onNewIntent(intent)
        acceptIntent(intent)
    }

    private fun acceptIntent(intent: Intent?): Boolean {
        val data = intent?.data ?: return false
        if (data.scheme != PAIR_SCHEME) return false
        val link = pairLink(data.toString())
        if (link == null) askForServer("That is not a leksah pairing code.") else confirmPair(link)
        return true
    }

    // A pairing link from OUTSIDE the app (the camera, Lens, or any web page
    // or app: the link is BROWSABLE).  One for a different leksah (another
    // certificate) is only redeemed once the user says so: otherwise a link
    // planted on a web page could quietly re-pair this phone with someone
    // else's server, which would then see everything typed into it.  A link
    // to the leksah already paired with (same certificate) needs no asking.
    private fun confirmPair(link: PairLink) {
        val current = prefs.getString(KEY, null)?.let { parse(it) }
        val currentUri = current?.let { Uri.parse(it) }
        if (currentUri?.getQueryParameter("leksah-cert")?.lowercase() == link.pin) {
            redeem(link)
            return
        }
        hideStatus()
        val message = (if (currentUri == null) "Connect this phone to the leksah at ${link.host}?"
            else "This phone is paired with the leksah at ${currentUri.host}. Pair it with the " +
                 "leksah at ${link.host} instead?") +
            "\n\nOnly do this if you have just scanned the code leksah showed on your own " +
            "computer (Workspace ▸ Pair a Phone…). The leksah you pair with sees everything " +
            "you type here."
        AlertDialog.Builder(this)
            .setTitle("Pair with ${link.host}?")
            .setMessage(message)
            .setPositiveButton("Pair") { _, _ -> redeem(link) }
            .setNegativeButton("Cancel") { _, _ ->
                when {
                    current == null -> askForServer(null)
                    web.url == null -> open(current)
                }
            }
            .setCancelable(false)
            .show()
    }

    // Another app, or the screen going off: hang up cleanly (leksah keeps this
    // phone's window for it), and reconnect on coming back.  The page does the
    // same on visibilitychange; this makes sure of it.
    override fun onStop() {
        super.onStop()
        CookieManager.getInstance().flush()
        away = true
        web.evaluateJavascript("window.__leksahSuspend && window.__leksahSuspend()", null)
    }

    override fun onStart() {
        super.onStart()
        if (!away) return
        away = false
        prefs.getString(KEY, null)?.let { parse(it) }?.let { url ->
            open(url)
            showStatus("Reconnecting to ${Uri.parse(url).host}…", "Getting this phone's leksah window back.")
        }
    }

    private fun open(url: String) {
        showStatus("Connecting to ${Uri.parse(url).host}…", "Checking leksah's certificate and signing in.")
        web.loadUrl(url)
    }

    private fun showMenu() {
        AlertDialog.Builder(this)
            .setTitle(Uri.parse(prefs.getString(KEY, "") ?: "").host ?: "Leksah")
            .setItems(arrayOf("Reload", "Change server…")) { _, which ->
                when (which) {
                    0 -> prefs.getString(KEY, null)?.let { open(it) }
                    1 -> askForServer(null)
                }
            }
            .show()
    }

    private fun askForServer(problem: String?) {
        hideStatus()
        val field = EditText(this).apply {
            hint = "https://my-mac.local:4367/?leksah-token=…&leksah-cert=…"
            inputType = InputType.TYPE_CLASS_TEXT or InputType.TYPE_TEXT_VARIATION_URI
            setText(prefs.getString(KEY, ""))
        }
        val box = LinearLayout(this).apply {
            orientation = LinearLayout.VERTICAL
            setPadding(48, 16, 48, 0)
            addView(field)
        }
        val message = (problem?.let { "$it\n\n" } ?: "") +
            "In leksah on your computer, choose Workspace ▸ Pair a Phone… and scan the " +
            "code it shows, or paste the URL `leksah-cmd remote url` prints. (Turn " +
            "remote access on first with `leksah-cmd remote enable`, then restart " +
            "leksah.) The phone must be on the same network."
        val dialog = AlertDialog.Builder(this)
            .setTitle("Connect to leksah")
            .setMessage(message)
            .setView(box)
            .setPositiveButton("Connect", null)
            .setNeutralButton("Paste", null)
            .setNegativeButton("Scan QR Code", null)
            .setCancelable(prefs.contains(KEY))
            .create()
        dialog.setOnShowListener {
            dialog.getButton(AlertDialog.BUTTON_NEUTRAL).setOnClickListener {
                val clip = (getSystemService(CLIPBOARD_SERVICE) as ClipboardManager).primaryClip
                clip?.getItemAt(0)?.coerceToText(this)?.let { field.setText(it) }
            }
            dialog.getButton(AlertDialog.BUTTON_NEGATIVE).setOnClickListener {
                dialog.dismiss()
                scan()
            }
            dialog.getButton(AlertDialog.BUTTON_POSITIVE).setOnClickListener {
                if (accept(field.text.toString())) {
                    dialog.dismiss()
                } else {
                    Toast.makeText(this, "That is not a leksah pairing code or URL.",
                        Toast.LENGTH_LONG).show()
                }
            }
        }
        dialog.show()
    }

    // Google's code scanner (Play services): no camera permission for this
    // app, and the camera image never reaches it, only the code's text.
    private fun scan() {
        val options = GmsBarcodeScannerOptions.Builder()
            .setBarcodeFormats(Barcode.FORMAT_QR_CODE)
            .build()
        GmsBarcodeScanning.getClient(this, options).startScan()
            .addOnSuccessListener { code ->
                val text = code.rawValue ?: ""
                if (!accept(text)) askForServer("That QR code is not a leksah pairing code.")
            }
            .addOnCanceledListener { if (!prefs.contains(KEY)) askForServer(null) }
            .addOnFailureListener { e ->
                askForServer("The QR code scanner is not available here (${e.message}). " +
                    "Scan the code with the phone's camera instead, or paste the URL.")
            }
    }

    // A pairing URL or a pairing link.  False if it is neither.
    private fun accept(text: String): Boolean {
        parse(text)?.let { url ->
            prefs.edit().putString(KEY, url).apply()
            open(url)
            return true
        }
        val link = pairLink(text) ?: return false
        redeem(link)
        return true
    }

    // Trade a one-time pairing code for the token, over a connection that
    // accepts leksah's certificate only by its pinned fingerprint.
    private fun redeem(link: PairLink) {
        showStatus("Pairing with ${link.host}…",
            "Checking leksah's certificate and exchanging the one-time code.")
        thread {
            val result: Result<Pair<Int, String>> = runCatching {
                val conn = URL(link.endpoint).openConnection() as HttpsURLConnection
                val ctx = SSLContext.getInstance("TLS")
                ctx.init(null, arrayOf<TrustManager>(PinnedTrust(link.pin)), null)
                conn.sslSocketFactory = ctx.socketFactory
                // The certificate is self-signed for leksah, not for this host
                // name; the pin is what says it is the right one.
                conn.hostnameVerifier = javax.net.ssl.HostnameVerifier { _, _ -> true }
                conn.requestMethod = "POST"
                conn.doOutput = true
                conn.useCaches = false
                conn.connectTimeout = 15000
                conn.readTimeout = 15000
                conn.outputStream.use { it.write(link.code.toByteArray()) }
                val code = conn.responseCode
                val body = if (code == 200) conn.inputStream.bufferedReader().readText().trim() else ""
                conn.disconnect()
                code to body
            }
            main.post {
                val (code, token) = result.getOrElse { e ->
                    if (e is SSLException || e.cause is CertificateException) {
                        askForServer("The leksah at ${link.host} is not the one in the code: " +
                            "its certificate is different.")
                    } else {
                        askForServer("Could not reach leksah at ${link.host}: ${e.message}")
                    }
                    return@post
                }
                val url = if (code == 200) parse(Uri.Builder().scheme("https")
                    .encodedAuthority(link.authority).path("/")
                    .appendQueryParameter("leksah-token", token)
                    .appendQueryParameter("leksah-cert", link.pin)
                    .build().toString()) else null
                when {
                    url != null -> {
                        prefs.edit().putString(KEY, url).apply()
                        open(url)
                    }
                    code == 403 -> askForServer("That pairing code has been used or has expired. " +
                        "Show a new one in leksah (Workspace ▸ Pair a Phone…).")
                    else -> askForServer("leksah at ${link.host} answered HTTP $code.")
                }
            }
        }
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

        override fun onPageStarted(view: WebView, url: String, favicon: Bitmap?) {
            if (url.startsWith("https:")) pageRejected = false
        }

        override fun onPageCommitVisible(view: WebView, url: String) {
            if (!url.startsWith("https:")) return
            // The page's certificate, checked again: the pin decides, not
            // whether the system (or onReceivedSslError) let it through.
            val cert = view.certificate
            if (cert == null || !pinned(Uri.parse(url).host, cert)) {
                pageRejected = true
                view.stopLoading()
                view.loadUrl("about:blank")
                notPaired(Uri.parse(url).host)
                return
            }
            showStatus("Loading leksah…", "Signed in. Fetching leksah's page.")
        }

        override fun onPageFinished(view: WebView, url: String) {
            // Not for a page the pin turned away: stopLoading can still
            // finish it, and the IDE overlay would cover the warning.
            if (url.startsWith("https:") && !pageRejected) waitForIDE()
        }

        // leksah's certificate is self-signed, so the system can't vouch for
        // it: go on exactly when it is the certificate the pairing URL names
        // (by SHA-256 fingerprint) and the host is leksah's.  WebView then
        // remembers the decision for that host and certificate, websocket
        // included.
        // No certificate authority is trusted (network_security_config.xml),
        // so every connection comes here, websocket included.
        override fun onReceivedSslError(view: WebView, handler: SslErrorHandler, error: SslError) {
            val host = Uri.parse(error.url).host
            if (pinned(host, error.certificate)) {
                handler.proceed()
            } else {
                handler.cancel()
                notPaired(host)
            }
        }

        override fun onReceivedHttpError(view: WebView, req: WebResourceRequest,
                                         resp: WebResourceResponse) {
            if (req.isForMainFrame && resp.statusCode == 403) {
                askForServer("leksah turned this phone away: remote access is off, or " +
                    "the token has changed. Pair again (Workspace ▸ Pair a Phone…).")
            }
        }

        override fun onReceivedError(view: WebView, req: WebResourceRequest,
                                     err: WebResourceError) {
            if (!req.isForMainFrame) return
            showProblem("Could not reach leksah at ${req.url.host}.\n\n${err.description}\n\n" +
                "Is leksah running with remote access on, and is the phone on the same " +
                "network?")
        }
    }

    // MARK: status

    private fun buildStatusView(): View {
        status = LinearLayout(this).apply {
            orientation = LinearLayout.VERTICAL
            gravity = Gravity.CENTER_HORIZONTAL
            setPadding(64, 32, 64, 32)
            visibility = View.GONE
            isClickable = false
        }
        statusTitle = TextView(this).apply {
            textSize = 17f
            setTextColor(0xFFDDDDDD.toInt())
            gravity = Gravity.CENTER
            setPadding(0, 24, 0, 8)
        }
        statusDetail = TextView(this).apply {
            textSize = 13f
            setTextColor(0xFF999999.toInt())
            gravity = Gravity.CENTER
        }
        status.addView(ProgressBar(this))
        status.addView(statusTitle)
        status.addView(statusDetail)
        return status
    }

    private fun showStatus(title: String, detail: String) {
        statusTitle.text = title
        statusDetail.text = detail
        status.visibility = View.VISIBLE
        status.bringToFront()
    }

    private fun hideStatus() {
        status.visibility = View.GONE
        startPoll?.let { main.removeCallbacks(it) }
        startPoll = null
    }

    // The page has loaded; leksah builds the IDE into it over the websocket.
    // Poll until something is in the body.  If nothing comes, say so rather
    // than leave a blank screen.
    private fun waitForIDE() {
        showStatus("Starting the IDE…", "The page has loaded; leksah is building the IDE in it.")
        startPoll?.let { main.removeCallbacks(it) }
        val started = System.currentTimeMillis()
        val poll = object : Runnable {
            override fun run() {
                web.evaluateJavascript("document.body ? document.body.childElementCount : 0") { r ->
                    when {
                        (r?.toIntOrNull() ?: 0) > 0 -> hideStatus()
                        System.currentTimeMillis() - started > 30000 -> {
                            statusTitle.text = "The IDE has not started"
                            statusDetail.text = "leksah's page loaded, but the IDE has not started. " +
                                "The leksah on the computer may be too old to serve phones: update " +
                                "and restart it. Tap with three fingers to reload."
                            main.postDelayed(this, 1000)
                        }
                        else -> main.postDelayed(this, 500)
                    }
                }
            }
        }
        startPoll = poll
        main.postDelayed(poll, 500)
    }

    private fun showProblem(text: String) {
        hideStatus()
        val esc = text.replace("&", "&amp;").replace("<", "&lt;").replace("\n", "<br>")
        web.loadDataWithBaseURL(null, """
            <html><body style="background:#1f1f21;color:#bbb;font-family:sans-serif;
              padding:15vh 8vw;text-align:center">
            <p>$esc</p><p>Tap with three fingers to reload or change server.</p>
            </body></html>""".trimIndent(), "text/html", "utf-8", null)
    }

    // Is this the certificate the pairing URL names (by SHA-256 fingerprint),
    // on the host it names?
    private fun pinned(host: String?, cert: SslCertificate): Boolean {
        val paired = prefs.getString(KEY, null)?.let { Uri.parse(it) } ?: return false
        val pin = paired.getQueryParameter("leksah-cert")?.lowercase() ?: return false
        return fingerprint(cert) == pin && host.equals(paired.host, ignoreCase = true)
    }

    private fun notPaired(host: String?) {
        showProblem("The leksah at $host is not the one this phone paired with: its " +
            "certificate is different. If you reset remote access (leksah-cmd remote " +
            "reset), pair again; otherwise something on the network may be pretending " +
            "to be your computer.")
    }

    // SHA-256 of the certificate's DER bytes, lower-case hex.
    private fun fingerprint(cert: SslCertificate): String? {
        val der = if (Build.VERSION.SDK_INT >= Build.VERSION_CODES.Q) {
            cert.x509Certificate?.encoded
        } else {
            SslCertificate.saveState(cert).getByteArray("x509-certificate")
        } ?: return null
        return sha256(der)
    }

    // Trusts exactly the certificate whose SHA-256 is the pin.
    private class PinnedTrust(private val pin: String) : X509TrustManager {
        override fun checkClientTrusted(chain: Array<out X509Certificate>?, authType: String?) =
            throw CertificateException("not a server")
        override fun checkServerTrusted(chain: Array<out X509Certificate>?, authType: String?) {
            val leaf = chain?.firstOrNull() ?: throw CertificateException("no certificate")
            if (sha256(leaf.encoded) != pin) throw CertificateException("certificate is not the pinned one")
        }
        override fun getAcceptedIssuers(): Array<X509Certificate> = arrayOf()
    }

    class PairLink(val endpoint: String, val code: String, val pin: String,
                   val host: String, val authority: String)

    companion object {
        private const val KEY = "pairing-url"
        const val PAIR_SCHEME = "org.leksah.remote"

        fun sha256(bytes: ByteArray): String =
            MessageDigest.getInstance("SHA-256").digest(bytes).joinToString("") { "%02x".format(it) }

        private fun isHex64(s: String?) =
            s != null && s.length == 64 && s.all { it in '0'..'9' || it in 'a'..'f' }

        // A URL leksah-cmd printed: https, a host, the token, and the SHA-256
        // fingerprint of leksah's certificate.
        fun parse(text: String): String? {
            val uri = Uri.parse(text.trim())
            if (uri.scheme != "https" || uri.host.isNullOrEmpty()) return null
            val token = uri.getQueryParameter("leksah-token") ?: return null
            val cert = uri.getQueryParameter("leksah-cert")?.lowercase()
            return if (token.length >= 32 && isHex64(cert)) uri.toString() else null
        }

        // A pairing link from the QR code: the one-time code and the pin.
        fun pairLink(text: String): PairLink? {
            val uri = Uri.parse(text.trim())
            if (uri.scheme?.lowercase() != PAIR_SCHEME || uri.host.isNullOrEmpty()) return null
            val code = uri.getQueryParameter("leksah-pair")?.lowercase()
            val pin = uri.getQueryParameter("leksah-cert")?.lowercase()
            if (!isHex64(code) || !isHex64(pin)) return null
            val authority = uri.encodedAuthority ?: return null
            return PairLink("https://$authority/leksah-pair", code!!, pin!!, uri.host!!, authority)
        }
    }
}
