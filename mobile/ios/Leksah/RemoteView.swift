import CryptoKit
import ObjectiveC
import SwiftUI
import UIKit
import WebKit

// The IDE: leksah's page in a WKWebView.  A three-finger tap brings up a menu
// (reload, change server).
struct RemoteView: UIViewControllerRepresentable {
    let url: URL
    @EnvironmentObject var server: ServerStore

    func makeUIViewController(context: Context) -> RemoteViewController {
        RemoteViewController(url: url, server: server)
    }

    func updateUIViewController(_ vc: RemoteViewController, context: Context) {
        vc.load(url)
    }
}

final class RemoteViewController: UIViewController, WKNavigationDelegate, WKUIDelegate,
                                  UIGestureRecognizerDelegate {
    private var url: URL
    private let server: ServerStore
    private var webView: WKWebView!
    private let errorView = UIStackView()
    private let errorLabel = UILabel()
    private var loaded: URL?
    // What the page is doing until the IDE is on screen: connecting, loading,
    // starting.  (A blank black screen says nothing.)
    private let statusView = UIStackView()
    private let statusLabel = UILabel()
    private let statusDetail = UILabel()
    private var startTimer: Timer?
    private var startedWaiting: Date?

    init(url: URL, server: ServerStore) {
        self.url = url
        self.server = server
        super.init(nibName: nil, bundle: nil)
    }

    required init?(coder: NSCoder) { fatalError("not used") }

    override func viewDidLoad() {
        super.viewDidLoad()
        view.backgroundColor = UIColor(red: 0.12, green: 0.12, blue: 0.13, alpha: 1)

        let config = WKWebViewConfiguration()
        // The cookie leksah sets for the token must outlive the app.
        config.websiteDataStore = .default()
        config.allowsInlineMediaPlayback = true
        // leksah's page sees "LeksahRemote/" in the user agent and uses its
        // narrow (phone) layout at any width, landscape included.
        let version = Bundle.main.object(forInfoDictionaryKey: "CFBundleShortVersionString") as? String ?? "0"
        config.applicationNameForUserAgent = "Mobile/15E148 LeksahRemote/\(version)"
        webView = WKWebView(frame: .zero, configuration: config)
        webView.navigationDelegate = self
        webView.uiDelegate = self
        webView.isOpaque = false
        webView.backgroundColor = view.backgroundColor
        webView.scrollView.bounces = false
        webView.scrollView.contentInsetAdjustmentBehavior = .never
        webView.allowsBackForwardNavigationGestures = false
        webView.translatesAutoresizingMaskIntoConstraints = false
        hideFormAccessoryBar(webView)
        view.addSubview(webView)
        let guide = view.safeAreaLayoutGuide
        NSLayoutConstraint.activate([
            webView.topAnchor.constraint(equalTo: guide.topAnchor),
            webView.bottomAnchor.constraint(equalTo: view.bottomAnchor),
            webView.leadingAnchor.constraint(equalTo: guide.leadingAnchor),
            webView.trailingAnchor.constraint(equalTo: guide.trailingAnchor),
        ])

        let menuTap = UITapGestureRecognizer(target: self, action: #selector(showMenu))
        menuTap.numberOfTouchesRequired = 3
        menuTap.cancelsTouchesInView = false
        menuTap.delegate = self
        webView.addGestureRecognizer(menuTap)

        setUpErrorView()
        setUpStatusView()
        load(url)

        // Another app, or the phone locking: hang up cleanly (leksah keeps
        // this phone's window for it), and reconnect on coming back.  The
        // page does the same on visibilitychange; this makes sure of it.
        let nc = NotificationCenter.default
        nc.addObserver(self, selector: #selector(wentAway),
                       name: UIApplication.didEnterBackgroundNotification, object: nil)
        nc.addObserver(self, selector: #selector(cameBack),
                       name: UIApplication.willEnterForegroundNotification, object: nil)
    }

    private var away = false

    @objc private func wentAway() {
        away = true
        webView.evaluateJavaScript("window.__leksahSuspend && window.__leksahSuspend()")
    }

    @objc private func cameBack() {
        guard away else { return }
        away = false
        // Load it again from the start (the page may also be reloading
        // itself; this navigation replaces that one).  leksah gives the
        // phone its window back.
        reload()
        showStatus("Reconnecting to \(url.host ?? "leksah")…", "Getting this phone's leksah window back.")
    }

    func load(_ newURL: URL) {
        guard webView != nil, loaded != newURL else { return }
        url = newURL
        loaded = newURL
        errorView.isHidden = true
        showStatus("Connecting to \(newURL.host ?? "leksah")…",
                   "Checking leksah's certificate and signing in.")
        webView.load(URLRequest(url: newURL, cachePolicy: .reloadIgnoringLocalCacheData))
    }

    @objc private func reload() {
        loaded = nil
        load(url)
    }

    @objc private func showMenu() {
        let sheet = UIAlertController(title: url.host, message: nil, preferredStyle: .actionSheet)
        sheet.addAction(UIAlertAction(title: "Reload", style: .default) { _ in self.reload() })
        sheet.addAction(UIAlertAction(title: "Change server…", style: .default) { _ in
            self.server.askAgain(because: nil)
        })
        sheet.addAction(UIAlertAction(title: "Cancel", style: .cancel))
        sheet.popoverPresentationController?.sourceView = view
        sheet.popoverPresentationController?.sourceRect =
            CGRect(x: view.bounds.midX, y: view.bounds.midY, width: 1, height: 1)
        present(sheet, animated: true)
    }

    func gestureRecognizer(_ g: UIGestureRecognizer,
                           shouldRecognizeSimultaneouslyWith other: UIGestureRecognizer) -> Bool {
        true
    }

    // MARK: errors

    private func setUpErrorView() {
        errorLabel.numberOfLines = 0
        errorLabel.textAlignment = .center
        errorLabel.textColor = .secondaryLabel
        let retry = UIButton(type: .system)
        retry.setTitle("Retry", for: .normal)
        retry.addTarget(self, action: #selector(reload), for: .touchUpInside)
        let change = UIButton(type: .system)
        change.setTitle("Change server…", for: .normal)
        change.addAction(UIAction { [weak self] _ in self?.server.askAgain(because: nil) },
                         for: .touchUpInside)
        [errorLabel, retry, change].forEach(errorView.addArrangedSubview)
        errorView.axis = .vertical
        errorView.spacing = 16
        errorView.isHidden = true
        errorView.translatesAutoresizingMaskIntoConstraints = false
        view.addSubview(errorView)
        NSLayoutConstraint.activate([
            errorView.centerXAnchor.constraint(equalTo: view.centerXAnchor),
            errorView.centerYAnchor.constraint(equalTo: view.centerYAnchor),
            errorView.widthAnchor.constraint(lessThanOrEqualTo: view.widthAnchor, multiplier: 0.85),
        ])
    }

    private func showError(_ text: String) {
        hideStatus()
        errorLabel.text = text
        errorView.isHidden = false
    }

    // MARK: status

    private func setUpStatusView() {
        let spinner = UIActivityIndicatorView(style: .large)
        spinner.color = .secondaryLabel
        spinner.startAnimating()
        statusLabel.font = .preferredFont(forTextStyle: .headline)
        statusLabel.textColor = .label
        statusLabel.textAlignment = .center
        statusLabel.numberOfLines = 0
        statusDetail.font = .preferredFont(forTextStyle: .footnote)
        statusDetail.textColor = .secondaryLabel
        statusDetail.textAlignment = .center
        statusDetail.numberOfLines = 0
        [spinner, statusLabel, statusDetail].forEach(statusView.addArrangedSubview)
        statusView.axis = .vertical
        statusView.spacing = 12
        statusView.isHidden = true
        statusView.isUserInteractionEnabled = false
        statusView.translatesAutoresizingMaskIntoConstraints = false
        view.addSubview(statusView)
        NSLayoutConstraint.activate([
            statusView.centerXAnchor.constraint(equalTo: view.centerXAnchor),
            statusView.centerYAnchor.constraint(equalTo: view.centerYAnchor),
            statusView.widthAnchor.constraint(lessThanOrEqualTo: view.widthAnchor, multiplier: 0.85),
        ])
    }

    private func showStatus(_ title: String, _ detail: String) {
        statusLabel.text = title
        statusDetail.text = detail
        statusView.isHidden = false
        view.bringSubviewToFront(statusView)
    }

    private func hideStatus() {
        statusView.isHidden = true
        startTimer?.invalidate()
        startTimer = nil
    }

    // The page has loaded; leksah builds the IDE into it over the websocket.
    // Poll until something is in the body.  If nothing comes, say so rather
    // than leave a blank screen.
    private func waitForIDE() {
        showStatus("Starting the IDE…", "The page has loaded; leksah is building the IDE in it.")
        startedWaiting = Date()
        startTimer?.invalidate()
        startTimer = Timer.scheduledTimer(withTimeInterval: 0.5, repeats: true) { [weak self] _ in
            guard let self else { return }
            self.webView.evaluateJavaScript("document.body ? document.body.childElementCount : 0") { r, _ in
                if let n = r as? Int, n > 0 {
                    self.hideStatus()
                    self.errorView.isHidden = true
                } else if let t0 = self.startedWaiting, Date().timeIntervalSince(t0) > 30,
                          self.errorView.isHidden {
                    // Keep polling: if the IDE turns up after all, the error goes.
                    self.errorLabel.text = "leksah's page loaded, but the IDE has not started. "
                        + "The leksah on the Mac may be too old to serve phones: update and restart it, "
                        + "then tap Retry."
                    self.errorView.isHidden = false
                    self.statusView.isHidden = true
                }
            }
        }
    }

    // MARK: WKNavigationDelegate

    func webView(_ webView: WKWebView, decidePolicyFor response: WKNavigationResponse,
                 decisionHandler: @escaping (WKNavigationResponsePolicy) -> Void) {
        if response.isForMainFrame, let http = response.response as? HTTPURLResponse,
           http.statusCode == 403 {
            decisionHandler(.cancel)
            server.askAgain(because: "leksah turned this phone away: remote access is off, "
                + "or the token has changed. Get a new URL with `leksah-cmd remote url`.")
            return
        }
        decisionHandler(.allow)
    }

    func webView(_ webView: WKWebView, decidePolicyFor action: WKNavigationAction,
                 decisionHandler: @escaping (WKNavigationActionPolicy) -> Void) {
        // Links to anywhere but leksah open in Safari.
        if let target = action.request.url, let host = target.host,
           host != url.host, ["http", "https"].contains(target.scheme ?? ""),
           action.navigationType == .linkActivated {
            UIApplication.shared.open(target)
            decisionHandler(.cancel)
            return
        }
        decisionHandler(.allow)
    }

    func webView(_ webView: WKWebView, didCommit nav: WKNavigation!) {
        showStatus("Loading leksah…", "Signed in. Fetching leksah's page.")
    }

    func webView(_ webView: WKWebView, didFinish nav: WKNavigation!) {
        // (again: a web content process that was restarted has a new view)
        hideFormAccessoryBar(webView)
        waitForIDE()
    }

    func webView(_ webView: WKWebView, didFailProvisionalNavigation nav: WKNavigation!,
                 withError error: Error) {
        failed(error)
    }

    func webView(_ webView: WKWebView, didFail nav: WKNavigation!, withError error: Error) {
        failed(error)
    }

    private func failed(_ error: Error) {
        let e = error as NSError
        if e.domain == NSURLErrorDomain && e.code == NSURLErrorCancelled { return }
        if e.domain == "WebKitErrorDomain" && e.code == 102 { return }  // frame load interrupted
        showError("Could not reach leksah at \(url.host ?? "?"):\(url.port.map(String.init) ?? "")."
            + "\n\n\(e.localizedDescription)\n\nIs leksah running with remote access on, "
            + "and is the phone on the same network as the Mac?")
    }

    func webViewWebContentProcessDidTerminate(_ webView: WKWebView) { reload() }

    // leksah's certificate is self-signed, so the system can't vouch for it:
    // accept it exactly when its SHA-256 fingerprint is the one in the pairing
    // URL, and refuse every other certificate for leksah's host, even one the
    // system would trust.  Other hosts get the system's usual checks.
    func webView(_ webView: WKWebView, didReceive challenge: URLAuthenticationChallenge,
                 completionHandler: @escaping (URLSession.AuthChallengeDisposition, URLCredential?) -> Void) {
        let space = challenge.protectionSpace
        guard space.authenticationMethod == NSURLAuthenticationMethodServerTrust,
              let trust = space.serverTrust,
              space.host.lowercased() == url.host?.lowercased()
        else {
            completionHandler(.performDefaultHandling, nil)
            return
        }
        if let fp = ServerStore.fingerprint(of: trust), fp == ServerStore.certPin(of: url) {
            completionHandler(.useCredential, URLCredential(trust: trust))
        } else {
            completionHandler(.cancelAuthenticationChallenge, nil)
            DispatchQueue.main.async {
                self.showError("The leksah at \(self.url.host ?? "?") is not the one this phone "
                    + "paired with: its certificate is different. If you reset remote access "
                    + "(leksah-cmd remote reset), pair again with the new URL; otherwise "
                    + "something on the network may be pretending to be your Mac.")
            }
        }
    }

    // MARK: WKUIDelegate: the page's alert/confirm/prompt and new windows

    func webView(_ webView: WKWebView, createWebViewWith configuration: WKWebViewConfiguration,
                 for action: WKNavigationAction, windowFeatures: WKWindowFeatures) -> WKWebView? {
        if let target = action.request.url { UIApplication.shared.open(target) }
        return nil
    }

    func webView(_ webView: WKWebView, runJavaScriptAlertPanelWithMessage message: String,
                 initiatedByFrame frame: WKFrameInfo, completionHandler: @escaping () -> Void) {
        let a = UIAlertController(title: nil, message: message, preferredStyle: .alert)
        a.addAction(UIAlertAction(title: "OK", style: .default) { _ in completionHandler() })
        present(a, animated: true)
    }

    func webView(_ webView: WKWebView, runJavaScriptConfirmPanelWithMessage message: String,
                 initiatedByFrame frame: WKFrameInfo,
                 completionHandler: @escaping (Bool) -> Void) {
        let a = UIAlertController(title: nil, message: message, preferredStyle: .alert)
        a.addAction(UIAlertAction(title: "Cancel", style: .cancel) { _ in completionHandler(false) })
        a.addAction(UIAlertAction(title: "OK", style: .default) { _ in completionHandler(true) })
        present(a, animated: true)
    }

    func webView(_ webView: WKWebView, runJavaScriptTextInputPanelWithPrompt prompt: String,
                 defaultText: String?, initiatedByFrame frame: WKFrameInfo,
                 completionHandler: @escaping (String?) -> Void) {
        let a = UIAlertController(title: nil, message: prompt, preferredStyle: .alert)
        a.addTextField { $0.text = defaultText }
        a.addAction(UIAlertAction(title: "Cancel", style: .cancel) { _ in completionHandler(nil) })
        a.addAction(UIAlertAction(title: "OK", style: .default) { _ in
            completionHandler(a.textFields?.first?.text)
        })
        present(a, animated: true)
    }
}

// iOS's form bar over the keyboard (↑ ↓ to move between a page's text fields,
// ✓ to close the keyboard) appears whenever a page's text field has focus —
// and the terminal's input is one.  Here ↑ ↓ only move typing out of the
// terminal (to the agents' search box, say), and the key bar's ⌨︎ already
// closes the keyboard; without it the key bar sits on the keyboard, and the
// terminal gets its 44pt back.
//
// WebKit has no setting for it: the bar is the inputAccessoryView of the web
// view's content view, so that view is given a subclass of its own class that
// answers nil (what Capacitor and Ionic do).  Idempotent.
private let noAccessorySuffix = "_LeksahNoAccessory"

func hideFormAccessoryBar(_ webView: WKWebView) {
    guard let content = webView.scrollView.subviews.first(where: {
              String(describing: type(of: $0)).hasPrefix("WKContent") }),
          let base: AnyClass = object_getClass(content) else { return }
    let baseName = NSStringFromClass(base)
    if baseName.hasSuffix(noAccessorySuffix) { return }
    let name = baseName + noAccessorySuffix
    var sub: AnyClass? = NSClassFromString(name)
    if sub == nil {
        let sel = #selector(getter: UIResponder.inputAccessoryView)
        guard let made = objc_allocateClassPair(base, name, 0),
              let method = class_getInstanceMethod(UIResponder.self, sel) else { return }
        let none: @convention(block) (AnyObject) -> AnyObject? = { _ in nil }
        class_addMethod(made, sel, imp_implementationWithBlock(none), method_getTypeEncoding(method))
        objc_registerClassPair(made)
        sub = made
    }
    if let sub { object_setClass(content, sub) }
}
