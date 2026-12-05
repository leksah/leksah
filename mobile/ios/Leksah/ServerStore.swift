import CryptoKit
import Foundation
import Security

// The pairing URL (it carries the token, so it lives in the Keychain), and
// whether the connect screen is up.
final class ServerStore: ObservableObject {
    @Published private(set) var pairingURL: URL?
    @Published var showingConnect = false
    // Why the connect screen came back, if it was not the user's choice.
    @Published var problem: String?
    // A pairing code is being traded for the token: with which host.
    @Published private(set) var redeeming = false
    @Published private(set) var redeemingHost: String?
    // A pairing link from outside the app, waiting for the user to say yes
    // (acceptExternal).
    @Published var pendingLink: PairLink?

    private static let account = "pairing-url"
    private static let service = Bundle.main.bundleIdentifier ?? "org.leksah.remote"

    init() {
        // (A URL saved by an older build, before remote access was HTTPS,
        // doesn't parse: the connect screen asks for a new one.)
        if let s = Self.readKeychain(), let url = Self.parse(s) {
            pairingURL = url
        }
        // A pairing URL baked in by `LEKSAH_PAIRING_URL=… ./build.sh` (see
        // README.md): taken the first time a build carrying it runs, so a
        // reinstall with a new URL replaces the old one, but a server the user
        // picked since is kept.
        let defaults = UserDefaults.standard
        if let baked = Bundle.main.object(forInfoDictionaryKey: "LeksahPairingURL") as? String,
           let url = Self.parse(baked),
           defaults.string(forKey: "bakedPairingURL") != baked {
            defaults.set(baked, forKey: "bakedPairingURL")
            Self.writeKeychain(url.absoluteString)
            pairingURL = url
        }
    }

    // A URL leksah-cmd printed: https, a host, the token, and the SHA-256
    // fingerprint of leksah's (self-signed) certificate.
    static func parse(_ text: String) -> URL? {
        let trimmed = text.trimmingCharacters(in: .whitespacesAndNewlines)
        guard let comps = URLComponents(string: trimmed),
              comps.scheme?.lowercased() == "https",
              let host = comps.host, !host.isEmpty,
              let token = comps.queryItems?.first(where: { $0.name == "leksah-token" })?.value,
              token.count >= 32,
              let url = comps.url, certPin(of: url) != nil
        else { return nil }
        return url
    }

    // The certificate fingerprint in a pairing URL: 64 hex digits, lower case.
    static func certPin(of url: URL) -> String? {
        guard let fp = URLComponents(url: url, resolvingAgainstBaseURL: false)?
                .queryItems?.first(where: { $0.name == "leksah-cert" })?.value?.lowercased(),
              fp.count == 64, fp.allSatisfy({ $0.isHexDigit })
        else { return nil }
        return fp
    }

    // MARK: Pairing codes
    //
    // The QR code leksah shows (Workspace ▸ Pair a Phone…) is
    // org.leksah.remote://HOST:PORT/?leksah-pair=CODE&leksah-cert=FP: a
    // one-time code, not the token.  The app trades it for the token with
    // POST https://HOST:PORT/leksah-pair over a connection pinned to FP, and
    // saves the https pairing URL that token makes.

    static let pairScheme = "org.leksah.remote"

    // A pairing link: the https URL to trade its code at, the code, and the pin.
    struct PairLink {
        let endpoint: URL
        let code: String
        let pin: String
        let host: String
        let port: Int?
    }

    static func pairLink(_ text: String) -> PairLink? {
        let trimmed = text.trimmingCharacters(in: .whitespacesAndNewlines)
        guard var comps = URLComponents(string: trimmed),
              comps.scheme?.lowercased() == pairScheme,
              let host = comps.host, !host.isEmpty,
              let code = comps.queryItems?.first(where: { $0.name == "leksah-pair" })?.value?.lowercased(),
              code.count == 64, code.allSatisfy({ $0.isHexDigit }),
              let pin = comps.queryItems?.first(where: { $0.name == "leksah-cert" })?.value?.lowercased(),
              pin.count == 64, pin.allSatisfy({ $0.isHexDigit })
        else { return nil }
        comps.scheme = "https"
        comps.path = "/leksah-pair"
        comps.queryItems = nil
        guard let endpoint = comps.url else { return nil }
        return PairLink(endpoint: endpoint, code: code, pin: pin, host: host, port: comps.port)
    }

    // A pairing URL or a pairing link, from the scanner, Paste or the Camera
    // app.  Returns false if it is neither.
    @discardableResult
    func accept(_ text: String) -> Bool {
        if let url = Self.parse(text) { save(url); return true }
        guard let link = Self.pairLink(text) else { return false }
        redeem(link)
        return true
    }

    // A pairing link from OUTSIDE the app (the Camera app, or any web page or
    // app that opens an org.leksah.remote: link).  One for a different leksah
    // (another certificate) waits for the user to say yes (pendingLink):
    // otherwise a link planted on a web page could quietly re-pair this phone
    // with someone else's server, which would then see everything typed into
    // it.  A link to the leksah already paired with needs no asking.
    @discardableResult
    func acceptExternal(_ text: String) -> Bool {
        guard let link = Self.pairLink(text) else { return false }
        if let current = pairingURL, Self.certPin(of: current) == link.pin {
            redeem(link)
        } else {
            pendingLink = link
        }
        return true
    }

    func confirmPending() {
        if let link = pendingLink { pendingLink = nil; redeem(link) }
    }

    func cancelPending() {
        pendingLink = nil
        if pairingURL == nil { askAgain(because: nil) }
    }

    private func redeem(_ link: PairLink) {
        redeeming = true
        redeemingHost = link.host
        problem = nil
        var req = URLRequest(url: link.endpoint, cachePolicy: .reloadIgnoringLocalCacheData, timeoutInterval: 15)
        req.httpMethod = "POST"
        req.httpBody = Data(link.code.utf8)
        let session = URLSession(configuration: .ephemeral, delegate: PinnedDelegate(pin: link.pin, host: link.host),
                                 delegateQueue: nil)
        session.dataTask(with: req) { data, response, error in
            session.finishTasksAndInvalidate()
            let status = (response as? HTTPURLResponse)?.statusCode
            let token = data.flatMap { String(data: $0, encoding: .utf8) }?
                .trimmingCharacters(in: .whitespacesAndNewlines)
            DispatchQueue.main.async {
                self.redeeming = false
                self.redeemingHost = nil
                var comps = URLComponents()
                comps.scheme = "https"
                comps.host = link.host
                comps.port = link.port
                comps.path = "/"
                comps.queryItems = [URLQueryItem(name: "leksah-token", value: token),
                                    URLQueryItem(name: "leksah-cert", value: link.pin)]
                if status == 200, let s = comps.url?.absoluteString, let url = Self.parse(s) {
                    self.save(url)
                } else if status == 403 {
                    self.askAgain(because: "That pairing code has been used or has expired. "
                        + "Show a new one in leksah (Workspace ▸ Pair a Phone…).")
                } else if (error as? URLError)?.code == .cancelled {
                    self.askAgain(because: "The leksah at \(link.host) is not the one in the code: "
                        + "its certificate is different.")
                } else {
                    self.askAgain(because: "Could not reach leksah at \(link.host): "
                        + (error?.localizedDescription ?? "HTTP \(status ?? 0)"))
                }
            }
        }.resume()
    }

    // The SHA-256 of a connection's leaf certificate, lower-case hex.
    static func fingerprint(of trust: SecTrust) -> String? {
        guard let leaf = (SecTrustCopyCertificateChain(trust) as? [SecCertificate])?.first else { return nil }
        return SHA256.hash(data: SecCertificateCopyData(leaf) as Data)
            .map { String(format: "%02x", $0) }.joined()
    }

    func save(_ url: URL) {
        Self.writeKeychain(url.absoluteString)
        pairingURL = url
        problem = nil
        showingConnect = false
    }

    func askAgain(because why: String?) {
        problem = why
        showingConnect = true
    }

    // MARK: Keychain

    private static func query() -> [String: Any] {
        [kSecClass as String: kSecClassGenericPassword,
         kSecAttrService as String: service,
         kSecAttrAccount as String: account]
    }

    private static func readKeychain() -> String? {
        var q = query()
        q[kSecReturnData as String] = true
        q[kSecMatchLimit as String] = kSecMatchLimitOne
        var item: CFTypeRef?
        guard SecItemCopyMatching(q as CFDictionary, &item) == errSecSuccess,
              let data = item as? Data else { return nil }
        return String(data: data, encoding: .utf8)
    }

    private static func writeKeychain(_ value: String) {
        let data = Data(value.utf8)
        SecItemDelete(query() as CFDictionary)
        var q = query()
        q[kSecValueData as String] = data
        q[kSecAttrAccessible as String] = kSecAttrAccessibleAfterFirstUnlockThisDeviceOnly
        SecItemAdd(q as CFDictionary, nil)
    }
}

// Accepts leksah's self-signed certificate for its host exactly when its
// fingerprint is the pinned one; nothing else.
private final class PinnedDelegate: NSObject, URLSessionDelegate {
    let pin: String
    let host: String
    init(pin: String, host: String) { self.pin = pin; self.host = host }

    func urlSession(_ session: URLSession, didReceive challenge: URLAuthenticationChallenge,
                    completionHandler: @escaping (URLSession.AuthChallengeDisposition, URLCredential?) -> Void) {
        let space = challenge.protectionSpace
        guard space.authenticationMethod == NSURLAuthenticationMethodServerTrust,
              let trust = space.serverTrust,
              space.host.lowercased() == host.lowercased(),
              ServerStore.fingerprint(of: trust) == pin
        else {
            completionHandler(.cancelAuthenticationChallenge, nil)
            return
        }
        completionHandler(.useCredential, URLCredential(trust: trust))
    }
}
