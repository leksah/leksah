import SwiftUI

// Leksah for iOS: a remote client for the leksah IDE running on your Mac.
//
// leksah's UI is a web page served by leksah itself, so this app is a full
// screen WKWebView pointed at it.  Nothing of the IDE runs on the phone: the
// builds, terminals, language servers and agents all stay on the Mac.
//
// Pairing: leksah's Workspace ▸ Pair a Phone… shows a QR code holding a
// one-time code (org.leksah.remote://…), which the app trades for the
// remote-access token over the pinned connection (ServerStore.accept).  Or
// paste the https URL `leksah-cmd remote url` prints.  The app keeps the
// https URL in the Keychain and opens it on every launch; leksah exchanges
// the token for a cookie and redirects to the IDE.
@main
struct LeksahApp: App {
    @StateObject private var server = ServerStore()

    var body: some Scene {
        WindowGroup {
            RootView()
                .environmentObject(server)
                .preferredColorScheme(.dark)
                // A pairing link from the Camera app (org.leksah.remote://…),
                // or from anywhere else: confirmed before it re-pairs
                // (ServerStore.acceptExternal).
                .onOpenURL { url in
                    if !server.acceptExternal(url.absoluteString) {
                        server.askAgain(because: "That is not a leksah pairing code.")
                    }
                }
                .alert(server.pendingLink.map { "Pair with \($0.host)?" } ?? "",
                       isPresented: Binding(get: { server.pendingLink != nil },
                                            set: { if !$0 { server.pendingLink = nil } }),
                       presenting: server.pendingLink) { _ in
                    Button("Pair") { server.confirmPending() }
                    Button("Cancel", role: .cancel) { server.cancelPending() }
                } message: { link in
                    Text((server.pairingURL?.host.map {
                            "This phone is paired with the leksah at \($0). Pair it with the leksah at \(link.host) instead?"
                          } ?? "Connect this phone to the leksah at \(link.host)?")
                         + "\n\nOnly do this if you have just scanned the code leksah showed on your own "
                         + "computer (Workspace ▸ Pair a Phone…). The leksah you pair with sees everything "
                         + "you type here.")
                }
        }
    }
}

struct RootView: View {
    @EnvironmentObject var server: ServerStore

    var body: some View {
        if server.redeeming {
            // Trading a scanned pairing code for the token (ServerStore).
            StatusView(title: "Pairing with \(server.redeemingHost ?? "leksah")…",
                       detail: "Checking leksah's certificate and exchanging the one-time code.")
        } else if let url = server.pairingURL, !server.showingConnect {
            RemoteView(url: url)
                .id(url)
                .ignoresSafeArea(.container, edges: .bottom)
                .background(Color(red: 0.12, green: 0.12, blue: 0.13))
        } else {
            ConnectView()
        }
    }
}

// A spinner and what is happening, on leksah's background colour.
struct StatusView: View {
    let title: String
    let detail: String

    var body: some View {
        VStack(spacing: 14) {
            ProgressView().controlSize(.large)
            Text(title).font(.headline)
            Text(detail).font(.footnote).foregroundStyle(.secondary)
                .multilineTextAlignment(.center)
        }
        .padding(32)
        .frame(maxWidth: .infinity, maxHeight: .infinity)
        .background(Color(red: 0.12, green: 0.12, blue: 0.13))
    }
}
