import SwiftUI
import UIKit

// Where the pairing URL goes in.
struct ConnectView: View {
    @EnvironmentObject var server: ServerStore
    @State private var text = ""
    @State private var invalid = false

    var body: some View {
        NavigationStack {
            Form {
                if let problem = server.problem {
                    Section {
                        Label(problem, systemImage: "exclamationmark.triangle")
                            .foregroundStyle(.orange)
                    }
                }
                Section {
                    TextField("http://my-mac.local:3367/?leksah-token=…", text: $text, axis: .vertical)
                        .textInputAutocapitalization(.never)
                        .autocorrectionDisabled()
                        .keyboardType(.URL)
                        .font(.system(.footnote, design: .monospaced))
                    Button("Paste") {
                        if let s = UIPasteboard.general.string { text = s }
                    }
                } header: {
                    Text("Pairing URL")
                } footer: {
                    Text("On the Mac running leksah, run `leksah-cmd remote enable` "
                         + "(or `leksah-cmd remote url` if it is already on), copy one "
                         + "of the URLs it prints and paste it here. The phone and the "
                         + "Mac must be on the same network.")
                }
                if invalid {
                    Text("That is not a leksah pairing URL: it needs a host and a leksah-token.")
                        .foregroundStyle(.red)
                }
                Section {
                    Button("Connect") {
                        if let url = ServerStore.parse(text) {
                            invalid = false
                            server.save(url)
                        } else {
                            invalid = true
                        }
                    }
                    .disabled(text.isEmpty)
                    if server.pairingURL != nil {
                        Button("Cancel") { server.showingConnect = false }
                    }
                }
            }
            .navigationTitle("Connect to leksah")
        }
        .onAppear {
            if text.isEmpty, let url = server.pairingURL { text = url.absoluteString }
        }
    }
}
