plugins {
    id("com.android.application")
    id("org.jetbrains.kotlin.android")
}

android {
    namespace = "org.leksah.remote"
    compileSdk = 35
    // The build-tools shell.nix provides (the SDK in the nix store is read-only).
    buildToolsVersion = "35.0.0"

    defaultConfig {
        applicationId = "org.leksah.remote"
        minSdk = 26
        targetSdk = 35
        versionCode = 1
        versionName = "0.1"
    }

    compileOptions {
        sourceCompatibility = JavaVersion.VERSION_17
        targetCompatibility = JavaVersion.VERSION_17
    }
    kotlinOptions { jvmTarget = "17" }
    // BuildConfig.VERSION_NAME goes in the user agent (MainActivity).
    buildFeatures { buildConfig = true }
}

dependencies {
    // Scan QR Code: Google's code scanner, from Play services.  It needs no
    // camera permission; the app gets only the code's text.
    implementation("com.google.android.gms:play-services-code-scanner:16.1.0")
}
