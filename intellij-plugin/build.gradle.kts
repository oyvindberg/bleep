import org.jetbrains.kotlin.gradle.dsl.JvmTarget

plugins {
    id("java")
    id("org.jetbrains.kotlin.jvm") version "2.4.20"
    id("org.jetbrains.intellij.platform") version "2.20.1"
}

group = providers.gradleProperty("pluginGroup").get()
version = providers.gradleProperty("pluginVersion").get()

repositories {
    mavenCentral()
    intellijPlatform {
        defaultRepositories()
    }
}

dependencies {
    intellijPlatform {
        intellijIdea(providers.gradleProperty("platformVersion"))
        bundledPlugins(providers.gradleProperty("platformBundledPlugins").map { it.split(',').map(String::trim).filter { it.isNotEmpty() } })
        // IntelliJ Platform 2026.3 split these out of the core classpath into opt-in content modules.
        bundledModules(listOf("intellij.platform.externalSystem", "intellij.platform.externalSystem.impl", "intellij.platform.debugger"))
        plugins(providers.gradleProperty("platformPlugins").map { it.split(',').map(String::trim).filter { it.isNotEmpty() } })
        pluginVerifier()
    }

    // YAML parsing
    implementation("org.yaml:snakeyaml:2.3")

    // JSON parsing for bleep extract-info output
    implementation("com.google.code.gson:gson:2.11.0")

    // For archive extraction
    implementation("org.apache.commons:commons-compress:1.27.1")

    // Note: Can optionally add bleep-model for fuller integration
    // implementation("build.bleep:bleep-model_3:0.0.12")

    testImplementation("junit:junit:4.13.2")
}

kotlin {
    jvmToolchain(providers.gradleProperty("javaVersion").get().toInt())
}

intellijPlatform {
    pluginConfiguration {
        name = providers.gradleProperty("pluginName")
        version = providers.gradleProperty("pluginVersion")

        changeNotes = """
            Initial release: bleep.yaml detection with automatic import on first open,
            a project selector and tool window for configuring BSP import, automatic
            bleep binary download, and JSON Schema support for bleep.yaml.
        """.trimIndent()

        ideaVersion {
            sinceBuild = "263"
            untilBuild = provider { null }
        }
    }

    signing {
        certificateChain = providers.environmentVariable("JETBRAINS_CERTIFICATE_CHAIN")
        privateKey = providers.environmentVariable("JETBRAINS_PRIVATE_KEY")
        password = providers.environmentVariable("JETBRAINS_PRIVATE_KEY_PASSWORD")
    }

    publishing {
        token = providers.environmentVariable("JETBRAINS_PUBLISH_TOKEN")
    }

    pluginVerification {
        ides {
            recommended()
        }
    }
}

tasks {
    wrapper {
        gradleVersion = "9.9.3"
    }

    compileKotlin {
        compilerOptions {
            jvmTarget.set(JvmTarget.JVM_25)
        }
    }

    compileJava {
        sourceCompatibility = "25"
        targetCompatibility = "25"
    }
}
