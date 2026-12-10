package build.bleep.intellij

import com.intellij.openapi.Disposable
import com.intellij.openapi.diagnostic.Logger
import com.intellij.openapi.externalSystem.autolink.ExternalSystemProjectLinkListener
import com.intellij.openapi.externalSystem.autolink.ExternalSystemUnlinkedProjectAware
import com.intellij.openapi.externalSystem.model.ProjectSystemId
import com.intellij.openapi.project.Project
import com.intellij.openapi.vfs.VirtualFile
import java.io.File

/**
 * Lets the platform's own "unlinked project" scanner (UnlinkedProjectStartupActivity) discover a
 * bleep.yaml on first open and auto-import it the same way Gradle/Maven/BSP itself do, instead of
 * relying on a notification the user has to click after the project has already opened bare.
 *
 * Without this, the first open of a bleep project goes through BleepProjectOpenProcessor's bare
 * ProjectManagerEx.openProject() call, which creates zero modules and never runs through the
 * platform's "link to an external system" pipeline. The Project View renders whatever that empty
 * state is and never recovers within the same session; only closing and reopening re-reads the
 * now-correct state that our own manual "Setup BSP" action eventually wrote to .idea. Implementing
 * this interface gives IntelliJ a sanctioned hook to detect and import synchronously on open,
 * matching how every other build tool integration behaves.
 */
class BleepUnlinkedProjectAware : ExternalSystemUnlinkedProjectAware {
    private val LOG = Logger.getInstance(BleepUnlinkedProjectAware::class.java)

    companion object {
        val SYSTEM_ID = ProjectSystemId("BLEEP", "Bleep")
    }

    override val systemId: ProjectSystemId = SYSTEM_ID

    override fun buildFileExtensions(): Array<String> = arrayOf("yaml")

    override fun isBuildFile(project: Project, buildFile: VirtualFile): Boolean =
        buildFile.name == "bleep.yaml"

    override fun isLinkedProject(project: Project, externalProjectPath: String): Boolean =
        File(externalProjectPath, ".bsp/bleep.json").exists()

    override fun getLinkedProjectsPaths(project: Project): Set<String> {
        val basePath = project.basePath ?: return emptySet()
        return if (File(basePath, ".bsp/bleep.json").exists()) setOf(basePath) else emptySet()
    }

    @Suppress("OVERRIDE_DEPRECATION")
    override fun linkAndLoadProject(project: Project, externalProjectPath: String) {
        LOG.info("Auto-linking bleep project at $externalProjectPath")
        BleepService.getInstance(project).setupIde { success, errorMessage ->
            if (!success) {
                LOG.warn("Automatic bleep setup-ide on project open failed: $errorMessage")
            }
        }
    }

    override suspend fun unlinkProject(project: Project, externalProjectPath: String) {
        File(externalProjectPath, ".bsp/bleep.json").delete()
    }

    override fun subscribe(project: Project, listener: ExternalSystemProjectLinkListener, parentDisposable: Disposable) {
        // Linking only ever happens through linkAndLoadProject/unlinkProject above; no other
        // component changes bleep's link state out from under us, so there's nothing to forward.
    }
}
