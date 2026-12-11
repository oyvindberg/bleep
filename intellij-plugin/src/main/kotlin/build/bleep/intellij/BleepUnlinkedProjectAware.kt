package build.bleep.intellij

import com.intellij.openapi.Disposable
import com.intellij.openapi.diagnostic.Logger
import com.intellij.openapi.externalSystem.autolink.ExternalSystemProjectLinkListener
import com.intellij.openapi.externalSystem.autolink.ExternalSystemUnlinkedProjectAware
import com.intellij.openapi.externalSystem.model.ProjectSystemId
import com.intellij.openapi.project.Project
import com.intellij.openapi.util.Disposer
import com.intellij.openapi.vfs.VirtualFile
import java.io.File
import java.util.concurrent.CopyOnWriteArrayList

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

    // One shared instance of this class serves every open project, so subscribers are tracked
    // per-project and only notified for the project they subscribed on.
    private data class Subscriber(val project: Project, val listener: ExternalSystemProjectLinkListener)
    private val subscribers = CopyOnWriteArrayList<Subscriber>()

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
            if (success) {
                // Tell the platform the project is now linked so it can dismiss the "unlinked
                // project" notification itself - without this, the notification can be left
                // showing even after we've already imported everything, and clicking it again
                // just redundantly re-runs the same setup.
                notify(project, externalProjectPath) { onProjectLinked(it) }
            } else {
                LOG.warn("Automatic bleep setup-ide on project open failed: $errorMessage")
            }
        }
    }

    override suspend fun unlinkProject(project: Project, externalProjectPath: String) {
        File(externalProjectPath, ".bsp/bleep.json").delete()
        notify(project, externalProjectPath) { onProjectUnlinked(it) }
    }

    override fun subscribe(project: Project, listener: ExternalSystemProjectLinkListener, parentDisposable: Disposable) {
        val subscriber = Subscriber(project, listener)
        subscribers.add(subscriber)
        Disposer.register(parentDisposable) { subscribers.remove(subscriber) }
    }

    private fun notify(project: Project, externalProjectPath: String, invoke: ExternalSystemProjectLinkListener.(String) -> Unit) {
        subscribers.filter { it.project == project }.forEach { it.listener.invoke(externalProjectPath) }
    }
}
