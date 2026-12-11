package build.bleep.intellij

import com.intellij.ide.impl.OpenProjectTask
import com.intellij.openapi.diagnostic.Logger
import com.intellij.openapi.project.Project
import com.intellij.openapi.project.ex.ProjectManagerEx
import com.intellij.openapi.vfs.VirtualFile
import com.intellij.projectImport.ProjectOpenProcessor
import java.io.File
import javax.swing.Icon
import java.nio.file.Path

/**
 * Detects bleep projects when opening directories containing bleep.yaml
 */
class BleepProjectOpenProcessor : ProjectOpenProcessor() {
    private val LOG = Logger.getInstance(BleepProjectOpenProcessor::class.java)

    override val name: String = "Bleep"

    override fun getIcon(file: VirtualFile): Icon? = BleepIcons.BLEEP

    override fun canOpenProject(file: VirtualFile): Boolean {
        if (!file.isDirectory) return false
        val bleepYaml = file.findChild("bleep.yaml")
        val result = bleepYaml != null && bleepYaml.exists()
        if (result) {
            LOG.info("Detected bleep project at ${file.path}")
        }
        return result
    }

    @Suppress("OVERRIDE_DEPRECATION")
    override fun doOpenProject(
        virtualFile: VirtualFile,
        projectToClose: Project?,
        forceOpenInNewFrame: Boolean
    ): Project? {
        LOG.info("Opening bleep project at ${virtualFile.path}")

        // Do this before the project opens at all, not inside bleep setup-ide (which only runs
        // later, once the user acts on a notification). By then the platform's own background
        // "unlinked project" scanners (sbt's in particular) have already looked at the directory
        // and queued their own suggestion against files that then vanish out from under them -
        // producing a stuck, never-finishing resolve instead of a clean "nothing to see here".
        // Doing it here, synchronously, beats every one of those scanners to the directory.
        moveAsideConflictingBuildFiles(File(virtualFile.path))

        // No .idea yet means this directory has never been opened as an IntelliJ project before.
        // Flagging it as new matches what the platform's own generic folder-opener does, which is
        // what lets UnlinkedProjectStartupActivity recognize and auto-import it on this same open
        // instead of only after a later restart.
        val isNewProject = virtualFile.findChild(".idea")?.exists() != true

        val projectPath = Path.of(virtualFile.path)
        val options = OpenProjectTask {
            this.forceOpenInNewFrame = forceOpenInNewFrame
            this.projectToClose = projectToClose
            this.isNewProject = isNewProject
        }

        val project = ProjectManagerEx.getInstanceEx().openProject(projectPath, options)

        if (project != null) {
            LOG.info("Bleep project opened successfully: ${project.name}")
        } else {
            LOG.warn("Failed to open bleep project at ${virtualFile.path}")
        }

        return project
    }

    /**
     * Mirrors bleep-cli's own conflict avoidance (bleep-cli/src/scala/bleep/commands/SetupIde.scala:
     * ".bloop"/"build.sbt"/"project" cause IntelliJ/Metals to always pick sbt BSP import over
     * bleep's). Keep the file list in sync with that command if it ever changes.
     */
    private fun moveAsideConflictingBuildFiles(projectDir: File) {
        val conflicts = listOf(".bloop", "build.sbt", "project")
            .map { File(projectDir, it) }
            .filter { it.exists() }
        if (conflicts.isEmpty()) return

        var n = 0
        while (File(projectDir, "bleep-moved-files-$n").exists()) n++
        val target = File(projectDir, "bleep-moved-files-$n")
        target.mkdirs()
        conflicts.forEach { it.renameTo(File(target, it.name)) }
        LOG.info("Moved ${conflicts.joinToString(", ") { it.name }} into ${target.name} to avoid IDE picking wrong build tool when opening")
    }
}
