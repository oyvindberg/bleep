package build.bleep.intellij

import com.intellij.openapi.diagnostic.Logger
import com.intellij.openapi.project.Project
import com.intellij.openapi.startup.ProjectActivity

/**
 * Runs when a project is opened to detect bleep projects and track BSP status for the tool
 * window. Actually setting up BSP on first open is BleepUnlinkedProjectAware's job now, via the
 * platform's own unlinked-project flow - this used to also prompt the user to do that manually
 * with a notification, which is now redundant with (and a confusing duplicate of) that flow.
 */
class BleepStartupActivity : ProjectActivity {
    private val LOG = Logger.getInstance(BleepStartupActivity::class.java)

    override suspend fun execute(project: Project) {
        val service = BleepService.getInstance(project)

        if (!service.isBleepProject) {
            LOG.debug("Not a bleep project: ${project.basePath}")
            return
        }

        // Initialize the BSP listener for this bleep project
        BleepBspListener.getInstance(project)

        LOG.info("Detected bleep project: ${project.basePath}")

        val config = service.bleepConfig
        if (config == null) {
            LOG.warn("Could not parse bleep.yaml")
            return
        }

        LOG.info("Bleep version: ${config.version}")

        val bspFile = project.basePath?.let { java.io.File(it, ".bsp/bleep.json") }
        service.bspStatus = if (bspFile?.exists() == true) {
            LOG.info("BSP already configured")
            BleepService.BspStatus.CONFIGURED
        } else {
            BleepService.BspStatus.NOT_CONFIGURED
        }
    }
}
