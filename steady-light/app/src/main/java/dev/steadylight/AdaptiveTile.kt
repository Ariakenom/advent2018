package dev.steadylight

import android.app.PendingIntent
import android.content.ComponentName
import android.content.Context
import android.content.Intent
import android.os.Build
import android.provider.Settings
import android.service.quicksettings.Tile
import android.service.quicksettings.TileService

class AdaptiveTile : TileService() {
    override fun onStartListening() = show()

    override fun onClick() {
        if (Prefs(this).enabled) {
            BrightnessService.turnOff(this)
        } else if (!Settings.System.canWrite(this)) {
            openApp()
        } else {
            try {
                BrightnessService.turnOn(this)
            } catch (_: IllegalStateException) {
                openApp()
            }
        }
        show()
    }

    private fun show() {
        qsTile?.apply {
            state = if (Prefs(this@AdaptiveTile).enabled) Tile.STATE_ACTIVE else Tile.STATE_INACTIVE
            updateTile()
        }
    }

    @Suppress("DEPRECATION", "StartActivityAndCollapseDeprecated")
    private fun openApp() {
        val intent = Intent(this, MainActivity::class.java).addFlags(Intent.FLAG_ACTIVITY_NEW_TASK)
        if (Build.VERSION.SDK_INT >= 34) {
            startActivityAndCollapse(PendingIntent.getActivity(this, 0, intent, PendingIntent.FLAG_IMMUTABLE))
        } else {
            startActivityAndCollapse(intent)
        }
    }

    companion object {
        fun refresh(context: Context) =
            requestListeningState(context, ComponentName(context, AdaptiveTile::class.java))
    }
}
