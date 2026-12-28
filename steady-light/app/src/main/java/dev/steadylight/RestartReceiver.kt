package dev.steadylight

import android.content.BroadcastReceiver
import android.content.Context
import android.content.Intent

/** Resumes after a reboot or an app update, both of which stop the service. */
class RestartReceiver : BroadcastReceiver() {
    override fun onReceive(context: Context, intent: Intent) {
        if (Prefs(context).enabled) BrightnessService.turnOn(context)
    }
}
