/// <reference path="./device.d.ts" />
import driver = require("dock:serial")

/** Open the operator's preferred printer or discover the first available port. */
async function printerOpen(serial = driver.ports.at(0)): Promise<DockDevice.Printer> {
    if (serial === undefined) throw new Error("No printer connected")
    return driver.connect(serial)
}

export = printerOpen
