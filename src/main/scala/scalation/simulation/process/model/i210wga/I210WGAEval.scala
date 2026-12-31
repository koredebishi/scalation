//::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
/** @author  Bishi
 *  @version 2.0
 *  @date    Mon Dec 28 2026
 *  @see     LICENSE (MIT style license file).
 *
 *  @note    Evaluation runs for the I-210 W Glendora-Azusa micro, mixed and full-meso
 *           models.  Cloned from `I210WEval` (Pasadena): same steps and exports.  The
 *           validation report covers sensor1-10, each with its own lane count.
 */

package scalation
package simulation
package process
package model
package i210wga

import scalation.{banner, gauge}
import scalation.simulation.process.config.{DynamicsConfig, PeMSDataLoader}
import scalation.simulation.process.model.calroute101.{CalRouteReadings, SimulationReport}

//::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
/** Evaluation runs, written to log/simulation/i210wga/{micro, mixed, meso} (the folders must exist).
 *  > runMain scalation.simulation.process.model.i210wga.evalI210WGA
 *  > runMain scalation.simulation.process.model.i210wga.evalI210WGAWithMeso
 *  > runMain scalation.simulation.process.model.i210wga.evalI210WGAFullMeso
 */
@main def evalI210WGA (): Unit =
    evalI210WGARun ("I210WGA", "i210wga/micro", () => new I210WGA (animating = false))

@main def evalI210WGAWithMeso (): Unit =
    evalI210WGARun ("I210WGA_withMeso", "i210wga/mixed", () => new I210WGA_withMeso (animating = false))

@main def evalI210WGAFullMeso (): Unit =
    evalI210WGARun ("I210WGA_fullMeso", "i210wga/meso", () => new I210WGA_fullMeso (animating = false))

//::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
/** Build, run, report and export one Glendora-Azusa model.  The validation report
 *  covers sensor1-10, each with its own lane count (sensor10 has 5, the others 4).
 *  @param label      the model name for the banner
 *  @param folder     the existing sub-folder of log/simulation/ to write into
 *  @param makeModel  builds the model (construction is timed as setup)
 */
private def evalI210WGARun (label: String, folder: String, makeModel: () => Model & CalRouteReadings): Unit =
    banner (s"EVALUATION RUN - $label (Unoptimized), day ${I210WGAConfig.DEFAULT_DAY}")

    val dynamicsConfig = DynamicsConfig.idmDefault
    val defaultParams  = dynamicsConfig.cfParams.toVector
    println (s"Applying parameters: $defaultParams")
    Vehicle.setProps (Vehicle.setParams (defaultParams))

    var model: Model & CalRouteReadings = null
    val setupMs = gauge { model = makeModel () }                            // model construction

    println ("Running simulation...")
    val runMs = gauge { model.simulate (); model.waitFinished () }          // simulate + waitFinished

    val wallTime = f"setup ${setupMs / 1000}%.1f s   run ${runMs / 1000}%.1f s   total ${(setupMs + runMs) / 1000}%.1f s"
    println (s"[wall] $wallTime")

    val report = SimulationReport.fromJunctions (model.getJunctions, model.getPemsSensorIndices, model.getDemandConfig)
    println (s"Fitness value: ${report.fitness ()}")
    report.report ()
    val runPrefix = SimulationReport.exportRun (model, dynamicsConfig.toString, defaultParams, wallTime,
                                                Some (report.validate ()), folder)
    report.exportCSV (s"${runPrefix}_validation_data.csv")
    report.exportReport (s"${runPrefix}_validation_report.txt")
    exportI210WGARamps (model, s"${runPrefix}_ramp_report.txt")

    Model.shutdown ()
end evalI210WGARun

//::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
/** Ramp report of one Glendora-Azusa run, ramps in driving order.  On-ramps count
 *  where the ramp car joins the freeway (onR_merge); off-ramps at the exit
 *  (offR_sensor).  PeMS: the same ramp files the demand and the exit fractions use.
 *  @param model     the completed model
 *  @param filename  the output filename (relative to log/simulation/)
 */
private def exportI210WGARamps (model: Model & CalRouteReadings, filename: String): Unit =
    val dem    = model.getDemandConfig
    val dir    = I210WGAConfig.rampDir (dem.dataDir.split ('/').last)
    val on     = I210WGAConfig.onRampFiles
    val off    = I210WGAConfig.offRampFiles
    val labels = Array ("Grand off", "Grand NB on", "Grand SB on", "Citrus 2 off", "Citrus on", "Azusa NB off", "Azusa NB on")
    val recs   = Array ("offR_sensor1", "onR_merge1", "onR_merge2", "offR_sensor2", "onR_merge3", "offR_sensor3", "onR_merge4")
    val files  = Array (off(0), on(0), on(1), off(1), on(2), off(2), on(3))
    val onRamp = Array (false, true, true, false, true, false, true)
    val pems   = files.map (f => PeMSDataLoader.loadRampSensor (s"$dir/$f", dem.window).col(0))
    SimulationReport.exportRampReport (model, labels, recs, pems, onRamp, filename)
end exportI210WGARamps
