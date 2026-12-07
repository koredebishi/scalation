//::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
/** @author  Bishi
 *  @version 2.0
 *  @date    Sun Nov 15 2026
 *  @see     LICENSE (MIT style license file).
 *
 *  @note    Evaluation runs for the I-210 W Pasadena models (micro, mixed, full meso).
 *           One run each on the calibration day, same steps and exports as
 *           `evalRun` in CalibrationFramework and `evalRedwoodRun` in RedwoodEval.
 *           For debugging a model change: run one eval, paste its run id into
 *           `I210WRuns` (I210WSideBySide.scala), plot, change the model, repeat.
 *           The 10-replication results for the paper come from `repsI210W`.
 */

package scalation
package simulation
package process
package model
package i210w

import scalation.{banner, gauge}
import scalation.simulation.process.config.{DynamicsConfig, PeMSDataLoader}
import scalation.simulation.process.model.calroute101.{CalRouteReadings, SimulationReport}

//::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
/** Evaluation runs, written to log/simulation/i210w/{micro, mixed, meso}.
 *  Day is `I210WConfig.DEFAULT_DAY` (the calibration day), no argument needed.
 *  > runMain scalation.simulation.process.model.i210w.evalI210W
 *  > runMain scalation.simulation.process.model.i210w.evalI210WWithMeso
 *  > runMain scalation.simulation.process.model.i210w.evalI210WFullMeso
 */
@main def evalI210W (): Unit =
    evalI210WRun ("I210W", "i210w/micro", () => new I210W (animating = false))

@main def evalI210WWithMeso (): Unit =
    evalI210WRun ("I210W_withMeso", "i210w/mixed", () => new I210W_withMeso (animating = false))

@main def evalI210WFullMeso (): Unit =
    evalI210WRun ("I210W_fullMeso", "i210w/meso", () => new I210W_fullMeso (animating = false))

//::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
/** Build, run, report and export one Pasadena model.
 *  @param label      the model name for the banner
 *  @param folder     the existing sub-folder of log/simulation/ to write into
 *  @param makeModel  builds the model (construction is timed as setup)
 */
private def evalI210WRun (label: String, folder: String, makeModel: () => Model & CalRouteReadings): Unit =
    banner (s"EVALUATION RUN - $label (Unoptimized), day ${I210WConfig.DEFAULT_DAY}")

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
    exportI210WRamps (model, s"${runPrefix}_ramp_report.txt")

    Model.shutdown ()
end evalI210WRun

//::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
/** Ramp report of one Pasadena run, ramps in driving order.  On-ramps count where
 *  the ramp car joins the freeway (onR_merge), so a car queued on the ramp counts
 *  late; off-ramps count at the exit (offR_sensor).  PeMS: the same ramp files the
 *  demand (on) and the exit fractions (off) use.
 *  @param model     the completed model
 *  @param filename  the output filename (relative to log/simulation/)
 */
private def exportI210WRamps (model: Model & CalRouteReadings, filename: String): Unit =
    val dem    = model.getDemandConfig
    val dir    = I210WConfig.rampDir (dem.dataDir.split ('/').last)
    val labels = Array ("Sierra Madre off", "Sierra Madre on", "San Gabriel off", "San Gabriel on", "Altadena on", "Allen off")
    val recs   = Array ("offR_sensor1", "onR_merge1", "offR_sensor2", "onR_merge2", "onR_merge3", "offR_sensor3")
    val files  = Array (I210WConfig.offRampFiles(0), I210WConfig.onRampFiles(0), I210WConfig.offRampFiles(1),
                        I210WConfig.onRampFiles(1), I210WConfig.onRampFiles(2), I210WConfig.offRampFiles(2))
    val onRamp = Array (false, true, false, true, true, false)
    val pems   = files.map (f => PeMSDataLoader.loadRampSensor (s"$dir/$f", dem.window).col(0))
    SimulationReport.exportRampReport (model, labels, recs, pems, onRamp, filename)
end exportI210WRamps
