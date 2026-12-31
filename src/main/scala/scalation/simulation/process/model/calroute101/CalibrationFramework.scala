//::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
/** @author  Bishi
 *  @version 2.0
 *  @date    Mon Feb 03 2026
 *  @see     LICENSE (MIT style license file).
 *
 *  @note    Calibration Framework for Traffic Simulation Models
 *           Provides trait-based interface and optimization wrapper for model calibration
 */

package scalation
package simulation
package process
package model
package calroute101

import scalation.{banner, gauge, EasyWriter}
import scalation.simulation.process.{Model, Vehicle}
import scalation.mathstat.{FunctionV2S, VectorD}
import scalation.simulation.process.config.{CarFollowingModel, CFParams, DynamicsConfig, ODESolverType, PeMSDemand}
import scalation.simulation.process.model.calrouteMix101.CalRouteMix101_3
import scalation.simulation.process.model.i210wga.{I210WGA, I210WGA_fullMeso}
import scalation.simulation.process.model.redwood101.{RedwoodCreek101, RedwoodCreek101_fullMeso}

//::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
/** Trait for simulation models that can be calibrated through optimization.
 *  Models implementing this trait can be used with the CalibrationFramework.
 *  
 *  The calibration process follows the pattern:
 *    1. Apply parameters to model configuration (applyParameters)
 *    2. Run the simulation (runSimulation)
 *    3. Compute fitness metric (computeFitness)
 *  
 *  Example usage with CalRoute101_3:
 *    {{{
 *    class CalibrateCalRoute101_3(demand: PeMSDemand) extends CalibratableModel:
 *        private var model: CalRoute101_3 = null
 *        
 *        def applyParameters(params: VectorD): Unit =
 *            Vehicle.setProps(Vehicle.setParams(params))
 *            model = new CalRoute101_3(demand)
 *        end applyParameters
 *        
 *        def runSimulation(): Unit = model.simulate()
 *        
 *        def computeFitness(): Double =
 *            val report = SimulationReport(model.getFlowData(), model.getSpeedData(), demand)
 *            report.fitness()
 *        end computeFitness
 *    end CalibrateCalRoute101_3
 *    }}}
 */
trait CalibratableModel:

    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
    /** Apply the given parameter vector to configure the model before simulation.
     *  This method sets up model-specific state (e.g., vehicle properties, arrival rates).
     *  
     *  @param params  the parameter vector to apply (e.g., [s, amax, bmax, T, τ] for IDM)
     */
    def applyParameters(params: VectorD): Unit

    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
    /** Run the simulation model with the currently applied parameters.
     *  This executes the full simulation and collects necessary statistics.
     */
    def runSimulation(): Unit

    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
    /** Compute the fitness metric for the completed simulation run.
     *  Lower values indicate better fit to observed data (e.g., SMAPE, RMSE, NRMSE).
     *  
     *  @return the fitness value (objective function output) - lower is better
     */
    def computeFitness(): Double

end CalibratableModel


//::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
/** Readings a calibration adapter takes from a CalRoute101_3 model variant. */
trait CalRouteReadings extends Model:
    def getJunctions: Array [Junction]
    def getPemsSensorIndices: Array [Int]
    def getDemandConfig: PeMSDemand
    def getDynamicsConfig: DynamicsConfig

    /** Called after each replication, before `Model` resets statistics and recorders.
     *  Set by a replication runner (`ReplicationRun`); does nothing by default.
     */
    var onReplication: (Int, Double) => Unit = (_, _) => ()

    override protected def replicationCompleted (rep: Int, computationTimeMs: Double): Unit =
        onReplication (rep, computationTimeMs)
    end replicationCompleted
end CalRouteReadings


//::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
/** General-purpose optimization framework for calibrating simulation models.
 *  This class uses trait-based dependency injection to work with any CalibratableModel,
 *  making it reusable across different traffic simulation scenarios and corridors.
 *  
 *  The optimization process:
 *    1. Objective function receives parameter vector θ
 *    2. Applies parameters to the calibratable model
 *    3. Runs simulation
 *    4. Computes and returns fitness metric
 *  
 *  Usage with optimization algorithms:
 *    {{{
 *    // 1. Create model adapter
 *    val modelAdapter = new CalibrateCalRoute101_3(demand)
 *    val optimizer = new ModelOptimizer(modelAdapter)
 *    
 *    // 2. Use with any optimizer from scalation.optimization
 *    val params = VectorD(5.0, 4.0, -2.0, 3.0, 0.5)  // [s, amax, bmax, T, τ]
 *    
 *    // SPSA
 *    val spsaOpt = new SPSA(optimizer.func, maxIter = 100)
 *    val result = spsaOpt.solve(params)
 *    
 *    // Nelder-Mead
 *    val nmOpt = new NelderMeadSimplex2(optimizer.func, params.dim)
 *    val result = nmOpt.solve(params)
 *    
 *    // Genetic Algorithm
 *    val gaOpt = new GeneticAlgorithm(optimizer.func, randVars)
 *    val result = gaOpt.solve2()
 *    }}}
 *  
 *  @param model  a CalibratableModel instance (implements the trait)
 */
class ModelOptimizer(model: CalibratableModel):
    
    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
    /** Objective function for optimization: y = f(θ) + ε
     *  Evaluates model fitness for given parameter vector.
     *  
     *  @param params  parameter vector θ (e.g., [s, amax, bmax, T, τ] for IDM vehicle model)
     *  @return        fitness metric value (lower is better)
     */
    def objFunc(params: VectorD): Double =
        println(s"[ModelOptimizer] Evaluating parameters: $params")
        
        val (fitness, elapsed) = timed {
            // Step 1: Configure model with parameters
            model.applyParameters(params)

            // Step 2: Execute simulation
            model.runSimulation()

            // Step 3: Compute fitness metric
            model.computeFitness()
        }

        println(f"[ModelOptimizer] Fitness: $fitness%.4f | Elapsed: ${elapsed / 1000.0}%.2f sec")
        fitness  // return fitness (objective to minimize)
        
    end objFunc

    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
    /** Function wrapper for optimizer compatibility (FunctionV2S interface).
     *  This allows the optimizer to be used with any scalation optimization algorithm
     *  that expects a VectorD => Double function.
     */
    val func: FunctionV2S = (params: VectorD) => objFunc(params)

end ModelOptimizer


//::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
/** Common parameter bounds and defaults for traffic simulation calibration.
 *  Based on IDM literature (Treiber & Kesting, 2013) and empirical validation.
 */
object CalibrationDefaults:
    
    // IDM parameter order: [s, amax, bmax, T, τ]
    // Literature defaults: s₀=2m, a=1.0m/s², b=1.5m/s², T=1.5s, τ=0.6s
    
    /** Literature-standard starting point for IDM parameters */
    val literatureParams: VectorD = VectorD(2.0, 1.0, -1.5, 1.5, 0.6)
    
    /** Starting point: the values every current run uses (`Vehicle.def_prop`, `CFParams.idmDefault`) */
    val empiricalParams: VectorD = VectorD(2.0, 4.0, -2.0, 1.0, 0.5)

    // Bounds set Dec 2026 for the PADS calibration (micro: s₀, a, b, T; meso: s₀, T).
    //
    //   s₀ (min gap):      1.0 - 4.0 m    (published 1.44-2.0: Treiber et al. 2000; Treiber & Kesting 2014)
    //   amax (max accel):  3.0 - 4.5 m/s² (a sweep, runASweep: a in 3-4 moves station fitness < 1%;
    //                                      a = 2.0 on I-210 GA jumps fitness 8% and triples run time.
    //                                      Published 0.73-1.46 lie below this box: a model limitation, stated)
    //   bmax (decel):     -3.0 - -0.5 m/s² (published 0.63-3.0)
    //   T (headway):       0.8 - 2.0 s    (published 1.2-1.8; current 1.0)
    //   τ:                 fixed at 0.5 s (it is the integration step `dt`, Dynamics.scala, not a driver parameter)
    //
    // Previous bounds (Feb 2026, excluded the s₀ = 2 every run uses):
    // val lowerBounds: VectorD = VectorD(3.0, 1.0, -3.5, 0.8, 0.3)
    // val upperBounds: VectorD = VectorD(7.0, 5.0, -0.8, 4.0, 1.2)

    /** Parameter lower bounds [s₀, amax, bmax, T, τ] */
    val lowerBounds: VectorD = VectorD(1.0, 3.0, -3.0, 0.8, 0.5)

    /** Parameter upper bounds [s₀, amax, bmax, T, τ] */
    val upperBounds: VectorD = VectorD(4.0, 4.5, -0.5, 2.0, 0.5)

    // Previous wide bounds (kept for reference, DO NOT reuse - caused flow degradation):
    // val lowerBounds: VectorD = VectorD(1.0, 0.8, -4.0, 0.8, 0.2)
    // val upperBounds: VectorD = VectorD(8.0, 6.0, -0.5, 5.0, 2.0)
    
    /** Parameter names for reporting */
    val paramNames: Array[String] = Array("s₀ (m)", "a (m/s²)", "b (m/s²)", "T (s)", "τ (s)")
    
    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
    /** Create a bounded objective function that clamps parameters to valid ranges.
     *  Prevents optimizer from exploring physically meaningless parameter space.
     *  
     *  @param func   the original objective function
     *  @param lower  lower bounds for each parameter
     *  @param upper  upper bounds for each parameter
     *  @return       bounded objective function
     */
    def boundedObjective(func: VectorD => Double, 
                        lower: VectorD = lowerBounds, 
                        upper: VectorD = upperBounds): VectorD => Double =
        (params: VectorD) =>
            val clamped = VectorD(for i <- params.indices yield 
                math.max(lower(i), math.min(upper(i), params(i))))
            func(clamped)

    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
    /** Clamp a parameter vector to [lowerBounds, upperBounds] per element.
     *  Used by GA wrapper to intercept mutated/crossed params before simulation.
     *  @param params  raw parameter vector (may be out of bounds after mutation)
     *  @return        clamped parameter vector guaranteed within physical bounds
     */
    def clamp(params: VectorD,
              lower: VectorD = lowerBounds,
              upper: VectorD = upperBounds): VectorD =
        VectorD(for i <- params.indices yield math.max(lower(i), math.min(upper(i), params(i))))

    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
    /** Meso box: meso uses only s₀ and T (IdmFlux equilibrium), so amax, bmax and τ are
     *  fixed at the start values (lower = upper) and only s₀ and T are searched.
     */
    val mesoLowerBounds: VectorD = VectorD(lowerBounds(0), empiricalParams(1), empiricalParams(2), lowerBounds(3), empiricalParams(4))
    val mesoUpperBounds: VectorD = VectorD(upperBounds(0), empiricalParams(1), empiricalParams(2), upperBounds(3), empiricalParams(4))

    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
    /** Indices of the searched parameters (upper > lower); the others stay fixed at
     *  their bound (micro: τ, the integration step).
     *  @param lower  the lower bounds
     *  @param upper  the upper bounds
     */
    def freeIdx (lower: VectorD = lowerBounds, upper: VectorD = upperBounds): Array [Int] =
        lower.indices.filter (i => upper(i) > lower(i)).toArray

    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
    /** Real parameter vector [s₀, amax, bmax, T, τ] from a point u in [0, 1]^(free parameters):
     *  x_i = lower_i + u_j * (upper_i - lower_i), u_j clamped to [0, 1]; fixed parameters at their bound.
     *  @param u      the scaled free parameters
     *  @param lower  the lower bounds
     *  @param upper  the upper bounds
     */
    def toReal (u: VectorD, lower: VectorD = lowerBounds, upper: VectorD = upperBounds): VectorD =
        val x = lower.copy
        for (i, j) <- freeIdx (lower, upper).zipWithIndex do
            val uj = math.max (0.0, math.min (1.0, u(j)))
            x(i) = lower(i) + uj * (upper(i) - lower(i))
        x
    end toReal

    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
    /** Scaled free parameters u in [0, 1]^(free parameters) of a real parameter vector x.
     *  @param x      the real parameters [s₀, amax, bmax, T, τ]
     *  @param lower  the lower bounds
     *  @param upper  the upper bounds
     */
    def toUnit (x: VectorD, lower: VectorD = lowerBounds, upper: VectorD = upperBounds): VectorD =
        VectorD (freeIdx (lower, upper).map (i => (x(i) - lower(i)) / (upper(i) - lower(i))))

    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
    /** The objective on scaled free parameters: maps u back to real values, then runs `func`.
     *  @param func   the objective in real parameter units
     *  @param lower  the lower bounds
     *  @param upper  the upper bounds
     */
    def unitObjective (func: FunctionV2S, lower: VectorD = lowerBounds, upper: VectorD = upperBounds): FunctionV2S =
        (u: VectorD) => func (toReal (u, lower, upper))

end CalibrationDefaults


//::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
//  CALIBRATION ADAPTER FOR CalRoute101_3
//::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::

//::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
/** The `CalRouteVariant` enum selects which CalRoute101_3 model a calibration
 *  adapter builds: pure micro, mixed micro/meso, full meso, or mixed on the OSM builder.
 */
enum CalRouteVariant:
    case Micro, Mixed, FullMeso, OsmMix
end CalRouteVariant

//::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
/** Calibration adapter for any corridor model that provides `CalRouteReadings`.
 *  Each `applyParameters` sets the IDM parameters, then builds a fresh model.
 *  @param build  builds one model (e.g. () => new RedwoodCreek101 (animating = false))
 */
class CalibrateCorridor (build: () => Model & CalRouteReadings) extends CalibratableModel:

    private var model: Model & CalRouteReadings = null
    private var hasRun = false

    def applyParameters(params: VectorD): Unit =
        Vehicle.setProps(Vehicle.setParams(params))
        model = build ()
        hasRun = false
    end applyParameters
    
    def runSimulation(): Unit =
        require (model != null && !hasRun, "apply parameters before each simulation run")
        hasRun = true
        model.simulate()
        model.waitFinished()
    end runSimulation
    
    def computeFitness(): Double = getReport().fitness()

    /** Get the simulation report for detailed output/export */
    def getReport(): SimulationReport =
        require (hasRun, "run the simulation before generating a report")
        SimulationReport.fromJunctions(
            model.getJunctions,
            model.getPemsSensorIndices,
            model.getDemandConfig
        )
    end getReport

    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
    /** Return the completed model for run-accounting export. */
    def getModel: Model =
        require (model != null, "apply parameters before requesting the model")
        require (hasRun, "run the simulation before requesting the model")
        model
    end getModel

    /** Get the car-following model name (idm, gipps, krause) */
    def getModelName(): String =
        model.getDynamicsConfig.carFollowing.toString.toLowerCase
    end getModelName

    /** Shutdown the model */
    def shutDown(): Unit = Model.shutdown()

end CalibrateCorridor

//::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
/** Calibration adapter for the CalRoute101_3 (Donald Doyle) model variants.
 *  @param animating  whether to animate
 *  @param variant    which model to build: CalRoute101_3 (Micro), CalRoute101_3_withMeso (Mixed),
 *                    CalRoute101_3_fullMeso (FullMeso) or CalRouteMix101_3 (OsmMix)
 */
class CalibrateCalRoute101_3 (animating: Boolean = false, variant: CalRouteVariant = CalRouteVariant.Micro)
      extends CalibrateCorridor (() => variant match
          case CalRouteVariant.Micro    => new CalRoute101_3 (animating = animating)
          case CalRouteVariant.Mixed    => new CalRoute101_3_withMeso (animating = animating)
          case CalRouteVariant.FullMeso => new CalRoute101_3_fullMeso (animating = animating)
          case CalRouteVariant.OsmMix   => new CalRouteMix101_3 (animating = animating, autoRun = false))
end CalibrateCalRoute101_3


@main def eval (): Unit         = evalRun (CalRouteVariant.Micro)      // micro
@main def evalWithMeso (): Unit = evalRun (CalRouteVariant.Mixed)      // mixed micro/meso
@main def evalFullMeso (): Unit = evalRun (CalRouteVariant.FullMeso)   // full meso
@main def evalOsmMix (): Unit   = evalRun (CalRouteVariant.OsmMix)     // mixed micro/meso on the OSM builder

private def evalRun (variant: CalRouteVariant): Unit =
    val modelLabel = variant match
        case CalRouteVariant.Micro    => "CalRoute101_3"
        case CalRouteVariant.Mixed    => "CalRoute101_3_withMeso"
        case CalRouteVariant.FullMeso => "CalRoute101_3_fullMeso"
        case CalRouteVariant.OsmMix   => "CalRouteMix101_3"
    val folder = variant match                                              // existing log/simulation/ sub-folder
        case CalRouteVariant.Micro    => "donalddoyle/micro"
        case CalRouteVariant.Mixed    => "donalddoyle/mixed"
        case CalRouteVariant.FullMeso => "donalddoyle/meso"
        case CalRouteVariant.OsmMix   => "donalddoyle/osmMix"
    banner (s"EVALUATION RUN - $modelLabel (Unoptimized)")

    // Get the dynamics config to determine which model and its default params
    val builder = TrafficModelBuilder.US101_DonaldDoyle_PeMS()
    val dynamicsConfig = builder.getDynamics
    val modelName = dynamicsConfig.carFollowing.toString.toLowerCase
    
    // Use model-appropriate default parameters from DynamicsConfig
    val defaultParams = dynamicsConfig.cfParams.toVector
    println (s"Model: $modelName")
    println (s"Using model-specific parameters: $defaultParams")
    
    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
    /** Create CalRoute101_3 model adapter (implements CalibratableModel trait) */
    val modelAdapter = new CalibrateCalRoute101_3 (variant = variant)

    println (s"Applying parameters: $defaultParams")
    val setupMs = gauge { modelAdapter.applyParameters(defaultParams) }     // model construction

    println ("Running simulation...")
    val runMs = gauge { modelAdapter.runSimulation() }                      // simulate + waitFinished

    val wallTime = f"setup ${setupMs / 1000}%.1f s   run ${runMs / 1000}%.1f s   total ${(setupMs + runMs) / 1000}%.1f s"
    println (s"[wall] $wallTime")

    println ("Computing fitness...")
    val fitness = modelAdapter.computeFitness()
    println (s"Fitness value: $fitness")


    // Get report and export CSV and TXT (like old unoptimized run)
    println (s"\nGenerating report and exporting files for model: $modelName...")
    val report = modelAdapter.getReport()
    report.report()
    val runPrefix = SimulationReport.exportRun (modelAdapter.getModel, dynamicsConfig.toString, defaultParams, wallTime,
                                                Some (report.validate ()), folder)
    report.exportCSV(s"${runPrefix}_validation_data.csv")
    report.exportReport(s"${runPrefix}_validation_report.txt")

    println (s"\nThe fitness value is: $fitness")
    modelAdapter.shutDown()

end evalRun

//::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
/** One-at-a-time sweep of the IDM maximum acceleration `a` on the three micro
 *  corridors, to see whether the station-level fitness responds to `a` at all.
 *  The other IDM parameters stay at `CFParams.idmDefault`.  Every model starts its
 *  random streams from the fixed seed table, so two points differ only in `a`
 *  (plus, on corridors with off-ramps, exit draws that follow the order cars arrive).
 *  Today's `a` runs twice as a repeat check.  `a` steps downward and every corridor
 *  runs at one `a` before the next: low `a` runs far longer (a = 0.5 on Donald Doyle
 *  did not finish in 26 min), so the slow points come last.  One row per run goes to
 *  log/simulation/a_sweep.csv, flushed after each run so a cut-short sweep keeps its rows.
 *  > runMain scalation.simulation.process.model.calroute101.runASweep
 */
@main def runASweep (): Unit =
    val aToday  = CFParams.idmDefault.amax
    val aValues = Array (aToday, aToday, 3.0, 2.5, 2.0, 1.5, 1.0, 0.75, 0.5)
    val corridors: List [(String, () => Model & CalRouteReadings)] = List (
        ("donalddoyle", () => new CalRoute101_3 (animating = false)),
        ("i210wga",     () => new I210WGA (animating = false)),
        ("redwood",     () => new RedwoodCreek101 (animating = false)))
    val base   = CFParams.idmDefault.toVector                              // [s0, amax, bmax, T, tau]
    val aIndex = 1

    val out = new EasyWriter ("simulation", "a_sweep.csv")
    out.println ("corridor,a,fitness,flowNRMSE,speedNRMSE,runSec")
    out.flush ()

    for a <- aValues; (corridor, makeModel) <- corridors do
        val params = base.copy
        params(aIndex) = a
        Vehicle.setProps (Vehicle.setParams (params))

        var model: Model & CalRouteReadings = null
        val runMs = gauge { model = makeModel (); model.simulate (); model.waitFinished () }

        val report = SimulationReport.fromJunctions (model.getJunctions, model.getPemsSensorIndices, model.getDemandConfig)
        val vr     = report.validate ()
        val row    = f"$corridor,$a%.2f,${vr.fitness}%.5f,${vr.avgFlowNRMSE}%.5f,${vr.avgSpeedNRMSE}%.5f,${runMs / 1000}%.1f"
        println (s"[a sweep] $row")
        out.println (row)
        out.flush ()
    end for

    out.close ()
    Model.shutdown ()
end runASweep

//::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
//  OPTIMIZER RUNNERS - Live implementations for CalRoute101_3
//::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::

import scalation.optimization.{SPSA, SPSA_Mo, NelderMeadSimplex2, DifferentialEvolution, GeneticAlgorithm, GSRS_TTS}
import scalation.random.{Bernoulli, Uniform, Variate}

// SPSA gains in scaled units (each free parameter's range = 1)
private val SPSA_C            = 0.05    // perturbation c: 5% of each range.  ASSUMPTION: the score has no random
                                        // noise (Spall's c = noise sd) but moves in small jumps as event order
                                        // shifts (runASweep), so c must see past them and stay inside the box
private val SPSA_STEP         = 0.05    // desired first move: 5% of each range (Spall's "initial desired magnitude")
private val SPSA_GAIN_SAMPLES = 2       // gradient estimates at the start that set a (2 runs each)
private val SPSA_GAIN_STREAM  = 1       // random stream of the gain-selection directions (SPSA.solve uses 0)

//::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
/** Run SPSA on the free calibration parameters scaled to [0, 1], with Spall's gains.
 *  Scaling: the parameters have very different ranges, and Spall (1998, APL Tech. Digest)
 *  scales the gain by their relative magnitudes; here every range becomes [0, 1].
 *  Gains (Spall's gain selection, gainsSPSA 1999): alpha 0.602, gamma 0.101, A = 10% of
 *  the iterations, c = SPSA_C, and a = SPSA_STEP * (A + 2)^alpha / mean |ĝ0|, so the first
 *  step (k = 1 in `SPSA.solve`) moves about SPSA_STEP of each range.  ĝ0 is averaged over
 *  SPSA_GAIN_SAMPLES gradient estimates at the start point: 2 * SPSA_GAIN_SAMPLES extra runs.
 *  @param unitFunc  the objective on the scaled free parameters (`CalibrationDefaults.unitObjective`)
 *  @param start     the start point in real units [s₀, amax, bmax, T, τ]
 *  @param maxIter   the SPSA iterations
 *  @param lower     the lower bounds (lower = upper fixes a parameter)
 *  @param upper     the upper bounds
 *  @return (best fitness, best parameters in real units, gains [alpha, gamma, A, a, c, mean |ĝ0|])
 */
private def solveSPSAUnit (unitFunc: FunctionV2S, start: VectorD, maxIter: Int,
                           lower: VectorD = CalibrationDefaults.lowerBounds,
                           upper: VectorD = CalibrationDefaults.upperBounds): (Double, VectorD, VectorD) =
    val n  = CalibrationDefaults.freeIdx (lower, upper).length
    val u0 = CalibrationDefaults.toUnit (start, lower, upper)

    val alpha = 0.602                                                       // Spall (1998)
    val gamma = 0.101
    val bigA  = 0.1 * maxIter                                               // ~10% of the iterations
    val c1    = SPSA_C / math.pow (2.0, gamma)                              // c_k at k = 1, as SPSA.solve uses it
    val coin  = Bernoulli (0.5, SPSA_GAIN_STREAM)

    var gSum = 0.0
    for _ <- 0 until SPSA_GAIN_SAMPLES do
        val delta  = VectorD (for _ <- 0 until n yield 2.0 * coin.gen - 1.0)  // ±1 per parameter
        val yPlus  = unitFunc (u0 + delta * c1)
        val yMinus = unitFunc (u0 - delta * c1)
        gSum += math.abs (yPlus - yMinus) / (2.0 * c1)                      // |ĝ_i|, the same for every i since |Δ_i| = 1
    val meanG = gSum / SPSA_GAIN_SAMPLES
    require (meanG > 0.0, "every gain sample scored the same: the start is flat, so a cannot be set")
    val a = SPSA_STEP * math.pow (bigA + 2.0, alpha) / meanG
    println (f"[SPSA gains] alpha $alpha, gamma $gamma, A $bigA%.1f, a $a%.5f, c $SPSA_C (scaled units; mean |g0| $meanG%.4f)")

    val spsa = new SPSA (unitFunc, maxIter, checkCon = true, lower = new VectorD (n), upper = VectorD.one (n))
    spsa.reset (VectorD (alpha, gamma, bigA, a, SPSA_C))
    spsa.setVerbose (1)
    spsa.setPrintEvery (5)
    val (fBest, uBest) = spsa.solve (u0)
    val gains          = VectorD (alpha, gamma, bigA, a, SPSA_C, meanG)
    (fBest, CalibrationDefaults.toReal (uBest, lower, upper), gains)
end solveSPSAUnit

//::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
/** The scaled objective, logging one CSV row per model run: eval number, real and
 *  scaled parameters, fitness, average and per-sensor station NRMSE, run time.
 *  The row is flushed at once, so a run cut short keeps its rows.  Eval 0 is the
 *  start point; then `solveSPSAUnit` runs 2 * SPSA_GAIN_SAMPLES gain runs and, per
 *  iteration, x + c·Δ, x − c·Δ and the new point (the plot script derives the phase).
 *  @param adapter  the calibration adapter (its report is read after each run)
 *  @param opt      the optimizer wrapper around `adapter`
 *  @param lower    the lower bounds
 *  @param upper    the upper bounds
 *  @param out      the CSV writer
 */
private def loggedUnitObjective (adapter: CalibrateCorridor, opt: ModelOptimizer,
                                 lower: VectorD, upper: VectorD, out: EasyWriter): FunctionV2S =
    var evalNo     = 0
    var headerDone = false
    (u: VectorD) =>
        val x          = CalibrationDefaults.toReal (u, lower, upper)
        val uFull      = CalibrationDefaults.toUnit (x, lower, upper)
        val (fit, ms)  = timed { opt.func (x) }
        val vr         = adapter.getReport ().validate ()
        val nS         = vr.sensors.length
        if ! headerDone then
            val sCols = (1 to nS).map (k => s"S${k}_flow") ++ (1 to nS).map (k => s"S${k}_speed")
            val uCols = CalibrationDefaults.freeIdx (lower, upper).map (i => s"u_${CALIB_NAMES(i)}")
            out.println ((Seq ("eval") ++ CALIB_NAMES ++ uCols ++ Seq ("fitness", "flowNRMSE", "speedNRMSE") ++ sCols :+ "runSec").mkString (","))
            headerDone = true
        val flows  = vr.sensors.map (sv => f"${sv.flowMetrics.nrmse}%.4f")
        val speeds = vr.sensors.map (sv => f"${sv.speedMetrics.nrmse}%.4f")
        val row    = Seq (evalNo.toString) ++ x.toSeq.map (v => f"$v%.5f") ++ uFull.toSeq.map (v => f"$v%.5f") ++
                     Seq (f"$fit%.5f", f"${vr.avgFlowNRMSE}%.5f", f"${vr.avgSpeedNRMSE}%.5f") ++ flows ++ speeds :+ f"${ms / 1000}%.1f"
        out.println (row.mkString (","))
        out.flush ()
        evalNo += 1
        fit
end loggedUnitObjective

private val CALIB_NAMES = Array ("s0", "a", "b", "T", "tau")              // order of [s₀, amax, bmax, T, τ]

//::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
/** One SPSA calibration of one model, logged to log/simulation/<folder>/calibration/
 *  (the folder must exist): spsa_<label>_evals.csv (every run), spsa_<label>_summary.txt
 *  (gains, best point), spsa_<label>_final_report.txt and _final_data.csv (the best point).
 *  @param folder   the corridor folder under log/simulation/ (e.g. "donalddoyle")
 *  @param label    "micro" or "meso"
 *  @param build    builds one model
 *  @param lower    the lower bounds (lower = upper fixes a parameter)
 *  @param upper    the upper bounds
 *  @param maxIter  the SPSA iterations
 */
private def calibrateLogged (folder: String, label: String, build: () => Model & CalRouteReadings,
                             lower: VectorD, upper: VectorD, maxIter: Int): Unit =
    val dir     = s"$folder/calibration"
    val start   = CalibrationDefaults.empiricalParams
    val adapter = new CalibrateCorridor (build)
    val opt     = new ModelOptimizer (adapter)
    val evals   = new EasyWriter ("simulation", s"$dir/spsa_${label}_evals.csv")
    val logged  = loggedUnitObjective (adapter, opt, lower, upper, evals)
    banner (s"SPSA $maxIter - $folder $label")
    println (s"[calib] started $folder $label")

    logged (CalibrationDefaults.toUnit (start, lower, upper))              // eval 0: the start point
    val ((fBest, xBest, gains), ms) = timed { solveSPSAUnit (logged, start, maxIter, lower, upper) }
    evals.close ()

    val summary = new EasyWriter ("simulation", s"$dir/spsa_${label}_summary.txt")
    summary.println (s"SPSA calibration: $folder $label, $maxIter iterations, fitness 0.2 flow + 0.8 speed NRMSE (station level)")
    summary.println (s"lower bounds  [s0, a, b, T, tau]: $lower")
    summary.println (s"upper bounds  [s0, a, b, T, tau]: $upper")
    summary.println (s"start         [s0, a, b, T, tau]: $start")
    summary.println (f"gains (scaled units): alpha ${gains(0)}, gamma ${gains(1)}, A ${gains(2)}%.1f, a ${gains(3)}%.5f, c ${gains(4)}, mean |g0| ${gains(5)}%.4f")
    summary.println (f"best fitness: $fBest%.5f")
    summary.println (s"best          [s0, a, b, T, tau]: $xBest")
    summary.println (f"duration: ${ms / 60000}%.1f min")
    summary.close ()

    val finalAdapter = new CalibrateCorridor (build)                     // the best point, full report
    finalAdapter.applyParameters (xBest)
    finalAdapter.runSimulation ()
    val report = finalAdapter.getReport ()
    report.exportReport (s"$dir/spsa_${label}_final_report.txt")
    report.exportCSV (s"$dir/spsa_${label}_final_data.csv")
    println (f"[calib] finished $folder $label: best fitness $fBest%.5f at $xBest")
end calibrateLogged

//::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
/** The six calibration jobs, in run order: (log folder, label, model builder, (lower, upper)).
 *  Micro searches s₀, amax, bmax, T; meso searches s₀, T (`CalibrationDefaults.mesoLowerBounds`).
 */
private val CALIB_JOBS: List [(String, String, () => Model & CalRouteReadings, (VectorD, VectorD))] =
    val micro = (CalibrationDefaults.lowerBounds, CalibrationDefaults.upperBounds)
    val meso  = (CalibrationDefaults.mesoLowerBounds, CalibrationDefaults.mesoUpperBounds)
    List (("donalddoyle", "micro", () => new CalRoute101_3 (animating = false), micro),
          ("donalddoyle", "meso",  () => new CalRoute101_3_fullMeso (animating = false), meso),
          ("redwood",     "micro", () => new RedwoodCreek101 (animating = false), micro),
          ("redwood",     "meso",  () => new RedwoodCreek101_fullMeso (animating = false), meso),
          ("i210wga",     "micro", () => new I210WGA (animating = false), micro),
          ("i210wga",     "meso",  () => new I210WGA_fullMeso (animating = false), meso))
end CALIB_JOBS

//::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
/** SPSA 20 on micro and full meso for Donald Doyle, Redwood and I-210 GA, in that order.
 *  Each calibration is logged by `calibrateLogged`; one that fails is reported and the
 *  chain moves on to the next.
 *  > runMain scalation.simulation.process.model.calroute101.runCalibrateAll_SPSA20
 */
@main def runCalibrateAll_SPSA20 (): Unit =
    for (folder, label, build, (lower, upper)) <- CALIB_JOBS do
        try calibrateLogged (folder, label, build, lower, upper, 20)
        catch case e: Exception =>
            println (s"[calib] FAILED $folder $label: $e")
            e.printStackTrace ()
    println ("[calib] all done")
    Model.shutdown ()
end runCalibrateAll_SPSA20

//::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
/** One SPSA calibration job of an HPC array: SLURM_ARRAY_TASK_ID (1-6) picks the job
 *  from `CALIB_JOBS` (1 DD micro, 2 DD meso, 3 Redwood micro, 4 Redwood meso,
 *  5 GA micro, 6 GA meso).  Logs go to log/simulation/<folder>/calibration/ (see `calibrateLogged`),
 *  which must exist.
 *  @param maxIter  the SPSA iterations (e.g. 20 or 100)
 *  > java -cp scalation-assembly.jar scalation.simulation.process.model.calroute101.runCalibrateJob_SPSA 20
 */
@main def runCalibrateJob_SPSA (maxIter: Int): Unit =
    val taskEnv = sys.env.get ("SLURM_ARRAY_TASK_ID")
    require (taskEnv.isDefined, "SLURM_ARRAY_TASK_ID is not set: submit with sbatch --array=1-6")
    val task = taskEnv.get.toInt
    require (task >= 1 && task <= CALIB_JOBS.length, s"SLURM_ARRAY_TASK_ID $task is outside 1-${CALIB_JOBS.length}")
    require (maxIter > 0, s"maxIter $maxIter must be positive")

    val (folder, label, build, (lower, upper)) = CALIB_JOBS(task - 1)
    println (s"[calib] array task $task: $folder $label, $maxIter iterations")
    calibrateLogged (folder, label, build, lower, upper, maxIter)
    Model.shutdown ()
end runCalibrateJob_SPSA

//::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
/** Run SPSA Optimizer
 *  > runMain scalation.simulation.process.builder.runCalibrate_SPSA
 */
@main def runCalibrate_SPSA(): Unit =
    banner("SPSA OPTIMIZER - CalRoute101_3 Calibration")

    val modelAdapter = new CalibrateCalRoute101_3()
    val optimizer = new ModelOptimizer(modelAdapter)
    
    val params = CalibrationDefaults.empiricalParams

    val (result, duration) = timed { solveSPSAUnit (CalibrationDefaults.unitObjective (optimizer.func), params, 20) }   // scaled, Spall's gains

    println(s"Best Fitness: ${result._1}")
    println(s"Best Parameters: ${result._2}")
    println(f"Duration: $duration%.2f seconds")
    
    // Generate final report with optimized parameters
    println("\nGenerating final report with optimized parameters...")
    val finalAdapter = new CalibrateCalRoute101_3()
    finalAdapter.applyParameters(result._2)
    finalAdapter.runSimulation()
    val report = finalAdapter.getReport()
    report.report()
    report.exportCSV("spsa_optimized_data.csv")
    report.exportReport("spsa_optimized_report.txt")
    println("Exported: spsa_optimized_data.csv, spsa_optimized_report.txt")

    Model.shutdown()
end runCalibrate_SPSA


//::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
/** Run SPSA_Mo Optimizer (momentum variant)
 *  > runMain scalation.simulation.process.builder.runCalibrate_SPSA_Mo
 */
@main def runCalibrate_SPSA_Mo(): Unit =
    banner("SPSA_MO OPTIMIZER - CalRoute101_3 Calibration")
    
    val modelAdapter = new CalibrateCalRoute101_3()
    val optimizer = new ModelOptimizer(modelAdapter)
    
    val params = CalibrationDefaults.empiricalParams

    val boundedFunc = CalibrationDefaults.boundedObjective(optimizer.func)   // clamp every trial point: SPSA/GSRS evaluate x ± c·Δ unclamped
    val spsa_mo_Optimizer = new SPSA_Mo(boundedFunc, 70, checkCon = true,
                                         lower = CalibrationDefaults.lowerBounds,
                                         upper = CalibrationDefaults.upperBounds)
    spsa_mo_Optimizer.setVerbose(1)
    spsa_mo_Optimizer.setPrintEvery(5)

    val (result, duration) = timed { spsa_mo_Optimizer.solve(params) }

    println(f"Best Fitness: ${result._1}%.4f")
    println(f"Best Parameters: ${result._2}")
    println(f"Duration: ${duration}%.2f seconds")

    println("\nGenerating final report with optimized parameters...")
    val finalAdapter = new CalibrateCalRoute101_3()
    finalAdapter.applyParameters(result._2)
    finalAdapter.runSimulation()
    val report = finalAdapter.getReport()
    report.report()
    report.exportCSV("spsa_mo_optimized_data.csv")
    report.exportReport("spsa_mo_optimized_report.txt")
    println("Exported: spsa_mo_optimized_data.csv, spsa_mo_optimized_report.txt")

    Model.shutdown()
end runCalibrate_SPSA_Mo


//::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
/** Run Nelder-Mead Simplex Optimizer
 *  > runMain scalation.simulation.process.builder.runCalibrate_NelderMead
 */
@main def runCalibrate_NelderMead(): Unit =
    banner("NELDER-MEAD SIMPLEX OPTIMIZER - CalRoute101_3 Calibration")
    
    val modelAdapter = new CalibrateCalRoute101_3()
    val optimizer = new ModelOptimizer(modelAdapter)
    
    val params = CalibrationDefaults.empiricalParams
    val boundedFunc = CalibrationDefaults.boundedObjective(optimizer.func)

    val nelderMeadOptimizer = new NelderMeadSimplex2(boundedFunc, params.dim)

    val (result, duration) = timed { nelderMeadOptimizer.solve(params) }

    println(s"Best Fitness: ${result._1}")
    println(s"Best Parameters: ${result._2}")
    println(f"Duration: $duration%.2f seconds")

    println("\nGenerating final report with optimized parameters...")
    val finalAdapter = new CalibrateCalRoute101_3()
    finalAdapter.applyParameters(result._2)
    finalAdapter.runSimulation()
    val report = finalAdapter.getReport()
    report.report()
    report.exportCSV("neldermead_optimized_data.csv")
    report.exportReport("neldermead_optimized_report.txt")
    println("Exported: neldermead_optimized_data.csv, neldermead_optimized_report.txt")

    Model.shutdown()
end runCalibrate_NelderMead


//::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
/** Run Differential Evolution Optimizer
 *  > runMain scalation.simulation.process.builder.runCalibrate_DifferentialEvolution
 */
@main def runCalibrate_DifferentialEvolution(): Unit =
    banner("DIFFERENTIAL EVOLUTION OPTIMIZER - CalRoute101_3 Calibration")
    
    val modelAdapter = new CalibrateCalRoute101_3()
    val optimizer = new ModelOptimizer(modelAdapter)
    
    val params = CalibrationDefaults.empiricalParams
    val boundedFunc = CalibrationDefaults.boundedObjective(optimizer.func)
    
    // Bounds for DE search space (expanded Feb 2026)
    val bounds = (0.2, 8.0)

    // 40 generations × 20 population = 800 evaluations (~24 hrs)
    val (result, duration) = timed { DifferentialEvolution.optimize(
            boundedFunc, params.dim, bounds,
            maxGen = 40, F = 0.8, CR = 0.9)(popSize = 20)
    }
    
    println(s"Best Fitness: ${result._2}")
    println(s"Best Parameters: ${result._1}")
    println(s"Total Duration: $duration seconds")

    println("\nGenerating final report with optimized parameters...")
    val finalAdapter = new CalibrateCalRoute101_3()
    finalAdapter.applyParameters(result._1)
    finalAdapter.runSimulation()
    val report = finalAdapter.getReport()
    report.report()
    report.exportCSV("de_optimized_data.csv")
    report.exportReport("de_optimized_report.txt")
    println("Exported: de_optimized_data.csv, de_optimized_report.txt")

    Model.shutdown()
end runCalibrate_DifferentialEvolution


//::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
/** Run Genetic Algorithm Optimizer
 *  > runMain scalation.simulation.process.builder.runCalibrate_GA
 */
@main def runCalibrate_GA(): Unit =
    banner("GENETIC ALGORITHM OPTIMIZER - CalRoute101_3 Calibration")
    
    val modelAdapter = new CalibrateCalRoute101_3()
    val optimizer = new ModelOptimizer(modelAdapter)
    
    // Tight bounds matching CalibrationDefaults (Feb 2026) - centered on ANNSIM validated params
    val randVars: Array[Variate] = Array(
        Uniform(3.0, 7.0),    // s₀: min gap (3-7 m, centered on IDM default=5)
        Uniform(1.0, 5.0),    // a: max acceleration (1-5 m/s²)
        Uniform(-3.5, -0.8),  // b: comfortable deceleration (-3.5 to -0.8 m/s²)
        Uniform(0.8, 4.0),    // T: safe time headway (0.8-4.0 s)
        Uniform(0.3, 1.2)     // τ: reaction time (0.3-1.2 s)
    )

    // CRITICAL: wrap f so every GA evaluation (mutate, crossover, fresh) is clamped.
    // GA.mutate() does x(i) *= (1 ± 0.2) with no internal bounds check.
    // Wrapping here is the only safe interception point.
    val boundedFunc: FunctionV2S = (params: VectorD) =>
        optimizer.func(CalibrationDefaults.clamp(params))

    // 40 generations × 20 population = 800 evaluations (~24 hrs)
    val gaOptimizer = new GeneticAlgorithm(boundedFunc, randVars, maxGen = 40, popSize = 20)

    val (result, duration) = timed { gaOptimizer.solve2() }

    println(f"Best Fitness: ${result._1}%.4f")
    println(f"Best Parameters: ${result._2}")
    println(f"Duration: ${duration}%.2f seconds")

    println("\nGenerating final report with optimized parameters...")
    val finalAdapter = new CalibrateCalRoute101_3()
    finalAdapter.applyParameters(result._2)
    finalAdapter.runSimulation()
    val report = finalAdapter.getReport()
    report.report()
    report.exportCSV("ga_optimized_data.csv")
    report.exportReport("ga_optimized_report.txt")
    println("Exported: ga_optimized_data.csv, ga_optimized_report.txt")

    Model.shutdown()
end runCalibrate_GA


//::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
/** Run GSRS_TTS Optimizer (Two-Time-Scale Gaussian Smooth Random Search)
 *  > runMain scalation.simulation.process.builder.runCalibrate_GSRS_TTS
 */
@main def runCalibrate_GSRS_TTS(): Unit =
    banner("GSRS_TTS OPTIMIZER - CalRoute101_3 Calibration")

    val modelAdapter = new CalibrateCalRoute101_3()
    val optimizer    = new ModelOptimizer(modelAdapter)

    val params = CalibrationDefaults.empiricalParams

    val boundedFunc = CalibrationDefaults.boundedObjective(optimizer.func)   // clamp every trial point: SPSA/GSRS evaluate x ± c·Δ unclamped
    val gsrsTTSOptimizer = new GSRS_TTS(boundedFunc, 20, checkCon = true,
                                         lower = CalibrationDefaults.lowerBounds,
                                         upper = CalibrationDefaults.upperBounds)
    gsrsTTSOptimizer.setVerbose(1)
    gsrsTTSOptimizer.setPrintEvery(5)

    val (result, duration) = timed { gsrsTTSOptimizer.solve(params) }

    println(s"Best Fitness: ${result._1}")
    println(s"Best Parameters: ${result._2}")
    println(f"Duration: $duration%.2f seconds")

    println("\nGenerating final report with optimized parameters...")
    val finalAdapter = new CalibrateCalRoute101_3()
    finalAdapter.applyParameters(result._2)
    finalAdapter.runSimulation()
    val report = finalAdapter.getReport()
    report.report()
    report.exportCSV("gsrs_tts_optimized_data.csv")
    report.exportReport("gsrs_tts_optimized_report.txt")
    println("Exported: gsrs_tts_optimized_data.csv, gsrs_tts_optimized_report.txt")

    Model.shutdown()
end runCalibrate_GSRS_TTS


//::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
/** Run SPSA and GSRS_TTS sequentially — for local comparison runs.
 *  Both use 20 iterations. Leave running, come back to both results.
 *  > runMain scalation.simulation.process.builder.runCalibrate_Compare
 */
@main def runCalibrate_Compare(): Unit =

    val params = CalibrationDefaults.empiricalParams

    // ── SPSA ──────────────────────────────────────────────────────────────────
    banner("ROUND 1 — SPSA (20 iterations)")
    val spsa_adapter  = new CalibrateCalRoute101_3()
    val spsa_opt      = new ModelOptimizer(spsa_adapter)
    val (spsaResult, spsaDuration) = timed { solveSPSAUnit (CalibrationDefaults.unitObjective (spsa_opt.func), params, 20) }   // scaled, Spall's gains

    println(f"\nSPSA  | Best Fitness: ${spsaResult._1}%.4f | Duration: $spsaDuration%.2f s")
    println(s"SPSA  | Best Params:  ${spsaResult._2}")

    val spsaAdapter2 = new CalibrateCalRoute101_3()
    spsaAdapter2.applyParameters(spsaResult._2)
    spsaAdapter2.runSimulation()
    val spsaReport = spsaAdapter2.getReport()
    spsaReport.report()
    spsaReport.exportCSV("spsa_compare_data.csv")
    spsaReport.exportReport("spsa_compare_report.txt")
    println("Exported: spsa_compare_data.csv, spsa_compare_report.txt")
    Model.shutdown()                                                   // shutdown SPSA model before starting GSRS_TTS

    // ── GSRS_TTS ──────────────────────────────────────────────────────────────
    banner("ROUND 2 — GSRS_TTS (20 iterations)")
    val tts_adapter      = new CalibrateCalRoute101_3()
    val tts_opt          = new ModelOptimizer(tts_adapter)
    val tts_bounded      = CalibrationDefaults.boundedObjective(tts_opt.func)   // clamp every trial point: SPSA/GSRS evaluate x ± c·Δ unclamped
    val gsrsTTSOptimizer = new GSRS_TTS(tts_bounded, 20, checkCon = true,
                                         lower = CalibrationDefaults.lowerBounds,
                                         upper = CalibrationDefaults.upperBounds)
    gsrsTTSOptimizer.setVerbose(1)
    gsrsTTSOptimizer.setPrintEvery(5)

    val (ttsResult, ttsDuration) = timed { gsrsTTSOptimizer.solve(params) }

    println(f"\nGSRS_TTS | Best Fitness: ${ttsResult._1}%.4f | Duration: $ttsDuration%.2f s")
    println(s"GSRS_TTS | Best Params:  ${ttsResult._2}")

    val ttsAdapter2 = new CalibrateCalRoute101_3()
    ttsAdapter2.applyParameters(ttsResult._2)
    ttsAdapter2.runSimulation()
    val ttsReport = ttsAdapter2.getReport()
    ttsReport.report()
    ttsReport.exportCSV("gsrs_tts_compare_data.csv")
    ttsReport.exportReport("gsrs_tts_compare_report.txt")
    println("Exported: gsrs_tts_compare_data.csv, gsrs_tts_compare_report.txt")
    Model.shutdown()                                                   // shutdown GSRS_TTS model before summary

    // ── SUMMARY ───────────────────────────────────────────────────────────────
    banner("COMPARISON SUMMARY")
    println(f"${"Algorithm"}%-12s | ${"Best Fitness"}%12s | ${"Duration (s)"}%12s | Best Params")
    println("-" * 80)
    println(f"${"SPSA"}%-12s | ${spsaResult._1}%12.4f | $spsaDuration%12.2f | ${spsaResult._2}")
    println(f"${"GSRS_TTS"}%-12s | ${ttsResult._1}%12.4f | $ttsDuration%12.2f | ${ttsResult._2}")
    println("-" * 80)
    val winner = if spsaResult._1 < ttsResult._1 then "SPSA" else "GSRS_TTS"
    println(s"Winner: $winner")

end runCalibrate_Compare


//::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
/** Example usage with CalRoute101_3 - showing how to create a calibratable adapter.
 *  
 *  Usage pattern:
 *    {{{
 *    import scalation.simulation.process.builder._
 *    import scalation.simulation.process.config._
 *    import scalation.optimization.SPSA
 *    
 *    // 1. Create demand configuration (decoupled from any specific corridor)
 *    val demand = PeMSDemand(
 *        corridorName = "Donald Doyle",
 *        dataDirectory = "Mainline_VDS_Donald_Doyle",
 *        anchorFile = "1-401112ML.csv",
 *        nMainlineSensors = 5,
 *        mainlineFiles = List("1-401112ML.csv", "2-401104ML.csv", ...),
 *        rampDirectory = "Ramps_VDS_Donald_Doyle",
 *        rampFiles = List("1-403157OR.csv", "2-403108OR.csv")
 *    )
 *    
 *    // 2. Create calibratable model adapter
 *    class CalibrateCalRoute101_3(demand: PeMSDemand) extends CalibratableModel:
 *        private var model: CalRoute101_3 = null
 *        
 *        def applyParameters(params: VectorD): Unit =
 *            Vehicle.setProps(Vehicle.setParams(params))
 *            model = new CalRoute101_3(demand)  // Re-instantiate with new vehicle params
 *        end applyParameters
 *        
 *        def runSimulation(): Unit =
 *            model.simulate()
 *        end runSimulation
 *        
 *        def computeFitness(): Double =
 *            // Use SimulationReport for validation
 *            val flowData = model.junc.map(_.getRecorderMat._1)
 *            val speedData = model.junc.map(_.getRecorderMat._2)
 *            val report = new SimulationReport(flowData, speedData, demand)
 *            report.fitness()  // Returns combined fitness metric
 *        end computeFitness
 *    end CalibrateCalRoute101_3
 *    
 *    // 3. Run optimization
 *    val modelAdapter = new CalibrateCalRoute101_3(demand)
 *    val optimizer = new ModelOptimizer(modelAdapter)
 *    
 *    // Use bounded objective to keep parameters physically meaningful
 *    val boundedFunc = CalibrationDefaults.boundedObjective(optimizer.func)
 *    
 *    // Run SPSA optimization
 *    val params = CalibrationDefaults.empiricalParams
 *    val spsaOpt = new SPSA(boundedFunc, maxIter = 100)
 *    val (bestFitness, bestParams) = spsaOpt.solve(params)
 *    
 *    println(s"Best Fitness: $bestFitness")
 *    println(s"Best Parameters: $bestParams")
 *    
 *    // 4. Switch corridors by changing ONE line
 *    val newDemand = PeMSDemand(
 *        corridorName = "Redwood Creek",
 *        dataDirectory = "Mainline_VDS_Redwood_Creek_US101-N",
 *        anchorFile = "1-404531ML.csv",
 *        ...
 *    )
 *    val newAdapter = new CalibrateCalRoute101_3(newDemand)  // Everything else stays the same!
 *    }}}
 */


//Two models IDM and Gipps.
//SPSA, SPSA_Mo, Nelder-Mead, Differential Evolution, (Genetic Algorithm ??)
//Each lane validation
//A typical weighting that works well:
//
//AM peak: 40%
//
//Midday: 20%
//
//PM peak: 40%
//warm start
//fitness = 0.5 * (SMAPE_flow + SMAPE_speed) + 0.5


//// l1  prob1 l2 prob2  l3 prob3  l4
//    1        2          3       4
//    1        2          3       4
//    0        3          2       5  (lane change)  // I can determine that the lane change happenned @ 1-2 and 3-4


//::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
//  UNIFIED HPC ARRAY JOB ENTRY POINT
//::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::

//::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
/** Unified entry point for SLURM array jobs.
 *  Dispatches to the correct (model, optimizer, fitnessMode) combination based on array index.
 *
 *  Array Index Mapping (1-12, MACRO only):
 *  | Index | Model  | Optimizer      | Fitness |
 *  |-------|--------|----------------|---------|
 *  |   1   | IDM    | SPSA           | MACRO   |
 *  |   2   | IDM    | SPSA_Mo        | MACRO   |
 *  |   3   | IDM    | NelderMead     | MACRO   |
 *  |   4   | IDM    | GA             | MACRO   |
 *  |   5   | IDM    | DE             | MACRO   |
 *  |   6   | IDM    | GSRS_TTS       | MACRO   |
 *  |   7   | Gipps  | SPSA           | MACRO   |
 *  |   8   | Gipps  | SPSA_Mo        | MACRO   |
 *  |   9   | Gipps  | NelderMead     | MACRO   |
 *  |  10   | Gipps  | GA             | MACRO   |
 *  |  11   | Gipps  | DE             | MACRO   |
 *  |  12   | Gipps  | GSRS_TTS       | MACRO   |
 *
 *  Micro runs dropped - macro is aligned with ANNSIM 2026 paper baseline.
 *  Fitness: 0.2*flowNRMSE + 0.8*speedNRMSE + flowPenalty(threshold=2.5)
 *
 *  Usage on HPC:
 *    #SBATCH --array=1-10
 *    java -Xmx28G -jar scalation-assembly.jar
 *
 *  > runMain scalation.simulation.process.builder.runCalibrationArrayJob
 */
@main def runCalibrationArrayJob(): Unit =
    // Get array index from SLURM environment variable, default to 1 for local testing
    val arrayIndex = sys.env.getOrElse("SLURM_ARRAY_TASK_ID", "1").toInt

    // Model and optimizer arrays - IDM and Gipps only, all MACRO (jobs 1-10)
    val models         = Array(CarFollowingModel.IDM, CarFollowingModel.Gipps)
    val modelNames     = Array("idm", "gipps")
    val optimizerNames = Array("spsa", "spsa_mo", "neldermead", "ga", "de", "gsrs_tts")

    // Decode: jobs 1-6 = IDM, jobs 7-12 = Gipps, optimizer cycles 0-5
    val modelIndex     = (arrayIndex - 1) / 6     // 0 = IDM, 1 = Gipps
    val optimizerIndex = (arrayIndex - 1) % 6     // 0-5

    val model         = models(modelIndex)
    val modelName     = modelNames(modelIndex)
    val optimizerName = optimizerNames(optimizerIndex)
    val fitnessMode   = "macro"                   // MACRO only - aligned with ANNSIM 2026

    banner(s"CALIBRATION ARRAY JOB - Task $arrayIndex")
    println(s"Model:        $modelName")
    println(s"Optimizer:    $optimizerName")
    println(s"Fitness Mode: $fitnessMode (corridor-level)")
    println(s"Timestamp:    ${java.time.LocalDateTime.now()}")
    println(s"Host:         ${java.net.InetAddress.getLocalHost.getHostName}")
    println("=" * 60)

    // Set fitness mode for SimulationReport
    System.setProperty("FITNESS_MODE", fitnessMode)

    // Get model-specific default parameters (IDM and Gipps only)
    val defaultParams = model match
        case CarFollowingModel.IDM    => CFParams.idmDefault
        case CarFollowingModel.Gipps  => CFParams.gippsDefault
        case _ => throw new IllegalArgumentException(s"Unsupported model: $model")

    // Configure dynamics for this model
    val dynamicsConfig = DynamicsConfig(
        carFollowing = model,
        odeSolver = ODESolverType.Ballistic,
        cfParams = defaultParams
    )

    // Set global dynamics config (used by TrafficModelBuilder)
    TrafficModelBuilder.setDynamicsConfig(dynamicsConfig)

    println(s"Starting parameters: ${defaultParams.toVector}")

    // Run the appropriate optimizer
    val (bestFitness, bestParams, duration) = optimizerName match
        case "spsa"       => runSPSAOptimizer(defaultParams.toVector)
        case "spsa_mo"    => runSPSA_MoOptimizer(defaultParams.toVector)
        case "neldermead" => runNelderMeadOptimizer(defaultParams.toVector)
        case "ga"         => runGAOptimizer()
        case "de"         => runDEOptimizer(defaultParams.toVector)
        case "gsrs_tts"   => runGSRS_TTSOptimizer(defaultParams.toVector)

    // Generate final report with optimized parameters
    println("\n" + "=" * 60)
    println("GENERATING FINAL REPORT WITH OPTIMIZED PARAMETERS")
    println("=" * 60)

    val finalAdapter = new CalibrateCalRoute101_3()
    finalAdapter.applyParameters(bestParams)
    finalAdapter.runSimulation()
    val report = finalAdapter.getReport()
    report.report()

    // Export with model, optimizer, and fitness mode prefix
    val csvFile = s"${modelName}_${optimizerName}_${fitnessMode}_optimized_data.csv"
    val txtFile = s"${modelName}_${optimizerName}_${fitnessMode}_optimized_report.txt"
    report.exportCSV(csvFile)
    report.exportReport(txtFile)

    println(s"\nExported: $csvFile, $txtFile")
    println(s"Best Fitness: $bestFitness")
    println(s"Best Parameters: $bestParams")
    println(f"Total Duration: $duration%.2f seconds")

    Model.shutdown()
    println(s"\n=== Job $arrayIndex ($modelName + $optimizerName + $fitnessMode) completed at ${java.time.LocalDateTime.now()} ===")
    
    // Force JVM exit to prevent hanging on background threads
    System.exit(0)
end runCalibrationArrayJob


//::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
//  OPTIMIZER HELPER FUNCTIONS FOR ARRAY JOB
//::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::

/** Run SPSA optimizer, returns (bestFitness, bestParams, durationSec) */
private def runSPSAOptimizer(startParams: VectorD): (Double, VectorD, Double) =
    val modelAdapter = new CalibrateCalRoute101_3()
    val optimizer = new ModelOptimizer(modelAdapter)

    val (result, duration) = timed { solveSPSAUnit (CalibrationDefaults.unitObjective (optimizer.func), startParams, 100) }   // scaled, Spall's gains
    (result._1, result._2, duration)
end runSPSAOptimizer

/** Run SPSA_Mo optimizer, returns (bestFitness, bestParams, durationSec) */
private def runSPSA_MoOptimizer(startParams: VectorD): (Double, VectorD, Double) =
    val modelAdapter = new CalibrateCalRoute101_3()
    val optimizer = new ModelOptimizer(modelAdapter)

    val boundedFunc = CalibrationDefaults.boundedObjective(optimizer.func)   // clamp every trial point: SPSA/GSRS evaluate x ± c·Δ unclamped
    val spsaMoOptimizer = new SPSA_Mo(boundedFunc, 100, checkCon = true,
                                       lower = CalibrationDefaults.lowerBounds,
                                       upper = CalibrationDefaults.upperBounds)
    spsaMoOptimizer.setVerbose(1)
    spsaMoOptimizer.setPrintEvery(5)

    val (result, duration) = timed { spsaMoOptimizer.solve(startParams) }
    (result._1, result._2, duration)
end runSPSA_MoOptimizer

/** Run Nelder-Mead optimizer, returns (bestFitness, bestParams, durationSec) */
private def runNelderMeadOptimizer(startParams: VectorD): (Double, VectorD, Double) =
    val modelAdapter = new CalibrateCalRoute101_3()
    val optimizer = new ModelOptimizer(modelAdapter)
    val boundedFunc = CalibrationDefaults.boundedObjective(optimizer.func)

    val nmOptimizer = new NelderMeadSimplex2(boundedFunc, startParams.dim)

    val (result, duration) = timed { nmOptimizer.solve(startParams) }
    (result._1, result._2, duration)
end runNelderMeadOptimizer

/** Run Genetic Algorithm optimizer, returns (bestFitness, bestParams, durationSec) */
private def runGAOptimizer(): (Double, VectorD, Double) =
    val modelAdapter = new CalibrateCalRoute101_3()
    val optimizer = new ModelOptimizer(modelAdapter)

    // Tight bounds matching CalibrationDefaults - centered on ANNSIM validated params
    // NOTE: previous wide bounds (s 1-8, b -4 to -0.5) caused GA to wander into
    // physically unrealistic regions (e.g. b≈0, s>7) which degraded flow counts
    val randVars: Array[Variate] = Array(
        Uniform(3.0, 7.0),    // s₀: min gap (3-7 m, centered on IDM default=5)
        Uniform(1.0, 5.0),    // a: max acceleration (1-5 m/s²)
        Uniform(-3.5, -0.8),  // b: comfortable deceleration (-3.5 to -0.8 m/s²)
        Uniform(0.8, 4.0),    // T: safe time headway (0.8-4.0 s)
        Uniform(0.3, 1.2)     // τ: reaction time (0.3-1.2 s)
    )

    // CRITICAL: Wrap objective function with per-evaluation clamp.
    // GA.mutate() applies a multiplicative factor (1 ± 0.2) AFTER crossover with
    // no bounds check - every evaluation inside GA must be clamped before the
    // simulation runs, not just the final result.
    val boundedFunc: FunctionV2S = (params: VectorD) =>
        optimizer.func(clampParams(params))

    // 40 generations × 20 population = 800 evaluations (~24 hrs)
    val gaOptimizer = new GeneticAlgorithm(boundedFunc, randVars, maxGen = 40, popSize = 20)

    val (result, duration) = timed { gaOptimizer.solve2() }

    // Also clamp final result (belt-and-suspenders)
    val clampedResult = clampParams(result._2)
    (result._1, clampedResult, duration)
end runGAOptimizer

/** Run Differential Evolution optimizer, returns (bestFitness, bestParams, durationSec) */
private def runDEOptimizer(startParams: VectorD): (Double, VectorD, Double) =
    val modelAdapter = new CalibrateCalRoute101_3()
    val optimizer = new ModelOptimizer(modelAdapter)
    
    // Use bounded objective function to clamp parameters to valid physical ranges
    // This prevents DE from exploring nonsensical parameter space (e.g., negative s0, positive bmax)
    val boundedFunc = CalibrationDefaults.boundedObjective(optimizer.func)
    
    // Bounds for DE search space - slightly wider than physical bounds to allow exploration
    // Parameters: [s0, amax, bmax, T, tau]
    // Tight bounds (Feb 2026): s0(3-7), amax(1-5), bmax(-3.5 to -0.8), T(0.8-4), tau(0.3-1.2)
    // boundedFunc clamps to exact CalibrationDefaults ranges before evaluation
    val bounds = (0.3, 7.0)  // outer envelope - boundedFunc clamps to exact per-param ranges

    // 40 generations × 20 population = 800 evaluations (~24 hrs)
    val (result, duration) = timed {
        DifferentialEvolution.optimize(
            boundedFunc, startParams.dim, bounds,
            maxGen = 40, F = 0.8, CR = 0.9)(popSize = 20)
    }

    // Clamp final result to ensure it's within valid bounds
    val clampedResult = clampParams(result._1)
    (result._2, clampedResult, duration)
end runDEOptimizer

/** Run GSRS_TTS optimizer, returns (bestFitness, bestParams, durationSec) */
private def runGSRS_TTSOptimizer(startParams: VectorD): (Double, VectorD, Double) =
    val modelAdapter = new CalibrateCalRoute101_3()
    val optimizer    = new ModelOptimizer(modelAdapter)

    val boundedFunc = CalibrationDefaults.boundedObjective(optimizer.func)   // clamp every trial point: SPSA/GSRS evaluate x ± c·Δ unclamped
    val gsrsTTSOptimizer = new GSRS_TTS(boundedFunc, 100, checkCon = true,
                                         lower = CalibrationDefaults.lowerBounds,
                                         upper = CalibrationDefaults.upperBounds)
    gsrsTTSOptimizer.setVerbose(1)
    gsrsTTSOptimizer.setPrintEvery(5)

    val (result, duration) = timed { gsrsTTSOptimizer.solve(startParams) }
    (result._1, result._2, duration)
end runGSRS_TTSOptimizer

/** Clamp parameters to valid bounds — used by GA and DE final results */
private def clampParams(params: VectorD): VectorD =
    VectorD(for i <- params.indices yield
        math.max(CalibrationDefaults.lowerBounds(i),
                 math.min(CalibrationDefaults.upperBounds(i), params(i))))
end clampParams



