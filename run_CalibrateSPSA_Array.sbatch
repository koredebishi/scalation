#!/bin/bash
#SBATCH --job-name=spsa_calib
#SBATCH --partition=batch
#SBATCH --ntasks=1
#SBATCH --cpus-per-task=4
#SBATCH --mem=16G
#SBATCH --time=48:00:00
#SBATCH --array=1-6
#SBATCH --output=/scratch/krb84578/workDir/scalation_2.0/log/spsa_calib_%A_%a.out
#SBATCH --error=/scratch/krb84578/workDir/scalation_2.0/log/spsa_calib_%A_%a.err
#SBATCH --mail-type=END,FAIL
#SBATCH --mail-user=krb84578@uga.edu

#::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
# SPSA calibration array job (Dec 2026): one model per array task.
#   1 Donald Doyle micro   2 Donald Doyle meso
#   3 Redwood micro        4 Redwood meso
#   5 I-210 GA micro       6 I-210 GA meso
# Main: CalibrationFramework.scala, runCalibrateJob_SPSA (maxIter)
#
# Results: $ROOT/log/simulation/<donalddoyle|redwood|i210wga>/calibration/
#   spsa_<micro|meso>_evals.csv, _summary.txt, _final_report.txt, _final_data.csv
#   A rerun of the same task overwrites these files: copy them off first.
#
# Root: SCALATION_HOME is set to ROOT, so ScalaTion's DATA_DIR and LOG_DIR
#   (Util.scala:71, 76) point at ROOT/data and ROOT/log whatever the shell has set.
#   The #SBATCH --output/--error paths above must match ROOT (sbatch cannot use variables).
#
# Check: task 1 at 20 iterations gave best fitness 7.63422 locally; it must match.
#
# Usage (on the login node, after ./sync_to_sapelo.sh):
#   cd /scratch/krb84578/workDir/scalation_2.0
#   ml Java/21.0.5
#   sbt assembly
#   sbatch run_CalibrateSPSA_Array.sbatch                        # 20 iterations
#   sbatch --export=ALL,ITER=100 run_CalibrateSPSA_Array.sbatch  # 100 (raise --time)
#   squeue -u $USER
#::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::

ROOT=/scratch/krb84578/workDir/scalation_2.0
JAR=$ROOT/target/scala-3.8.2/scalation-assembly.jar
MAIN=scalation.simulation.process.model.calroute101.runCalibrateJob_SPSA
ITER=${ITER:-20}

ml purge
ml Java/21.0.5

cd "$ROOT" || { echo "ERROR: cannot cd to $ROOT"; exit 1; }
export SCALATION_HOME=$ROOT

mkdir -p "$ROOT/log/simulation/donalddoyle/calibration" \
         "$ROOT/log/simulation/redwood/calibration" \
         "$ROOT/log/simulation/i210wga/calibration"

[ -f "$JAR" ] || { echo "ERROR: $JAR missing - run 'sbt assembly' on the login node"; exit 1; }
[ -d "$ROOT/data/Mainline_VDS_Donald_Doyle" ] || { echo "ERROR: $ROOT/data not synced"; exit 1; }

echo "task $SLURM_ARRAY_TASK_ID  iter $ITER  host $(hostname)  $(date)"
echo "ROOT=$ROOT  SCALATION_HOME=$SCALATION_HOME  pwd=$(pwd)"

java -Xmx12G -cp "$JAR" "$MAIN" "$ITER"
EXIT_CODE=$?

echo "exit $EXIT_CODE  $(date)"
exit $EXIT_CODE
