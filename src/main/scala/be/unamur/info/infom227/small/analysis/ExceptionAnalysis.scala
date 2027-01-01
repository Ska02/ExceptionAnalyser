package be.unamur.info.infom227.small.analysis

import be.unamur.info.infom227.small.cfg.ProgramPoint

def uncaughtExceptionDiagnostics(
                                  zeroAnalysisState: AnalysisState[AbstractState[ZeroAnalysisAbstractValue]]
                                ): Set[(ZeroAnalysisDiagnosticType, String)] = {
  val points = zeroAnalysisState.abstractStates.keySet
  val normalExitReached = points.contains(ProgramPoint.ExitPoint)

  points.collect { case ProgramPoint.UncaughtPoint(e) => e }.map { e =>
    if (normalExitReached) (ZeroAnalysisDiagnosticType.Warning, s"Possibly uncaught exception $e")
    else (ZeroAnalysisDiagnosticType.Error, s"Uncaught exception $e")
  }.toSet
}