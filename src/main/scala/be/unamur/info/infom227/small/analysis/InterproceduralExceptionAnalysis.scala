package be.unamur.info.infom227.small.analysis

import be.unamur.info.infom227.small.ast.*
import be.unamur.info.infom227.small.cfg
import be.unamur.info.infom227.small.cfg.ProgramPoint

import scala.util.{Success, Try}

case class InterproceduralExceptionResult(analyses: Map[String, (AnalysisState[AbstractState[ZeroAnalysisAbstractValue]], TableObserver[ZeroAnalysisAbstractValue, AbstractState[ZeroAnalysisAbstractValue]])],
                                          summaries: Map[String, Set[String]]) // résumé des exceptions possibles pour une fonction : nom de la fonction et exceptions non attrapées par la fonction

private type ZeroState = AbstractState[ZeroAnalysisAbstractValue]

// appels de fonction d'un corps, avec l'instruction qui les contient
private def callSites(body: List[Statement]): List[(AssignStatement, FunctionCall)] =
  body.flatMap {
    case s @ AssignStatement(_, _, call: FunctionCall) => List((s, call))
    case IfStatement(_, _, ifBody, elseBody) => callSites(ifBody) ++ callSites(elseBody)
    case WhileStatement(_, _, loopBody) => callSites(loopBody)
    case TryStatement(_, tryBody, handlers) => callSites(tryBody) ++ handlers.flatMap(h => callSites(h.body))
    case _ => Nil
  }



private def evalArgument(state: ZeroState, expression: Expression): ZeroAnalysisAbstractValue =
  expression match {
    case ArithmeticConstant(c) =>
      if (c == 0) ZeroAnalysisAbstractValue.Zero else ZeroAnalysisAbstractValue.NonZero
    case Variable(y) =>
      Try(state(y)).getOrElse(ZeroAnalysisAbstractValue.Unknown)
    case _ =>
      ZeroAnalysisAbstractValue.Unknown
  }

// None = fonction pas encore testée
// Some(old) = Si f(0) et f(1) existent, l'entrée de f doit couvrir les deux cas (on join)

private def joinEntries(current: Option[List[ZeroAnalysisAbstractValue]],
                        args: List[ZeroAnalysisAbstractValue]): Option[List[ZeroAnalysisAbstractValue]] =
  current match {
    case None => Some(args)
    case Some(old) => Some(old.zip(args).map((a, b) => a.join(b)))
  }

// type d'exceptions qui ne sont pas attrapées par la fonction
private def uncaughtTypes(state: AnalysisState[ZeroState]): Set[String] =
  state.abstractStates.keySet.collect { case ProgramPoint.UncaughtPoint(e) => e }.toSet


def interproceduralExceptionAnalysis(program: Program): Try[InterproceduralExceptionResult] = Try {
  val called = program.functions.values.flatMap(f => callSites(f.body).map(_._2.name)).toSet

  // main et les fonctions que personne n'appelle sont des racines
  var entries: Map[String, Option[List[ZeroAnalysisAbstractValue]]] = program.functions.map { (name, function) =>
    name -> (
      if (name == "main" || !called.contains(name))
        Some(List.fill(function.parameters.size)(ZeroAnalysisAbstractValue.Unknown))
      else None
      )
  }
  var summaries: Map[String, Set[String]] = Map.empty
  var last: Option[InterproceduralExceptionResult] = None
  var changed = true

  while (changed) {
    // 1 Construction des cfgs pour toutes les fonctions
    val cfgs = cfg.build(program, summaries).filter { case (name, _) => entries(name).isDefined }

    // 2 Analyse de chaque fonction avec son état d'entrée courant
    val analyses = cfgsAnalysis(
      cfgs,
      (name, c) => Success(ZeroAnalysis(c, entries(name).get)),
      (_, _) => Success(TableObserver(table = Table(bottomSymbol = ZeroAnalysisAbstractValue.Bottom.toString)))
    ).get
    
    // 3 Nouveaux résumés : union des exceptions non attrapées par chaque fonction
    val newSummaries: Map[String, Set[String]] =
      (summaries.keySet ++ analyses.keySet).map { name =>
        name -> (
          summaries.getOrElse(name, Set.empty[String]) ++
            analyses.get(name).map { case (state, _) => uncaughtTypes(state) }.getOrElse(Set.empty[String])
          )
      }.toMap

    // 4 Nouveaux états d'entrée : jointure des arguments de chaque appel atteint
    var newEntries = entries
    analyses.foreach { case (name, (state, _)) =>
      callSites(program.functions(name).body).foreach { case (statement, call) =>
        state.abstractStates.get(ProgramPoint.StatementPoint(statement)).foreach { callerState =>
          if (program.functions.contains(call.name)) {
            val args = call.arguments.map(evalArgument(callerState, _))
            newEntries = newEntries.updated(call.name, joinEntries(newEntries(call.name), args))
          }
        }
      }
    }

    
    changed = newSummaries != summaries || newEntries != entries
    
    summaries = newSummaries
    entries = newEntries
    last = Some(InterproceduralExceptionResult(analyses, summaries))
  }

  last.get
}

