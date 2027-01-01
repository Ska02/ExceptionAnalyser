package be.unamur.info.infom227.small.cfg

import be.unamur.info.infom227.small.ast.{ArithmeticBinaryOperation, ArithmeticBinaryOperator, ArithmeticConstant, AssignStatement, BooleanConstant, BooleanExpression, EqualComparisonOperator, Function, IfStatement, IntegerComparisonOperation, Program, ReturnStatement, Statement, Variable, WhileStatement, ThrowStatement, TryStatement, AssertStatement, FunctionCall}
import be.unamur.info.infom227.small.cfg.ProgramPoint.StatementPoint

import scala.collection.{SortedMap, mutable}
import scala.util.control.Breaks.*

private type PreviousPoints = Set[(ProgramPoint, BooleanExpression)]

private type ThrowPoints = Map[String, PreviousPoints]

private case class ResultPoints(
                                   previousPoints: PreviousPoints,
                                   returnPoints: PreviousPoints,
                                   throwPoints: ThrowPoints = Map.empty
                               )

private type Edges = mutable.Map[(ProgramPoint, ProgramPoint), BooleanExpression]

private case class CallSummaries(byFunction: Map[String, Set[String]])



def build(program: Program, summaries: Map[String, Set[String]] = Map.empty): Map[String, Cfg] = {
  given CallSummaries = CallSummaries(summaries)
  program.functions.map((name, function) => name -> analyseFunction(function)).toMap
}

private def mergeThrowPoints(a: ThrowPoints, b: ThrowPoints): ThrowPoints = {
  (a.keySet ++ b.keySet).map { key =>
    key -> (a.getOrElse(key, Set.empty) ++ b.getOrElse(key, Set.empty))
  }.toMap
}


private def addEdge(edges: Edges, from: ProgramPoint, to: ProgramPoint, condition: BooleanExpression): Unit = {
  edges.get((from, to)) match {
    case Some(existing) if existing != condition => edges += (from, to) -> BooleanConstant(true)
    case _ => edges += (from, to) -> condition
  }
}

private def createProgramPoint(
                                  edges: Edges,
                                  previousPoints: PreviousPoints,
                                  programPoint: ProgramPoint
                              ): ProgramPoint = {
  for ((previousPoint, edge) <- previousPoints) {
    addEdge(edges, previousPoint, programPoint, edge)
  }

  programPoint
}

private def analyseFunction(node: Function)(using summaries: CallSummaries): Cfg = {
  val edges: Edges = mutable.Map()

  val resultPoints = analyseBody(edges, Set(ProgramPoint.EntryPoint -> BooleanConstant(true)), node.body)

  createProgramPoint(edges, resultPoints.previousPoints, ProgramPoint.ExitPoint)
  createProgramPoint(edges, resultPoints.returnPoints, ProgramPoint.ExitPoint)

  for ((exceptionType, points) <- resultPoints.throwPoints) {
    createProgramPoint(edges, points, ProgramPoint.UncaughtPoint(exceptionType))
  }

  Cfg(node.parameters, SortedMap.from(edges))
}

private def analyseBody(edges: Edges, previousPoints: PreviousPoints, body: List[Statement])(using summaries: CallSummaries): ResultPoints = {
  var currentPreviousEdges = previousPoints
  var returnPoints: PreviousPoints = Set.empty
  var throwPoints: ThrowPoints = Map.empty

  breakable {
    for (statement <- body) {
      val stmtResultPoints = statement match {
        case assignStatement: AssignStatement => analyseAssignStatement(edges, currentPreviousEdges, assignStatement)
        case ifStatement: IfStatement => analyseIfStatement(edges, currentPreviousEdges, ifStatement)
        case whileStatement: WhileStatement => analyseWhileStatement(edges, currentPreviousEdges, whileStatement)
        case returnStatement: ReturnStatement => analyseReturnStatement(edges, currentPreviousEdges, returnStatement)
        case throwStatement: ThrowStatement => analyseThrowStatement(edges, currentPreviousEdges, throwStatement)
        case tryStatement: TryStatement => analyseTryStatement(edges, currentPreviousEdges, tryStatement)
        case assertStatement: AssertStatement => analyseAssertStatement(edges, currentPreviousEdges, assertStatement)
      }

      currentPreviousEdges = stmtResultPoints.previousPoints
      returnPoints ++= stmtResultPoints.returnPoints
      throwPoints = mergeThrowPoints(throwPoints, stmtResultPoints.throwPoints)

      if (stmtResultPoints.previousPoints.isEmpty &&
          (stmtResultPoints.returnPoints.nonEmpty || stmtResultPoints.throwPoints.nonEmpty)) {
        break()
      }
    }
  }

  ResultPoints(currentPreviousEdges, returnPoints, throwPoints)
}

private def analyseAssignStatement(
                                      edges: Edges,
                                      previousEdges: PreviousPoints,
                                      assignStatement: AssignStatement
                                  )(using summaries: CallSummaries): ResultPoints = {
  val programPoint = createProgramPoint(edges, previousEdges, StatementPoint(assignStatement))

  val throwPoints: ThrowPoints = assignStatement.expression match {

    case ArithmeticBinaryOperation(_, ArithmeticBinaryOperator.Div, divisor) =>
      divisor match {
        case ArithmeticConstant(0) =>
          Map("DivisionByZero" -> Set((programPoint, BooleanConstant(true))))
        case ArithmeticConstant(_) =>
          Map.empty
        case Variable(z) =>
          Map("DivisionByZero" -> Set((programPoint,
              IntegerComparisonOperation(Variable(z), EqualComparisonOperator.Eq, ArithmeticConstant(0)))))
      }
    case FunctionCall(name, _) =>
      val always: PreviousPoints = Set((programPoint, BooleanConstant(true)))
      summaries.byFunction.getOrElse(name, Set.empty).map(e => e -> always).toMap
    case _ => Map.empty
  }

  ResultPoints(Set((programPoint, BooleanConstant(true))), Set.empty, throwPoints)
}

private def analyseIfStatement(edges: Edges, previousEdges: PreviousPoints, ifStatement: IfStatement)(using summaries: CallSummaries): ResultPoints = {
  val programPoint = createProgramPoint(edges, previousEdges, StatementPoint(ifStatement))

  val ifResultPoints = analyseBody(edges, Set((programPoint, ifStatement.condition)), ifStatement.ifBody)
  val elseResultPoints = analyseBody(edges, Set((programPoint, ifStatement.condition.negate)), ifStatement.elseBody)

  ResultPoints(
    ifResultPoints.previousPoints ++ elseResultPoints.previousPoints,
    ifResultPoints.returnPoints ++ elseResultPoints.returnPoints,
    mergeThrowPoints(ifResultPoints.throwPoints, elseResultPoints.throwPoints)
  )
}

private def analyseWhileStatement(
                                     edges: Edges,
                                     previousEdges: PreviousPoints,
                                     whileStatement: WhileStatement
                                 )(using summaries: CallSummaries): ResultPoints = {
  val programPoint = createProgramPoint(edges, previousEdges, StatementPoint(whileStatement))

  val resultPoints = analyseBody(edges, Set((programPoint, whileStatement.condition)), whileStatement.body)

  for ((previousPoint, edge) <- resultPoints.previousPoints) {
    addEdge(edges, previousPoint, programPoint, edge)
  }

  ResultPoints(Set((programPoint, whileStatement.condition.negate)), resultPoints.returnPoints, resultPoints.throwPoints)
}

private def analyseReturnStatement(
                                      edges: Edges,
                                      previousEdges: PreviousPoints,
                                      returnStatement: ReturnStatement
                                  ): ResultPoints = {
  val programPoint = createProgramPoint(edges, previousEdges, StatementPoint(returnStatement))

  ResultPoints(Set.empty, Set((programPoint, BooleanConstant(true))))
}

private def analyseThrowStatement(
                                     edges: Edges,
                                     previousEdges: PreviousPoints,
                                     throwStatement: ThrowStatement
                                 ): ResultPoints = {
  val programPoint = createProgramPoint(edges, previousEdges, StatementPoint(throwStatement))

  ResultPoints(Set.empty, Set.empty, Map(throwStatement.exceptionType -> Set((programPoint, BooleanConstant(true)))))
}

private def analyseTryStatement(
                                   edges: Edges,
                                   previousEdges: PreviousPoints,
                                   tryStatement: TryStatement
                               )(using summaries: CallSummaries): ResultPoints = {
  val tryResult = analyseBody(edges, previousEdges, tryStatement.body)

  var remaining = tryResult.throwPoints
  var normalPoints = tryResult.previousPoints
  var returnPoints = tryResult.returnPoints
  var fromHandlers: ThrowPoints = Map.empty // exceptions levées dans un catch
  var seenTypes = Set.empty[String]    // types déjà traités


  tryStatement.handlers.foreach { handler =>
    if (!seenTypes.contains(handler.exceptionType)) {  // trier les types d'exception (pour ne pas analyser deux fois le même type)
      seenTypes += handler.exceptionType

      remaining.get(handler.exceptionType) match {
        case Some(points) if points.nonEmpty =>   // le type d'exception est levé dans le try
          val handlerResult = analyseBody(edges, points, handler.body)
          normalPoints ++= handlerResult.previousPoints
          returnPoints ++= handlerResult.returnPoints
          fromHandlers = mergeThrowPoints(fromHandlers, handlerResult.throwPoints)
          remaining -= handler.exceptionType    // type d'exception est rattrapé, on le supprime de la liste des exceptions levées
        case _ => ()  // jamais levé, on ne fait rien

      }
    }
  }

  ResultPoints(normalPoints, returnPoints, mergeThrowPoints(remaining, fromHandlers))
}

private def analyseAssertStatement(edges: Edges,

                                   previousEdges: PreviousPoints,
                                   assertStatement: AssertStatement
                                  ): ResultPoints = {
  val programPoint = createProgramPoint(edges, previousEdges, StatementPoint(assertStatement))

  ResultPoints(
    Set((programPoint, assertStatement.condition)), // scenario normal
    Set.empty,

    Map("AssertionFailure" -> Set((programPoint, assertStatement.condition.negate))) // scenario échec
  )
}