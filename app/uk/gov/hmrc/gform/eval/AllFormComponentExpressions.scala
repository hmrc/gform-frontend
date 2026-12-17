/*
 * Copyright 2023 HM Revenue & Customs
 *
 * Licensed under the Apache License, Version 2.0 (the "License");
 * you may not use this file except in compliance with the License.
 * You may obtain a copy of the License at
 *
 *     http://www.apache.org/licenses/LICENSE-2.0
 *
 * Unless required by applicable law or agreed to in writing, software
 * distributed under the License is distributed on an "AS IS" BASIS,
 * WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
 * See the License for the specific language governing permissions and
 * limitations under the License.
 */

package uk.gov.hmrc.gform.eval

import cats.data.NonEmptyList
import uk.gov.hmrc.gform.sharedmodel.SmartString
import uk.gov.hmrc.gform.sharedmodel.formtemplate.SelectionCriteriaValue._
import uk.gov.hmrc.gform.sharedmodel.formtemplate._

/*
 * Extracts metadata for all expressions of FormComponent.
 * This assume that RevealingChoice's and Group's fields (ie. nested FormComponents) are being expanded.
 */
object AllFormComponentExpressions extends ExprExtractorHelpers {
  def unapply(fc: FormComponent): Option[List[ExprMetadata]] = {

    def fromRcElements(revealingChoiceElements: List[RevealingChoiceElement]): List[ExprMetadata] =
      revealingChoiceElements.flatMap { case RevealingChoiceElement(choice, _, _) =>
        // We don't need to do anything about revealingFields, since they are expanded, see FormModelExpander[DependencyGraphVerification]
        toPlainExprs(choice.label.allInterpolations.map(_.expr))
      }

    def fromGroup(group: Group): List[ExprMetadata] = {
      // We don't need to do anything about fields, since they are expanded, see FormModelExpander[DependencyGraphVerification]
      val Group(_, _, _, repeatLabel, repeatAddAnotherText) = group

      val exprs = fromOption(repeatLabel, repeatAddAnotherText)
      toPlainExprs(exprs)
    }

    def fromList(list: List[SmartString]): List[Expr] = list.flatMap(_.allInterpolations.map(_.expr))

    def fromNel(nel: NonEmptyList[SmartString]): List[Expr] = fromList(nel.toList)

    val fcExprs: List[Expr] =
      fc.label.allInterpolations.map(_.expr) ++
        fromOption(
          fc.helpText,
          fc.shortName,
          fc.instruction.flatMap(_.name),
          fc.errorShortName,
          fc.errorShortNameStart,
          fc.errorExample
        )

    val fcSelfRefferingExprs: List[Expr] =
      fromOption(fc.errorMessage) ++
        fc.validators.flatMap(_.errorMessage.allInterpolations.map(_.expr))

    def fcLookupExpr(selectionCriteria: Option[List[SelectionCriteria]]): List[ExprMetadata] =
      selectionCriteria.fold(List.empty[ExprMetadata]) { selectionCriterias =>
        toPlainExprs(
          selectionCriterias collect {
            case SelectionCriteria(_, SelectionCriteriaExpr(expr))         => expr.expr
            case SelectionCriteria(_, SelectionCriteriaReference(expr, _)) => expr.expr
          }
        )
      }

    val componentTypeExprs: List[ExprMetadata] = fc match {
      case IsText(Text(Lookup(_, sc), _, _, _, _, _, _, _, _)) => fcLookupExpr(sc)
      case IsGroup(group)                                      => fromGroup(group)
      case IsRevealingChoice(RevealingChoice(options, _))      => fromRcElements(options)
      case IsChoice(Choice(_, options, _, _, optionHelpText, _, _, _, _, _, _, remainingInfo)) =>
        toPlainExprs(
          fromList(options.map(_.label)),
          options.toList.flatMap(_.hint.toList.flatMap(_.allInterpolations.map(_.expr))),
          optionHelpText.fold(List.empty[Expr])(fromNel)
        ) ++ remainingInfo.toList.flatMap(component => unapply(component).getOrElse(Nil))
      case IsInformationMessage(InformationMessage(_, infoText, valueSummary)) =>
        toPlainExprs(
          infoText.allInterpolations.map(_.expr),
          valueSummary.fold(List.empty[Expr])(_.allInterpolations.map(_.expr))
        )
      case HasExpr(expr) => toPlainExprs(expr.expr :: Nil)
      case IsMiniSummaryList(MiniSummaryList(rows, _, _)) =>
        toPlainExprs(
          (rows.collect { case MiniSummaryRow.ValueRow(Some(key), _, _, _, _) =>
            key.allInterpolations.map(_.expr)
          }).flatten,
          (rows.collect { case MiniSummaryRow.SmartStringRow(Some(key), v, _, _, _) =>
            (key.allInterpolations ++ v.allInterpolations).map(_.expr)
          }).flatten,
          rows.collect { case MiniSummaryRow.ValueRow(_, MiniSummaryListValue.AnyExpr(e), _, _, _) => e.expr },
          rows.collect { case MiniSummaryRow.ValueRow(_, MiniSummaryListValue.Reference(e), _, _, _) => FormCtx(e) }
        )

      case IsTableComp(TableComp(header, rows, summaryValue, _, _, _, _)) =>
        toPlainExprs(
          (for {
            row   <- rows
            value <- row.values
            expr  <- value.value.allInterpolations.map(_.expr)
          } yield expr),
          header.flatMap(_.label.allInterpolations.map(_.expr)),
          summaryValue.allInterpolations.map(_.expr)
        )
      case IsOverseasAddress(OverseasAddress(_, _, _, Some(e), _, _)) => toPlainExprs(e.expr :: Nil)
      case IsAddress(Address(_, _, _, Some(e)))                       => toPlainExprs(e.expr :: Nil)
      case _                                                          => Nil
    }

    val allExprs: List[ExprMetadata] =
      toPlainExprs(fcExprs) ++
        toSelfReferringExprs(fc.id, fcSelfRefferingExprs) ++
        componentTypeExprs

    Some(allExprs).filter(_.nonEmpty)
  }
}
