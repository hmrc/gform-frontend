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

package uk.gov.hmrc.gform.gform

import uk.gov.hmrc.gform.sharedmodel.DataRetrieveId
import uk.gov.hmrc.gform.sharedmodel.formtemplate._

class BooleanExprUpdater(
  index: Int,
  baseIds: List[FormComponentId],
  baseDataRetrieveIds: List[DataRetrieveId],
  scope: ExprScope
) {

  private def expandExpr(expr: Expr): Expr =
    ExprUpdater(ScopedExpr(expr, scope), index, baseIds, baseDataRetrieveIds).expr
  private def expandFormCtx(formCtx: FormCtx): FormCtx =
    ExprUpdater.formCtx(formCtx, index, baseIds, baseDataRetrieveIds, scope)
  private def expandDateExpr(dateExpr: DateExpr): DateExpr = dateExpr match {
    case de @ DateValueExpr(value: DateExprValue) => de
    case SpreadsheetColumnDateCtx(fcId, column)   => SpreadsheetColumnDateCtx(fcId, column)
    case DateFormCtxVar(formCtx: FormCtx)         => DateFormCtxVar(expandFormCtx(formCtx))
    case DateExprWithOffset(dExpr: DateExpr, offset: OffsetYMD) =>
      DateExprWithOffset(expandDateExpr(dExpr), offset)
    case HmrcTaxPeriodCtx(formCtx: FormCtx, _) => DateFormCtxVar(expandFormCtx(formCtx))
    case DataRetrieveDateCtx(id, attribute)    => DataRetrieveDateCtx(id.withIndex(index), attribute)
    case DateIfElse(cond, field1, field2)      => DateIfElse(apply(cond), expandDateExpr(field1), expandDateExpr(field2))
    case DateOrElse(field1, field2)            => DateOrElse(expandDateExpr(field1), expandDateExpr(field2))
    case DateConstructExpr(dm, year)           => DateConstructExpr(dm, expandExpr(year))
    case EarliestOf(exprs)                     => EarliestOf(exprs.map(expandDateExpr))
    case LatestOf(exprs)                       => LatestOf(exprs.map(expandDateExpr))
  }
  def apply(booleanExpr: BooleanExpr): BooleanExpr = booleanExpr match {
    case Equals(left, right)              => Equals(expandExpr(left), expandExpr(right))
    case GreaterThan(left, right)         => GreaterThan(expandExpr(left), expandExpr(right))
    case GreaterThanOrEquals(left, right) => GreaterThanOrEquals(expandExpr(left), expandExpr(right))
    case LessThan(left, right)            => LessThan(expandExpr(left), expandExpr(right))
    case LessThanOrEquals(left, right)    => LessThanOrEquals(expandExpr(left), expandExpr(right))
    case Not(e)                           => Not(apply(e))
    case Or(left, right)                  => Or(apply(left), apply(right))
    case And(left, right)                 => And(apply(left), apply(right))
    case Contains(formCtx, expr)          => Contains(expandFormCtx(formCtx), expandExpr(expr))
    case In(expr, dataSource)             => In(expandExpr(expr), dataSource)
    case HasAnswer(left, right)           => HasAnswer(expandFormCtx(left), expandFormCtx(right))
    case MatchRegex(expr, regex)          => MatchRegex(expandExpr(expr), regex)
    case DateAfter(left, right)           => DateAfter(expandDateExpr(left), expandDateExpr(right))
    case DateBefore(left, right)          => DateBefore(expandDateExpr(left), expandDateExpr(right))
    case First(formCtx)                   => First(expandFormCtx(formCtx))
    case DuplicateExists(fieldList)       => DuplicateExists(fieldList.map(expandFormCtx))
    case otherwise                        => otherwise
  }
}

object BooleanExprUpdater {
  def apply(
    booleanExpr: ScopedBooleanExpr,
    index: Int,
    baseIds: List[FormComponentId],
    baseDataRetrieveIds: List[DataRetrieveId]
  ): ScopedBooleanExpr =
    booleanExpr.map(be => new BooleanExprUpdater(index, baseIds, baseDataRetrieveIds, booleanExpr.scope)(be))
}
