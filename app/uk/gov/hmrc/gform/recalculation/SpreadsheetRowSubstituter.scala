/*
 * Copyright 2026 HM Revenue & Customs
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

package uk.gov.hmrc.gform.recalculation

import java.time.LocalDate
import scala.util.Try
import uk.gov.hmrc.gform.bulkupload.BulkUploadConstant
import uk.gov.hmrc.gform.sharedmodel.formtemplate._

/** Binds a single spreadsheet row to the condition of a [[CountIf]].
  *
  * Every [[SpreadsheetColumnCtx]] referring to `formComponentId` is replaced by a [[Constant]] holding the cell value of
  * the given row (empty string, if the row has no such column). Nested [[CountIf]] for the same
  * `formComponentId` is left untouched, since its own columns are bound to its own rows.
  */
object SpreadsheetRowSubstituter {

  def apply(formComponentId: FormComponentId, row: Map[String, String], booleanExpr: BooleanExpr): BooleanExpr =
    new Binder(formComponentId, row).booleanExpr(booleanExpr)

  private class Binder(formComponentId: FormComponentId, row: Map[String, String]) {

    def expr(e: Expr): Expr = e match {
      case SpreadsheetColumnCtx(`formComponentId`, column) => Constant(row.getOrElse(column, ""))
      case Add(f1, f2)                                     => Add(expr(f1), expr(f2))
      case Multiply(f1, f2)                                => Multiply(expr(f1), expr(f2))
      case Subtraction(f1, f2)                             => Subtraction(expr(f1), expr(f2))
      case Divide(f1, f2)                                  => Divide(expr(f1), expr(f2))
      case HideZeroDecimals(f)                             => HideZeroDecimals(expr(f))
      case IfElse(cond, f1, f2)                            => IfElse(booleanExpr(cond), expr(f1), expr(f2))
      case Else(f1, f2)                                    => Else(expr(f1), expr(f2))
      case Sum(f)                                          => Sum(expr(f))
      case DateCtx(dateExpr)                               => DateCtx(this.dateExpr(dateExpr))
      case DateFunction(projection)                        => DateFunction(dateProjection(projection))
      case Period(d1, d2, func)                            => Period(expr(d1), expr(d2), func)
      case Between(d1, d2, measurementType)                => Between(expr(d1), expr(d2), measurementType)
      case Typed(f, tpe)                                   => Typed(expr(f), tpe)
      case IndexOfDataRetrieveCtx(ctx, f)                  => IndexOfDataRetrieveCtx(ctx, expr(f))
      case StringOps(f, stringFnc)                         => StringOps(expr(f), stringFnc)
      case Concat(exprs)                                   => Concat(exprs.map(expr))
      case LookupOps(f, lookupFnc)                         => LookupOps(expr(f), lookupFnc)
      case otherwise                                       => otherwise
    }

    def dateProjection(projection: DateProjection): DateProjection = projection match {
      case DateProjection.Day(d)     => DateProjection.Day(dateExpr(d))
      case DateProjection.Month(d)   => DateProjection.Month(dateExpr(d))
      case DateProjection.Year(d)    => DateProjection.Year(dateExpr(d))
      case DateProjection.TaxYear(d) => DateProjection.TaxYear(dateExpr(d))
    }

    // Unparseable or missing dates stay unbound and evaluate to empty
    def dateExpr(d: DateExpr): DateExpr = d match {
      case SpreadsheetColumnDateCtx(`formComponentId`, column) =>
        row
          .get(column)
          .flatMap(cell => Try(LocalDate.parse(cell.trim, BulkUploadConstant.bulkUploadDateFormatter)).toOption)
          .fold[DateExpr](d)(date =>
            DateValueExpr(ExactDateExprValue(date.getYear, date.getMonthValue, date.getDayOfMonth))
          )
      case DateExprWithOffset(dExpr, offset) => DateExprWithOffset(dateExpr(dExpr), offset)
      case DateIfElse(cond, f1, f2)          => DateIfElse(booleanExpr(cond), dateExpr(f1), dateExpr(f2))
      case DateOrElse(f1, f2)                => DateOrElse(dateExpr(f1), dateExpr(f2))
      case DateConstructExpr(dayMonth, year) => DateConstructExpr(dateExpr(dayMonth), expr(year))
      case EarliestOf(exprs)                 => EarliestOf(exprs.map(dateExpr))
      case LatestOf(exprs)                   => LatestOf(exprs.map(dateExpr))
      case otherwise                         => otherwise
    }

    def booleanExpr(b: BooleanExpr): BooleanExpr = b match {
      case Forall(be)                       => Forall(booleanExpr(be))
      case Exists(be)                       => Exists(booleanExpr(be))
      case Equals(left, right)              => Equals(expr(left), expr(right))
      case GreaterThan(left, right)         => GreaterThan(expr(left), expr(right))
      case GreaterThanOrEquals(left, right) => GreaterThanOrEquals(expr(left), expr(right))
      case LessThan(left, right)            => LessThan(expr(left), expr(right))
      case LessThanOrEquals(left, right)    => LessThanOrEquals(expr(left), expr(right))
      case Not(be)                          => Not(booleanExpr(be))
      case Or(left, right)                  => Or(booleanExpr(left), booleanExpr(right))
      case And(left, right)                 => And(booleanExpr(left), booleanExpr(right))
      case Contains(multiValueField, value) => Contains(multiValueField, expr(value))
      case In(value, dataSource)            => In(expr(value), dataSource)
      case MatchRegex(e, regex)             => MatchRegex(expr(e), regex)
      case DateBefore(left, right)          => DateBefore(dateExpr(left), dateExpr(right))
      case DateAfter(left, right)           => DateAfter(dateExpr(left), dateExpr(right))
      case otherwise                        => otherwise
    }
  }
}
