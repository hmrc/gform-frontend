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

import munit.FunSuite
import play.api.libs.json.Json
import uk.gov.hmrc.gform.sharedmodel.formtemplate._

class SpreadsheetRowSubstituterSuite extends FunSuite {

  private val upload = FormComponentId("upload")
  private val other = FormComponentId("other")
  private val row = Map("amount" -> "10", "name" -> "Bob")

  test("binds columns of the given upload to cell values") {
    val cond: BooleanExpr =
      And(
        GreaterThan(SpreadsheetColumnCtx(upload, "amount"), Constant("5")),
        Equals(SpreadsheetColumnCtx(upload, "name"), FormCtx(FormComponentId("expected")))
      )

    assertEquals(
      SpreadsheetRowSubstituter(upload, row, cond),
      And(
        GreaterThan(Constant("10"), Constant("5")),
        Equals(Constant("Bob"), FormCtx(FormComponentId("expected")))
      )
    )
  }

  test("missing column becomes empty constant, other uploads are untouched") {
    val cond: BooleanExpr = Or(
      Equals(SpreadsheetColumnCtx(upload, "missing"), Constant("")),
      Equals(SpreadsheetColumnCtx(other, "amount"), Constant("1"))
    )

    assertEquals(
      SpreadsheetRowSubstituter(upload, row, cond),
      Or(Equals(Constant(""), Constant("")), Equals(SpreadsheetColumnCtx(other, "amount"), Constant("1")))
    )
  }

  test("binds columns nested inside typed, if-else and date expressions") {
    val cond: BooleanExpr =
      Equals(
        IfElse(IsTrue, Typed(SpreadsheetColumnCtx(upload, "amount"), ExplicitExprType.Text), Constant("0")),
        Constant("1")
      )

    assertEquals(
      SpreadsheetRowSubstituter(upload, row, cond),
      Equals(IfElse(IsTrue, Typed(Constant("10"), ExplicitExprType.Text), Constant("0")), Constant("1"))
    )
  }

  test("CountIf survives JSON round trip and exposes referenced ids") {
    val expr: Expr = CountIf(upload, GreaterThan(SpreadsheetColumnCtx(upload, "amount"), FormCtx(other)))
    assertEquals(Json.toJson(expr).as[Expr], expr)
    assertEquals(expr.allFormComponentIds().toSet, Set(upload, other))
  }

  test("binds date columns to exact dates, leaving unparseable cells unbound") {
    val col = SpreadsheetColumnDateCtx(upload, "start")
    val cond: BooleanExpr = DateBefore(col, DateValueExpr(TodayDateExprValue))

    assertEquals(
      SpreadsheetRowSubstituter(upload, Map("start" -> "5/3/2024"), cond),
      DateBefore(DateValueExpr(ExactDateExprValue(2024, 3, 5)), DateValueExpr(TodayDateExprValue))
    )
    assertEquals(SpreadsheetRowSubstituter(upload, Map("start" -> "nope"), cond), cond)
    assertEquals(SpreadsheetRowSubstituter(upload, Map.empty[String, String], cond), cond)
  }

  test("date column is visible to dependency collection") {
    val expr: Expr =
      CountIf(upload, DateAfter(SpreadsheetColumnDateCtx(upload, "start"), DateFormCtxVar(FormCtx(other))))
    assertEquals(expr.allFormComponentIds().toSet, Set(upload, other))
    assertEquals(Json.toJson(expr).as[Expr], expr)
  }
}
