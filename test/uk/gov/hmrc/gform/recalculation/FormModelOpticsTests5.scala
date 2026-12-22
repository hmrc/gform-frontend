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

import uk.gov.hmrc.gform.bulkupload.BulkUploadResult
import uk.gov.hmrc.gform.recalculation.EvaluationStatus.{ Empty, Hidden, StringResult }
import uk.gov.hmrc.gform.sharedmodel.VariadicValue.{ Many, One }
import uk.gov.hmrc.gform.sharedmodel.form.ThirdPartyData
import uk.gov.hmrc.gform.sharedmodel.formtemplate.{ ColumnId, FormComponentId }

object FormModelOpticsTests5 extends DependencyGraphFixture {

  private def employeesUpload(rows: List[Map[ColumnId, String]]): EvaluationContext =
    EvaluationContext.empty.copy(
      thirdPartyData = ThirdPartyData.empty.copy(
        bulkUploadLookup = Some(Map(FormComponentId("employeesFile") -> BulkUploadResult.Ok(rows)))
      )
    )

  private def employee(
    name: String,
    isCurrentlyEmployed: String,
    empDob: String = "",
    empAge: String = ""
  ): Map[ColumnId, String] =
    Map(
      ColumnId("empName")             -> name,
      ColumnId("isCurrentlyEmployed") -> isCurrentlyEmployed,
      ColumnId("empDob")              -> empDob,
      ColumnId("empAge")              -> empAge
    )

  val data = List(
    (
      MongoUserData(),
      List("n0", "n1"),
      EvaluationContext.empty.copy(
        thirdPartyData = ThirdPartyData.empty.copy(
          bulkUploadLookup = Some(
            Map(
              FormComponentId("employeesFile") -> BulkUploadResult.Ok(
                List(
                  employee("A", "Y", "1/1/1980", "45"),
                  employee("B", "N", "1/1/1970", "55"),
                  employee("C", "Y", "15/6/1990", "35"),
                  employee("D", "Y", "1/2/1975", "51"),
                  employee("E", "N")
                )
              )
            )
          )
        )
      ),
      AnswerMap(),
      List(
        "Employed: 3, Young: 2, Not employed: 2, Total: 5",
        "<p>Employed: 3, Young: 2, Not employed: 2, Total: 5</p>"
      ),
      "countif-bulk-upload.json countIf over spreadsheet columns"
    ),
    (
      MongoUserData(),
      List("n0", "n1"),
      EvaluationContext.empty,
      AnswerMap(),
      List(
        "Employed: 0, Young: 0, Not employed: 0, Total: 0",
        "<p>Employed: 0, Young: 0, Not employed: 0, Total: 0</p>"
      ),
      "countif-bulk-upload.json countIf with no upload"
    ),
    (
      MongoUserData(
        "1_addAnotherEmployee" -> Many(List("0")),
        "1_employeeName"       -> One("Bob"),
        "1_employeeAge"        -> One("60"),
        "2_addAnotherEmployee" -> Many(List("0")),
        "2_employeeName"       -> One("Alice"),
        "2_employeeAge"        -> One("70"),
        "3_addAnotherEmployee" -> Many(List("0")),
        "3_employeeName"       -> One("Bob"),
        "3_employeeAge"        -> One("40"),
        "4_addAnotherEmployee" -> Many(List("1")),
        "4_employeeName"       -> One("Bob"),
        "4_employeeAge"        -> One("51")
      ),
      List("ap0.1.0", "ar0.1", "ap0.2.0", "ar0.2", "ap0.3.0", "ar0.3", "ap0.4.0", "ar0.4", "n1"),
      EvaluationContext.empty,
      AnswerMap(),
      List(
        "Bob",
        "Bob",
        "<p>Bob</p>",
        "Alice",
        "Alice",
        "<p>Alice</p>",
        "Bob",
        "Bob",
        "<p>Bob</p>",
        "Bob",
        "Bob",
        "<p>Bob</p>",
        "Bob over 50: 2, Over 50: 3",
        "<p>Bob over 50: 2, Over 50: 3</p>"
      ),
      "countif-atl.json countIf over addToList fields"
    ),
    (
      MongoUserData(
        "employedNote" -> One("Some note")
      ),
      List("n0", "n1", "n2"),
      employeesUpload(List(employee("A", "Y"), employee("B", "Y"), employee("C", "N"), employee("D", "Y"))),
      AnswerMap(
        "employeesFile" -> Empty,
        "employedNote"  -> StringResult("Some note")
      ),
      List(
        "More than 2 employed: 3",
        "<p>More than 2 employed: 3</p>",
        "Total: 4",
        "<p>Total: 4</p>"
      ),
      "countif-include-if.json page is shown when countIf in its includeIf is true"
    ),
    (
      MongoUserData(
        "employedNote" -> One("Some note")
      ),
      List("n0", "n1", "n2"),
      employeesUpload(List(employee("A", "Y"), employee("B", "N"), employee("C", "N"), employee("D", "Y"))),
      AnswerMap(
        "employeesFile" -> Empty,
        "employedNote"  -> Hidden
      ),
      List(
        "Total: 4",
        "<p>Total: 4</p>"
      ),
      "countif-include-if.json page is hidden when countIf in its includeIf is false"
    )
  )
}
