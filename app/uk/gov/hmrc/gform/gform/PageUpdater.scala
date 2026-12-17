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
import uk.gov.hmrc.gform.sharedmodel.{ DataRetrieve, SmartString }
import cats.data.NonEmptyList

class PageUpdater(
  page: Page,
  index: Int,
  baseIds: List[FormComponentId],
  dataRetrieveIds: List[DataRetrieveId]
) {
  private def expandBooleanExpr(booleanExpr: ScopedBooleanExpr): ScopedBooleanExpr =
    BooleanExprUpdater(booleanExpr, index, baseIds, dataRetrieveIds)

  private def expandIncludeIf(includeIf: IncludeIf) = IncludeIf(expandBooleanExpr(includeIf.booleanExpr))

  private def expandRemoveItemIf(removeItemIf: RemoveItemIf) = RemoveItemIf(
    expandBooleanExpr(removeItemIf.booleanExpr)
  )

  private def expandDataRetrieve(dataRetrieve: DataRetrieve) =
    DataRetrieveUpdater(dataRetrieve, index, baseIds, dataRetrieveIds)

  private def expandSmartString(smartString: SmartString) = smartString.expand(index, baseIds, dataRetrieveIds)

  private def expandConfirmation(confirmation: Confirmation) = confirmation.copy(
    question = new FormComponentUpdater(confirmation.question, index, baseIds, dataRetrieveIds).updatedWithId,
    redirects = confirmation.redirects
      .map(_.map { r =>
        r.copy(pageId = r.pageId.withIndex(index), `if` = expandIncludeIf(r.`if`))
      }),
    fieldsConfirmed = confirmation.fieldsConfirmed.map(_.map { formComponentId =>
      formComponentId.withIndex(index)
    }),
    expressionsConfirmed = confirmation.expressionsConfirmed.map(_.map { expr =>
      expr.map(e => new ExprUpdater(index, baseIds, dataRetrieveIds, expr.scope).expandExpr(e))
    })
  )

  def updated: Page =
    page.copy(
      title = expandSmartString(page.title),
      id = page.id.map(id => id.withIndex(index)),
      description = page.description.map(expandSmartString),
      shortName = page.shortName.map(expandSmartString),
      caption = page.caption.map(expandSmartString),
      includeIf = page.includeIf.map(expandIncludeIf),
      fields = page.fields.map { field =>
        new FormComponentUpdater(field, index, baseIds, dataRetrieveIds).updatedWithId
      },
      continueLabel = page.continueLabel.map(expandSmartString),
      instruction = page.instruction.map(i => i.copy(name = i.name.map(expandSmartString))),
      dataRetrieve = NonEmptyList.fromList(page.dataRetrieves().map(expandDataRetrieve)),
      confirmation = page.confirmation.map(expandConfirmation),
      removeItemIf = page.removeItemIf.map(expandRemoveItemIf),
      notRequiredIf = page.notRequiredIf.map(expandIncludeIf),
      validators = page.validators.map(_.map { validator =>
        validator.copy(
          validIf = ValidIf(expandBooleanExpr(validator.validIf.booleanExpr)),
          fieldIds = validator.fieldIds.map(_.withIndex(index)),
          ariaLabel = expandSmartString(validator.ariaLabel),
          errorMessage = expandSmartString(validator.errorMessage)
        )
      })
    )
}

object PageUpdater {
  def apply(
    page: Page,
    index: Int,
    baseIds: List[FormComponentId],
    dataRetrieveIds: List[DataRetrieveId]
  ): Page =
    new PageUpdater(page, index, baseIds, dataRetrieveIds).updated
}
