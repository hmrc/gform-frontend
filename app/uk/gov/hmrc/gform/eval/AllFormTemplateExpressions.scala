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
import uk.gov.hmrc.gform.sharedmodel.formtemplate._
import uk.gov.hmrc.gform.sharedmodel.formtemplate.destinations.{ Destination, PrintSection }
import uk.gov.hmrc.gform.sharedmodel.formtemplate.destinations.Destinations.{ DestinationList, DestinationPrint }

/*
 * Extracts metadata for all expressions of FormTemplate.
 * This doesn't include expressions in sections
 */
object AllFormTemplateExpressions extends ExprExtractorHelpers {
  def apply(formTemplate: FormTemplate): Set[ExprMetadata] = {
    val emailExprs: List[Expr] =
      fromOptionF(formTemplate.emailParameters)(
        _.toList.flatMap(emailParameter => fromSmartStrings(emailParameter.value))
      )
    val summarySectionExprs: List[Expr] = {
      val SummarySection(title, _, header, footer, continueLabel, _, _, _, _, _, _, _, _) = formTemplate.summarySection

      continueLabel.fold(fromSmartStrings(title, header, footer)) { cl =>
        fromSmartStrings(title, header, footer, cl)
      }
    }

    def fromPage(page: Page): List[ExprMetadata] =
      page.allFields.flatMap(AllFormComponentExpressions.unapply).flatten ++
        toPlainExprs(
          fromSmartStrings(page.title),
          fromOption(
            page.description,
            page.shortName,
            page.continueLabel
          )
        )

    def fromEnrolmentOutcome(enrolmentOutcome: EnrolmentOutcome): List[ExprMetadata] =
      List(enrolmentOutcome.title, enrolmentOutcome.content).flatMap(ss =>
        toPlainExprs(fromSmartStrings(enrolmentOutcome.title))
      )

    def fromEnrolmentOutcomes(enrolmentOutcomes: EnrolmentOutcomes): List[ExprMetadata] =
      List(
        enrolmentOutcomes.notMatchedPage,
        enrolmentOutcomes.alreadyLinkedPage,
        enrolmentOutcomes.successPage,
        enrolmentOutcomes.insufficientCredentialsPage
      )
        .flatMap(fromEnrolmentOutcome)

    def fromAuth: List[ExprMetadata] = formTemplate.authConfig match {
      case HasEnrolmentSection(_, enrolmentSection, _, _, enrolmentOutcomes) =>
        fromPage(enrolmentSection.toPage) ++
          toPlainExprs(
            enrolmentSection.identifiers.map(_.value.expr).toList,
            enrolmentSection.verifiers.map(_.value.expr)
          ) ++ fromEnrolmentOutcomes(enrolmentOutcomes)
      case _ => Nil
    }

    def fromDestinationList(destinationList: DestinationList): List[ExprMetadata] = {

      def fromDestination(destination: Destination): List[Expr] = destination match {
        case d: Destination.HmrcDms                => d.customerId.expr :: Nil
        case d: Destination.SubmissionConsolidator => d.customerId.expr :: Nil
        case d: Destination.HandlebarsHttpApi      => Nil
        case d: Destination.AsyncHandlebarsHttpApi => Nil
        case d: Destination.StateTransition        => Nil
        case d: Destination.Log                    => Nil
        case d: Destination.Email                  => Nil
        case d: Destination.DataStore              => Nil
        case d: Destination.InfoArchive =>
          List(d.utr, d.nino, d.postalCode, Some(d.paymentReference)).flatten.map(_.expr)
        case d: Destination.PegaApi => d.caseId.expr :: Nil
        case d: Destination.NiRefundClaimApi =>
          List(
            Some(d.bankAccountName),
            Some(d.sortCode),
            Some(d.accountNumber),
            d.rollNumber,
            Some(d.refundClaimReference),
            Some(d.nino)
          ).flatten.map(_.expr)
        case d: Destination.NRSOrchestrator =>
          d.searchKeys.values.toList.map(_.expr)
      }

      def fromDestinations(destinations: NonEmptyList[Destination]): List[ExprMetadata] =
        toPlainExprs(destinations.toList.flatMap(fromDestination))
      def fromDeclarationSection(declaration: DeclarationSection): List[ExprMetadata] = fromPage(declaration.toPage)
      def fromAcknowledgementSection(acknowledgement: AcknowledgementSection): List[ExprMetadata] =
        fromPage(acknowledgement.toPage) ++
          toPlainExprs(fromSmartStrings(acknowledgement.htmlReceiptHeader.toList: _*))

      fromDestinations(destinationList.destinations) ++
        destinationList.declarationSection.toList.flatMap(fromDeclarationSection) ++
        fromAcknowledgementSection(destinationList.acknowledgementSection)
    }
    def fromDestinationPrint(destinationPrint: DestinationPrint): List[ExprMetadata] = {
      def fromPage(page: PrintSection.Page): List[Expr] = fromSmartStrings(page.title, page.instructions)
      def fromPdf(pdf: PrintSection.Pdf): List[Expr] = fromSmartStrings(pdf.header, pdf.footer)
      def fromPdfNotification(pdf: PrintSection.PdfNotification): List[Expr] = fromSmartStrings(pdf.header, pdf.footer)
      val DestinationPrint(page, pdf, pdfNotification) = destinationPrint
      toPlainExprs(
        fromPage(page),
        fromPdf(pdf),
        fromOptionF(pdfNotification)(fromPdfNotification)
      )
    }

    val destinationsExprs: List[ExprMetadata] =
      formTemplate.destinations.fold(fromDestinationList)(fromDestinationPrint)

    (toPlainExprs(emailExprs, summarySectionExprs) ++ destinationsExprs ++ fromAuth).toSet
  }
}
