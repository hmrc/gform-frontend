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

package uk.gov.hmrc.gform.views.hardcoded.pages.partials

import munit.FunSuite
import org.jsoup.Jsoup
import play.api.i18n.{ Lang, Messages }
import play.api.mvc.AnyContentAsEmpty
import play.api.test.FakeRequest
import play.api.test.Helpers
import play.twirl.api.Html
import uk.gov.hmrc.gform.sharedmodel.{ ExampleData, LangADT }
import uk.gov.hmrc.gform.sharedmodel.formtemplate.destinations.Destinations.DestinationList

class AcknowledgementSuite extends FunSuite with ExampleData {

  private val messagesApi = Helpers.stubMessagesApi(
    Map(
      "en" -> Map(
        "ack.beforeYouGo"   -> "Before you go",
        "ack.feedbackText1" -> "Your feedback helps us make our service better.",
        "ack.feedbackLink"  -> "Take a short survey",
        "ack.feedbackText2" -> "to share your feedback on this service."
      )
    )
  )

  implicit private val request: FakeRequest[AnyContentAsEmpty.type] = FakeRequest("GET", "/")
  implicit private val messages: Messages = messagesApi.preferred(Seq(Lang("en")))
  implicit private val lang: LangADT = LangADT.En

  private def renderWith(destinationListOverride: DestinationList): org.jsoup.nodes.Document = {
    val formTemplate = buildFormTemplate(destinationListOverride, allSections)
    val rendered = uk.gov.hmrc.gform.views.html.hardcoded.pages.partials.acknowledgement(
      formTemplateId = formTemplateId,
      snippets = Nil,
      acknowledgementPanel = Html(""),
      heading = "Acknowledgement",
      formTemplate = formTemplate,
      frontendAppConfig = frontendAppConfig,
      accessCode = None,
      showAcknowledgementPanel = false
    )
    Jsoup.parse(rendered.body)
  }

  test(
    "acknowledgement partial should render feedback content and link to exitSurvey route when feedback link is enabled"
  ) {
    val destinations = destinationList.copy(
      acknowledgementSection = ackSection.copy(displayFeedbackLink = true)
    )

    val doc = renderWith(destinations)
    val expectedHref = uk.gov.hmrc.gform.gform.routes.AcknowledgementController.exitSurvey(formTemplateId, None).url
    val feedbackLink = doc.select("a.govuk-link[href*=\"/exit-survey/\"]").first()

    assertEquals(doc.select("h2.govuk-heading-m").text(), "Before you go")
    assert(clue(doc.text()).contains("Your feedback helps us make our service better."))
    assert(clue(doc.text()).contains("to share your feedback on this service."))
    assert(feedbackLink != null)
    assertEquals(feedbackLink.text(), "Take a short survey")
    assertEquals(feedbackLink.attr("href"), expectedHref)
  }

  test(
    "acknowledgement partial should not render feedback content when feedback link is disabled"
  ) {
    val destinations = destinationList.copy(
      acknowledgementSection = ackSection.copy(displayFeedbackLink = false)
    )

    val doc = renderWith(destinations)

    assertEquals(doc.select("h2.govuk-heading-m").text(), "")
    assertEquals(doc.select("a.govuk-link[href*=\"/exit-survey/\"]").size(), 0)
    assert(!clue(doc.text()).contains("Your feedback helps us make our service better."))
    assert(!clue(doc.text()).contains("Take a short survey"))
    assert(!clue(doc.text()).contains("to share your feedback on this service."))
  }
}
