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

package uk.gov.hmrc.gform.gform

import cats.data.NonEmptyList
import munit.FunSuite
import org.typelevel.ci._
import play.api.ApplicationLoader.Context
import play.api.Mode
import play.api.i18n.{ I18nSupport, MessagesApi }
import play.api.test.FakeRequest
import play.api.test.Helpers.{ SEE_OTHER, defaultAwaitTimeout, redirectLocation, status, stubMessagesApi, stubMessagesControllerComponents }
import uk.gov.hmrc.gform.config.{ AuthModule, FrontendAppConfig, JSConfig }
import uk.gov.hmrc.gform.sharedmodel.formtemplate.FormTemplateId
import uk.gov.hmrc.hmrcfrontend.config.{ AccessibilityStatementConfig, TrackingConsentConfig }
import uk.gov.hmrc.hmrcfrontend.views.html.helpers.HmrcTrackingConsentSnippet

import scala.concurrent.ExecutionContext.Implicits.global

class AcknowledgementControllerSuite extends FunSuite {

  private val context = Context.create(play.api.Environment.simple(mode = Mode.Test))
  private val configuration = context.initialConfiguration

  private val i18nSupport: I18nSupport = new I18nSupport {
    override def messagesApi: MessagesApi = stubMessagesApi()
  }

  private def mkFrontendAppConfig(): FrontendAppConfig =
    FrontendAppConfig(
      albAdminIssuerUrl = "",
      governmentGatewaySignInUrl = "http://localhost:9949/auth-login-stub/gg-sign-in",
      gformFrontendBaseUrl = "https://www.tax.service.gov.uk",
      betaFeedbackUrlNoAuth = "beta.feedback.url.no.auth",
      signOutUrl = "http://localhost:9025/loggedout",
      footerAccessibilityStatementUrl = "",
      authModule = AuthModule(
        JSConfig(false, 0, 0, "", ""),
        JSConfig(false, 0, 0, "", ""),
        JSConfig(false, 0, 0, "", ""),
        JSConfig(false, 0, 0, "", "")
      ),
      availableLanguages = Map.empty,
      routeToSwitchLanguageDataChange = (_, _, _) => throw new NotImplementedError("Not needed in this test"),
      routeToSwitchLanguageNoDataChange = _ => throw new NotImplementedError("Not needed in this test"),
      trackingConsentSnippet = new HmrcTrackingConsentSnippet(new TrackingConsentConfig(configuration)),
      emailAuthStaticCodeEmails = Some(NonEmptyList.of(ci"test1@test.com")),
      accessibilityStatementConfig = new AccessibilityStatementConfig(configuration),
      refreshSessionUrl = "/refresh-session",
      isProd = false,
      configuration = configuration,
      submittedFormExpiryDays = 7,
      optimizelyUrl = None,
      displaySpecimenWatermark = false
    )

  private def mkController(frontendAppConfig: FrontendAppConfig): AcknowledgementController =
    new AcknowledgementController(
      i18nSupport = i18nSupport,
      auth = null,
      acknowledgementPdfService = null,
      renderer = null,
      messagesControllerComponents = stubMessagesControllerComponents(),
      frontendAppConfig = frontendAppConfig,
      summaryRenderingService = null
    )

  test(
    "exitSurvey should redirect to BAS sign-out URL with continue built from form template id"
  ) {
    val controller = mkController(mkFrontendAppConfig())

    val result = controller
      .exitSurvey(
        formTemplateId = FormTemplateId("test-id"),
        maybeAccessCode = None
      )
      .apply(FakeRequest())

    assertEquals(status(result), SEE_OTHER)
    assertEquals(
      redirectLocation(result),
      Some("/bas-gateway/sign-out-without-state?continue=/feedback/GFORMS.test-id")
    )
  }
}
