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

package uk.gov.hmrc.gform.config

import cats.data.NonEmptyList
import munit.FunSuite
import org.typelevel.ci._
import play.api.ApplicationLoader.Context
import play.api.Mode
import play.api.i18n.Lang
import uk.gov.hmrc.hmrcfrontend.config.{ AccessibilityStatementConfig, TrackingConsentConfig }
import uk.gov.hmrc.hmrcfrontend.views.html.helpers.HmrcTrackingConsentSnippet

class FrontendAppConfigSuite extends FunSuite {

  private val context = Context.create(play.api.Environment.simple(mode = Mode.Test))
  private val baseConfiguration = context.initialConfiguration

  private val defaultRouteToSwitchLanguageDataChange =
    uk.gov.hmrc.gform.gform.routes.LanguageSwitchController.switchToLanguageDataChange _
  private val defaultRouteToSwitchLanguageNoDataChange =
    uk.gov.hmrc.gform.gform.routes.LanguageSwitchController.switchToLanguageNoDataChange _

  private def mkFrontendAppConfig(): FrontendAppConfig =
    FrontendAppConfig(
      albAdminIssuerUrl = "",
      governmentGatewaySignInUrl = "http://localhost:9949/auth-login-stub/gg-sign-in",
      gformFrontendBaseUrl = "http://localhost",
      betaFeedbackUrlNoAuth = "beta.feedback.url.no.auth",
      signOutUrl = "http://localhost:9025/loggedout",
      footerAccessibilityStatementUrl = "",
      authModule = AuthModule(
        JSConfig(false, 0, 0, "", ""),
        JSConfig(false, 0, 0, "", ""),
        JSConfig(false, 0, 0, "", ""),
        JSConfig(false, 0, 0, "", "")
      ),
      availableLanguages = Map("en" -> Lang("en"), "cy" -> Lang("cy")),
      routeToSwitchLanguageDataChange = defaultRouteToSwitchLanguageDataChange,
      routeToSwitchLanguageNoDataChange = defaultRouteToSwitchLanguageNoDataChange,
      trackingConsentSnippet = new HmrcTrackingConsentSnippet(new TrackingConsentConfig(baseConfiguration)),
      emailAuthStaticCodeEmails = Some(NonEmptyList.of(ci"test1@test.com")),
      accessibilityStatementConfig = new AccessibilityStatementConfig(baseConfiguration),
      refreshSessionUrl = "/refresh-session",
      isProd = false,
      configuration = baseConfiguration,
      submittedFormExpiryDays = 7,
      optimizelyUrl = None,
      displaySpecimenWatermark = false
    )

  test("getBasGatewayFrontendSignOutUrl should append continue URL query parameter when provided") {
    val config = mkFrontendAppConfig()

    val result = config.getBasGatewayFrontendSignOutUrl(Some("/feedback/GFORMS.AAA999"))

    assertEquals(
      result,
      "/bas-gateway/sign-out-without-state?continue=/feedback/GFORMS.AAA999"
    )
  }

  test("getBasGatewayFrontendSignOutUrl should not append continue URL query parameter when not provided") {
    val config = mkFrontendAppConfig()

    val result = config.getBasGatewayFrontendSignOutUrl()

    assertEquals(result, "/bas-gateway/sign-out-without-state")
  }
}
