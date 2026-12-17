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

package uk.gov.hmrc.gform.services

import cats.data.NonEmptyList
import org.jsoup.Jsoup
import org.jsoup.select.Elements
import org.mockito.ArgumentMatchersSugar
import org.mockito.scalatest.IdiomaticMockito
import play.api.i18n.{ I18nSupport, Messages, MessagesApi }
import play.api.mvc.{ AnyContentAsEmpty, Request }
import play.api.test.FakeRequest
import uk.gov.hmrc.gform.Helpers.toSmartString
import uk.gov.hmrc.gform.auth.models.Role
import uk.gov.hmrc.gform.bulkupload.BulkUploadResult
import uk.gov.hmrc.gform.config.FileInfoConfig
import uk.gov.hmrc.gform.controllers.{ AuthCacheWithForm }
import uk.gov.hmrc.gform.eval.smartstring.{ RealSmartStringEvaluatorFactory, SmartStringEvaluator }
import uk.gov.hmrc.gform.gform.handlers.FormHandlerResult
import uk.gov.hmrc.gform.gform.{ ExtraInfo, PageUpdater, RenderUnit, SectionRenderingService }
import uk.gov.hmrc.gform.gformbackend.GformConnector
import uk.gov.hmrc.gform.graph.FormTemplateBuilder._
import uk.gov.hmrc.gform.lookup._
import uk.gov.hmrc.gform.models._
import uk.gov.hmrc.gform.models.ids.{ BaseComponentId, IndexedComponentId, ModelComponentId }
import uk.gov.hmrc.gform.objectStore.EnvelopeWithMapping
import uk.gov.hmrc.gform.sharedmodel.VariadicFormData
import uk.gov.hmrc.gform.sharedmodel.email.EmailTemplateId
import uk.gov.hmrc.gform.sharedmodel.form._
import uk.gov.hmrc.gform.sharedmodel.formtemplate.AutoComplete.{ FamilyName, GivenName, Organization }
import uk.gov.hmrc.gform.sharedmodel.formtemplate._
import uk.gov.hmrc.gform.sharedmodel.formtemplate.destinations.Destinations.DestinationList
import uk.gov.hmrc.gform.sharedmodel.{ EmailVerifierService, LangADT, NotChecked }
import uk.gov.hmrc.gform.summary.AddressRecordLookup
import uk.gov.hmrc.gform.upscan.{ UpscanData, UpscanInitiate }
import uk.gov.hmrc.gform.validation.{ ComponentChecker, ComponentField, FieldOk, FormFieldValidationResult, GetEmailCodeFieldMatcher, HtmlFieldId, PageError, ValidationResult, ValidationService, ValidationUtil }
import uk.gov.hmrc.gform.{ FormTemplateKey, Spec }
import uk.gov.hmrc.http.HeaderCarrier

class SectionRenderingServiceSpec extends Spec with ArgumentMatchersSugar with IdiomaticMockito {

  val choiceRuntimeIndexService: ChoiceRuntimeIndexService = new ChoiceRuntimeIndexService()
  val testService =
    new SectionRenderingService(frontendAppConfig, new LookupRegistry(Map.empty), choiceRuntimeIndexService)

  trait TestFixture {

    val mssgApi: MessagesApi = play.api.test.Helpers.stubMessagesApi()

    implicit val messages: Messages = play.api.test.Helpers.stubMessages(mssgApi)

    val i18nSupport: I18nSupport = new I18nSupport {
      override def messagesApi: MessagesApi = mssgApi
    }

    implicit val langADT: LangADT = LangADT.En

    implicit val hc: HeaderCarrier = HeaderCarrier()

    lazy val addToListQuestionComponent: FormComponent = addToListQuestion("addToListQuestion")

    lazy val form: Form = buildForm
    lazy val formTemplate: FormTemplate = buildFormTemplate

    implicit val request: Request[AnyContentAsEmpty.type] =
      FakeRequest().addAttr(FormTemplateKey, FormTemplateContext(formTemplate, None, None, None, None))
    lazy val validationResult = ValidationResult.empty
    lazy val cache = AuthCacheWithForm(
      authContext,
      form,
      FormTemplateContext.basicContext(formTemplate, None),
      Role.Customer,
      Some(accessCode),
      new LookupRegistry(Map())
    )

    lazy val formModelOptics: FormModelOptics =
      FormModelOptics
        .mkFormModelOptics[SectionSelectorType.Normal](
          cache.variadicFormData,
          cache,
          recomputeGraph = false
        )

    lazy val extraInfo: ExtraInfo = ExtraInfo(
      singleton = formModelOptics.formModelRenderPageOptics.formModel.pages.head.asInstanceOf[Singleton],
      maybeAccessCode = Some(accessCode),
      sectionNumber = SectionNumber.Classic.NormalPage(TemplateSectionIndex(0)),
      formModelOptics = formModelOptics,
      formTemplate = formTemplate,
      envelopeId = envelopeId,
      envelope = EnvelopeWithMapping.empty,
      formMaxAttachmentSizeMB = 10,
      retrievals = authContext,
      formLevelHeading = false,
      specialAttributes = Map.empty,
      addressRecordLookup = AddressRecordLookup.from(ThirdPartyData.empty),
      fastForward = List.empty[FastForward],
      bulkUploadLookup = Map.empty[FormComponentId, BulkUploadResult]
    )

    implicit lazy val smartStringEvaluator: SmartStringEvaluator = new RealSmartStringEvaluatorFactory(messages)
      .apply(formModelOptics.formModelVisibilityOptics)
  }

  private val remainingChoiceCases = List(
    ("replace a single remaining option", 1, true, true),
    ("keep radios when two options remain", 2, true, false),
    ("keep legacy single-option radios", 1, false, false),
    ("replace one visible option after includeIf filtering", 3, true, true)
  )

  remainingChoiceCases.foreach { case (description, optionCount, withReplacement, expectInfo) =>
    "htmlFor last remaining choice" should description in new TestFixture {
      lazy val remainingInfo = mkFormComponent(
        "lastOptionInfo",
        InformationMessage(
          StandardInfo,
          uk.gov.hmrc.gform.Helpers
            .toSmartStringExpression("You need to tell us about {0}.", LastOption(FormComponentId("approvalType")))
        )
      )
      lazy val options = (1 to optionCount).toList.map { optionNumber =>
        OptionData.ValueBased(
          uk.gov.hmrc.gform.Helpers.toSmartString(s"Approval type $optionNumber"),
          None,
          if (optionCount == 3 && optionNumber > 1)
            Some(IncludeIf(ScopedBooleanExpr.normal(IsFalse)))
          else None,
          None,
          OptionDataValue.StringBased(s"type$optionNumber"),
          None,
          None
        )
      }
      lazy val approvalChoice = mkFormComponent(
        "approvalType",
        Choice(
          Radio,
          options,
          Vertical,
          Nil,
          None,
          None,
          uk.gov.hmrc.gform.Helpers.toSmartString("or"),
          None,
          None,
          hideChoicesSelected = true,
          noDuplicates = false,
          whenOnlyOneChoiceRemains = if (withReplacement) Some(remainingInfo) else None
        )
      )
      override lazy val formTemplate =
        buildFormTemplate(destinationList, List(nonRepeatingPageSection(fields = List(approvalChoice))))

      val generatedHtml = testService.htmlFor(
        RenderUnit.pure(approvalChoice),
        formTemplateId,
        extraInfo,
        validationResult,
        NotChecked,
        UpscanInitiate.empty,
        Map.empty[FormComponentId, UpscanData]
      )
      val document = Jsoup.parse(generatedHtml.body)
      if (expectInfo) {
        document.select("input[type=radio]").size shouldBe 0
        document.select("input[type=hidden][name=approvalType]").attr("value") shouldBe "type1"
        document.text() should include("You need to tell us about Approval type 1.")
      } else {
        document.select("input[type=radio]").size shouldBe optionCount
        document.select("input[type=hidden][name=approvalType]").size shouldBe 0
      }
    }
  }

  "renderSection" should "render text field with TelephoneNumber constraint as input field with type='tel'" in new TestFixture {

    lazy val phoneNumberField = mkFormComponent("phoneNumber", Text(TelephoneNumber, ScopedExpr.normal(Value)))

    override lazy val form: Form =
      buildForm(
        FormData(
          List(
            FormField(phoneNumberField.modelComponentId, "1234567890")
          )
        )
      )

    lazy val sections = List(nonRepeatingPageSection(fields = List(phoneNumberField)))
    override lazy val formTemplate = buildFormTemplate(destinationList, sections)

    val generatedHtml = testService
      .renderSection(
        Some(accessCode),
        SectionNumber.Classic.NormalPage(TemplateSectionIndex(0)),
        FormHandlerResult(ValidationResult.empty, EnvelopeWithMapping.empty),
        formTemplate,
        None,
        envelopeId,
        formModelOptics.formModelRenderPageOptics.formModel.pages.head.asInstanceOf[Singleton],
        0,
        FileInfoConfig.allAllowedFileTypes,
        Nil,
        authContext,
        NotChecked,
        List(FastForward.Yes),
        formModelOptics,
        UpscanInitiate.empty,
        AddressRecordLookup.from(ThirdPartyData.empty),
        Map.empty[FormComponentId, BulkUploadResult]
      )

    val phoneField = Jsoup.parse(generatedHtml.body).getElementById("phoneNumber")

    phoneField.attr("type") shouldBe "tel"
  }

  it should "render text field with given labelsize" in new TestFixture {

    lazy val textField =
      mkFormComponentWithLabelSize("st", Text(ShortText.default, ScopedExpr.normal(Value)), Some(Medium))

    override lazy val form: Form =
      buildForm(
        FormData(
          List(
            FormField(textField.modelComponentId, "testLabelSize")
          )
        )
      )

    lazy val sections = List(nonRepeatingPageSection(fields = List(textField)))
    override lazy val formTemplate = buildFormTemplate(destinationList, sections)

    val generatedHtml = testService
      .renderSection(
        Some(accessCode),
        SectionNumber.Classic.NormalPage(TemplateSectionIndex(0)),
        FormHandlerResult(ValidationResult.empty, EnvelopeWithMapping.empty),
        formTemplate,
        None,
        envelopeId,
        formModelOptics.formModelRenderPageOptics.formModel.pages.head.asInstanceOf[Singleton],
        0,
        FileInfoConfig.allAllowedFileTypes,
        Nil,
        authContext,
        NotChecked,
        List(FastForward.Yes),
        formModelOptics,
        UpscanInitiate.empty,
        AddressRecordLookup.from(ThirdPartyData.empty),
        Map.empty[FormComponentId, BulkUploadResult]
      )

    val textFieldHtml = Jsoup.parse(generatedHtml.body).getElementsByClass("govuk-label")
    textFieldHtml.attr("class") should include("govuk-label--m")
  }

  it should "render section without Save and come back later button for draftRetrievalMethod is NotPermitted " in new TestFixture {

    lazy val textField =
      mkFormComponentWithLabelSize("st", Text(ShortText.default, ScopedExpr.normal(Value)), Some(Medium))

    override lazy val form: Form =
      buildForm(
        FormData(
          List(
            FormField(textField.modelComponentId, "testLabelSize")
          )
        )
      )

    lazy val sections = List(nonRepeatingPageSection(fields = List(textField)))
    override lazy val formTemplate = buildFormTemplate(destinationList, sections)

    val generatedHtml = testService
      .renderSection(
        Some(accessCode),
        SectionNumber.Classic.NormalPage(TemplateSectionIndex(0)),
        FormHandlerResult(ValidationResult.empty, EnvelopeWithMapping.empty),
        formTemplate.copy(draftRetrievalMethod = NotPermitted),
        None,
        envelopeId,
        formModelOptics.formModelRenderPageOptics.formModel.pages.head.asInstanceOf[Singleton],
        0,
        FileInfoConfig.allAllowedFileTypes,
        Nil,
        authContext,
        NotChecked,
        List(FastForward.Yes),
        formModelOptics,
        UpscanInitiate.empty,
        AddressRecordLookup.from(ThirdPartyData.empty),
        Map.empty[FormComponentId, BulkUploadResult]
      )

    val textFieldHtml: Elements = Jsoup.parse(generatedHtml.body).select("button[type=submit][class=govuk-button]")
    textFieldHtml.attr("class") shouldNot include("govuk-button--secondary")
  }

  it should "render page with noPIITitle if defined in template" in new TestFixture {

    lazy val textField = mkFormComponent("someTextField", Value)

    override lazy val form: Form =
      buildForm(
        FormData(
          List.empty
        )
      )
    override lazy val formTemplate = buildFormTemplate(
      destinationList,
      List(
        nonRepeatingPageSection(
          title = "Some title",
          noPIITitle = Some("Some title without PII"),
          fields = List(textField)
        )
      )
    )

    val generatedHtml = testService
      .renderSection(
        Some(accessCode),
        SectionNumber.Classic.NormalPage(TemplateSectionIndex(0)),
        FormHandlerResult(ValidationResult.empty, EnvelopeWithMapping.empty),
        formTemplate.copy(draftRetrievalMethod = NotPermitted),
        None,
        envelopeId,
        formModelOptics.formModelRenderPageOptics.formModel.pages.head.asInstanceOf[Singleton],
        0,
        FileInfoConfig.allAllowedFileTypes,
        Nil,
        authContext,
        NotChecked,
        List(FastForward.Yes),
        formModelOptics,
        UpscanInitiate.empty,
        AddressRecordLookup.from(ThirdPartyData.empty),
        Map.empty[FormComponentId, BulkUploadResult]
      )

    Jsoup.parse(generatedHtml.body).title() shouldBe "Some title without PII - AAA999 dev test template - GOV.UK"
  }

  private val gformConnector: GformConnector = mock[GformConnector]
  private val lookupRegistry: LookupRegistry = mock[LookupRegistry]

  private val validationService: ValidationService = new ValidationService(
    gformConnector,
    lookupRegistry,
    ComponentChecker.NonShortCircuitInterpreter
  )

  trait SharedValidatorFixture extends TestFixture {
    def firstId: String = "first"
    def secondId: String = "second"
    def values: List[String] = List("one", "two", "other")
    def constraints: List[TextConstraint] = List.fill(3)(TextConstraint.default)
    def includeValidators: Boolean = true
    def disableValidIfs: Boolean = false
    def hideSecond: Boolean = false
    def extraValidators: List[PageValidator] = Nil

    lazy val fields: List[FormComponent] =
      List(firstId, secondId, "unrelated").zip(constraints).map { case (id, constraint) =>
        mkFormComponent(id, Text(constraint, ScopedExpr.normal(Value))).copy(
          mandatory = Mandatory.True,
          includeIf = if (hideSecond && id == secondId) Some(IncludeIf(ScopedBooleanExpr.normal(IsFalse))) else None
        )
      }
    override lazy val form: Form = buildForm(
      FormData(fields.zip(values).map { case (field, value) => FormField(field.modelComponentId, value) })
    )
    override lazy val formTemplate: FormTemplate = buildFormTemplate(
      destinationList,
      List(
        nonRepeatingPageSection(
          title = "Shared validation",
          fields = fields,
          validators =
            if (includeValidators)
              Some(
                NonEmptyList(
                  PageValidator(
                    ValidIf(
                      ScopedBooleanExpr.normal(
                        Equals(FormCtx(FormComponentId(firstId)), FormCtx(FormComponentId(secondId)))
                      )
                    ),
                    NonEmptyList.of(FormComponentId(secondId), FormComponentId(firstId)),
                    toSmartString("Bank Details", "Manylion banc"),
                    toSmartString("The values must match", "Rhaid cyfateb")
                  ),
                  extraValidators
                )
              )
            else None
        )
      )
    ).copy(overrides = Some(Overrides.empty.copy(disableValidIfs = Some(disableValidIfs))))

    lazy val checked: ValidationResult = {
      val optics = formModelOptics.formModelVisibilityOptics
      val page = optics.formModel.pages.head
      val result =
        validationService
          .validatePageModel(
            page,
            cache.toCacheData,
            EnvelopeWithMapping.empty,
            optics,
            GetEmailCodeFieldMatcher(optics.formModel)
          )
          .futureValue
      ValidationUtil.evaluateValidationResult(page.allFormComponents, result, optics, EnvelopeWithMapping.empty)
    }

    def render(result: ValidationResult): org.jsoup.nodes.Document =
      Jsoup.parse(
        testService
          .renderSection(
            Some(accessCode),
            SectionNumber.classicZero,
            FormHandlerResult(result, EnvelopeWithMapping.empty),
            formTemplate.copy(draftRetrievalMethod = NotPermitted),
            None,
            envelopeId,
            formModelOptics.formModelRenderPageOptics.formModel.pages.head.asInstanceOf[Singleton],
            0,
            FileInfoConfig.allAllowedFileTypes,
            Nil,
            authContext,
            NotChecked,
            List(FastForward.Yes),
            formModelOptics,
            UpscanInitiate.empty,
            AddressRecordLookup.from(ThirdPartyData.empty),
            Map.empty[FormComponentId, BulkUploadResult]
          )
          .body
      )
  }

  it should "show no error before validation, including pages without validators" in new SharedValidatorFixture {
    render(ValidationResult.empty).select(".govuk-error-summary, .govuk-form-group--error").size shouldBe 0
  }

  it should "skip shared validators during data-retrieve preflight" in new SharedValidatorFixture {
    val optics = formModelOptics.formModelVisibilityOptics
    val page = optics.formModel.pages.head
    val result =
      validationService
        .validatePageModelWithoutCustomValidators(
          page,
          cache.toCacheData,
          EnvelopeWithMapping.empty,
          optics,
          GetEmailCodeFieldMatcher(optics.formModel)
        )
        .futureValue
    result.componentResult.isValid shouldBe true
    result.pageErrors shouldBe empty
  }

  it should "run shared validation even when component validIfs are disabled" in new SharedValidatorFixture {
    override def disableValidIfs: Boolean = true
    checked.isFormValid shouldBe false
    checked.pageErrors.map(_.pageValidator.errorMessage.rawDefaultValue(LangADT.En)) shouldBe List(
      "The values must match"
    )
    render(checked).select(".gform-error-group").size shouldBe 1
  }

  it should "skip shared validation when a member is hidden" in new SharedValidatorFixture {
    override def hideSecond: Boolean = true
    checked.isFormValid shouldBe true
    checked.pageErrors shouldBe empty
  }

  it should "expand shared validator member IDs and expressions on repeated pages" in new SharedValidatorFixture {
    val page = formTemplate.formKind.allSections.sections.head.section match {
      case Section.NonRepeatingPage(page) => page
      case _                              => fail("Expected a non-repeating page")
    }
    val updated = PageUpdater(page, 2, fields.map(_.id), Nil)
    val validator = updated.validators.get.head
    validator.fieldIds shouldBe NonEmptyList.of(secondId, firstId).map(id => FormComponentId(id).withIndex(2))
    validator.validIf shouldBe ValidIf(
      ScopedBooleanExpr.normal(
        Equals(FormCtx(FormComponentId(firstId).withIndex(2)), FormCtx(FormComponentId(secondId).withIndex(2)))
      )
    )
  }

  it should "render separate failed shared checks without merging their groups" in new SharedValidatorFixture {
    override def values: List[String] = List("one", "two", "three", "four")
    override lazy val fields: List[FormComponent] =
      List(firstId, secondId, "unrelated", "fourth").map(id =>
        mkFormComponent(id, Text(TextConstraint.default, ScopedExpr.normal(Value))).copy(mandatory = Mandatory.True)
      )
    override def extraValidators: List[PageValidator] = List(
      PageValidator(
        ValidIf(
          ScopedBooleanExpr.normal(Equals(FormCtx(FormComponentId("unrelated")), FormCtx(FormComponentId("fourth"))))
        ),
        NonEmptyList.of(FormComponentId("unrelated"), FormComponentId("fourth")),
        toSmartString("Aria label"),
        toSmartString("The other values must match")
      )
    )
    checked.pageErrors.size shouldBe 2
    val html = render(checked)
    html.select(".govuk-error-summary a").size shouldBe 2
    html.select(".gform-error-group").size shouldBe 2
    html.select(".gform-error-group .govuk-error-message").size shouldBe 2
  }

  it should "block progress with one summary link, message and wrapper for a failed shared check" in new SharedValidatorFixture {
    checked.isFormValid shouldBe false
    checked.errorsFieldIds.toSet shouldBe Set(fields.head.id, fields(1).id)
    val document = render(checked)
    val enteredVariadicFormData = EnteredVariadicFormData(
      VariadicFormData.one(
        ModelComponentId.pure(IndexedComponentId.pure(BaseComponentId("first"))),
        "one"
      )
    )
    document.select(".govuk-error-summary a").size shouldBe 1
    document.select(".govuk-error-summary a").attr("href") shouldBe "#first"
    document.select(".govuk-error-summary a").text shouldBe "The values must match"
    document.select(".govuk-form-group--error").size shouldBe 1
    document.select(".gform-error-group input").size shouldBe 2
    document.select(".gform-error-group .govuk-error-message").size shouldBe 1
    document.select(".gform-error-group").attr("aria-describedby") shouldBe "first-group-error"
    document
      .select("fieldset.govuk-fieldset.gform-error-group > legend.govuk-visually-hidden")
      .text shouldBe "Bank Details"
    document.select("#first-group-error").text should include("The values must match")
    document.select(".gform-error-group #unrelated").size shouldBe 0
    checked.forgetErrors.isFormValid shouldBe true
    checked.toFormValidationOutcome(enteredVariadicFormData).isValid shouldBe false
    checked.toFormValidationOutcome(enteredVariadicFormData).formData shouldBe FormData(List.empty[FormField])
  }

  List(0, 1, 2).foreach { invalidIndex =>
    it should s"suppress shared errors when component $invalidIndex on the page is empty" in new SharedValidatorFixture {
      override def values: List[String] = List("one", "two", "other").updated(invalidIndex, "")
      checked.pageErrors shouldBe empty
      checked.isFormValid shouldBe false
      val document = render(checked)
      document.select(".gform-error-group").size shouldBe 0
      document.select(".govuk-error-summary a").size shouldBe 1
      document.select(".govuk-error-summary a").attr("href") shouldBe "#" + fields(invalidIndex).id.value
      document.select(".govuk-input--error").size shouldBe 1
    }
  }

  List(0, 1).foreach { invalidIndex =>
    it should s"suppress shared errors when component $invalidIndex has a format error" in new SharedValidatorFixture {
      override def constraints: List[TextConstraint] = List.fill(3)(UkBankAccountNumber)
      override def values: List[String] = List("96113600", "12345678", "12345678").updated(invalidIndex, "abc")
      checked.pageErrors shouldBe empty
      render(checked).select(".govuk-input--error").size shouldBe 1
    }
  }

  it should "show no errors when both component and shared checks pass" in new SharedValidatorFixture {
    override def values: List[String] = List("one", "one", "other")
    checked.isFormValid shouldBe true
    render(checked).select(".govuk-error-summary, .govuk-form-group--error").size shouldBe 0
  }

  it should "preserve per-component behaviour on pages without shared validators" in new SharedValidatorFixture {
    override def includeValidators: Boolean = false
    checked.isFormValid shouldBe true
    render(checked).select(".govuk-error-summary, .gform-error-group").size shouldBe 0
  }

  it should "render the shared message in Welsh" in new SharedValidatorFixture {
    override implicit val langADT: LangADT = LangADT.Cy
    render(checked).select(".govuk-error-summary a").text shouldBe "Rhaid cyfateb"
    render(checked).select(".gform-error-group input").size shouldBe 2
  }

  it should "group sort code and account number without hard-coding their IDs" in new SharedValidatorFixture {
    override def firstId: String = "accountNumber"
    override def secondId: String = "sortCode"
    override def constraints: List[TextConstraint] = List(UkBankAccountNumber, UkSortCodeFormat, TextConstraint.default)
    override def values: List[String] = List("96113600", "609593", "other")
    val document = render(checked)
    document.select(".gform-error-group input").size shouldBe 2
    document.select(".govuk-error-summary a").attr("href") shouldBe "#accountNumber"
  }

  it should "retain shared errors through whole-form validation and check-your-answers rendering" in new SharedValidatorFixture {
    val result =
      validationService
        .validateFormModel(
          cache.toCacheData,
          EnvelopeWithMapping.empty,
          formModelOptics.formModelVisibilityOptics,
          None
        )
        .futureValue
    result.isFormValid shouldBe false
    result.pageErrors.size shouldBe 1
    result.forSummary(fields.head).fieldErrors.toList shouldBe List("The values must match")
    result.forSummary(fields(1)).fieldErrors shouldBe empty
    val summary = uk.gov.hmrc.gform.gform.PageLevelErrorHtml.generateSummaryLevelErrorHtml(
      fields.map(result.apply),
      Nil,
      result.pageErrors
    )
    summary match {
      case uk.gov.hmrc.gform.gform.Errors(html) =>
        val document = Jsoup.parse(html.body)
        document.select("a").size shouldBe 1
        document.select("a").attr("href") shouldBe "#first-error-message"
      case _ => fail("Expected a summary error")
    }
  }

  it should "preserve compound values and use the summary row as the shared error target" in new TestFixture {
    val address = mkFormComponent("address", Address(false, Nil, false, None))
    val second = mkFormComponent("reference", Value)
    val data: Map[HtmlFieldId, FormFieldValidationResult] =
      Address
        .fields(address.modelComponentId.indexedComponentId)
        .toList
        .map(id => HtmlFieldId.pure(id) -> FieldOk(address, "saved"))
        .toMap
    val result = ValidationResult(
      Map(address.id -> ComponentField(address, data)),
      None,
      List(
        PageError(
          PageValidator(
            ValidIf(ScopedBooleanExpr.normal(IsTrue)),
            NonEmptyList.of(FormComponentId("address"), FormComponentId("reference")),
            toSmartString("Aria label"),
            toSmartString("Check both answers")
          ),
          NonEmptyList.of(address, second)
        )
      )
    )
    result.forSummary(address) match {
      case ComponentField(_, fields) =>
        fields.values.flatMap(_.getCurrentValue).toList should contain only "saved"
        fields.values.flatMap(_.fieldErrors).toList shouldBe List("Check both answers")
      case _ => fail("Expected the compound validation result to be preserved")
    }
    uk.gov.hmrc.gform.gform.PageLevelErrorHtml.generateSummaryLevelErrorHtml(
      result.formFieldValidationResults,
      Nil,
      result.pageErrors
    ) match {
      case uk.gov.hmrc.gform.gform.Errors(html) =>
        Jsoup.parse(html.body).select("a").attr("href") shouldBe "#address-error-message"
      case _ => fail("Expected a shared summary error")
    }
  }

  "renderDeclarationSection" should "render Declaration page with Button with text 'ContinueLabel'" in new TestFixture {

    override lazy val formModelOptics: FormModelOptics =
      FormModelOptics
        .mkFormModelOptics[SectionSelectorType.WithDeclaration](
          cache.variadicFormData,
          cache,
          recomputeGraph = false
        )

    val generatedHtml = testService
      .renderDeclarationSection(
        Some(accessCode),
        formTemplate,
        formModelOptics.formModelRenderPageOptics.formModel.pages.last.asInstanceOf[Singleton],
        authContext,
        ValidationResult.empty,
        formModelOptics
      )

    val declarationPageButton = Jsoup.parse(generatedHtml.body).select("button[type=submit][class=govuk-button]").first

    declarationPageButton.text shouldBe "ContinueLabel"
  }

  it should "render Declaration page with noPIITitle when defined" in new TestFixture {

    override lazy val formTemplate = buildFormTemplate(
      DestinationList(NonEmptyList.of(hmrcDms), ackSection, Some(mkDecSection(Some("Some noPII dec section title")))),
      List(
        nonRepeatingPageSection(
          title = "Some title",
          fields = List(mkFormComponent("someTextField", Value))
        )
      )
    )

    override lazy val formModelOptics: FormModelOptics =
      FormModelOptics
        .mkFormModelOptics[SectionSelectorType.WithDeclaration](
          cache.variadicFormData,
          cache,
          recomputeGraph = false
        )

    val generatedHtml = testService
      .renderDeclarationSection(
        Some(accessCode),
        formTemplate,
        formModelOptics.formModelRenderPageOptics.formModel.pages.last.asInstanceOf[Singleton],
        authContext,
        ValidationResult.empty,
        formModelOptics
      )

    Jsoup.parse(generatedHtml.body).title() shouldBe "Some noPII dec section title - AAA999 dev test template - GOV.UK"
  }

  "renderEnrolmentSection" should "render Enrolment page with noPIITitle when defined" in new TestFixture {

    val generatedHtml = testService.renderEnrolmentSection(
      formTemplate,
      Singleton(enrolmentSection.toSection.page),
      authContext,
      formModelOptics,
      List.empty,
      ValidationResult.empty
    )
    Jsoup
      .parse(generatedHtml.body)
      .title() shouldBe "Some noPII enrolment section title - AAA999 dev test template - GOV.UK"
  }

  "htmlFor" should "render correct HTML for Text component with expected attributes" in new TestFixture {

    val emailVerifierService = EmailVerifierService.digitalContact(EmailTemplateId("email-verification"), None)
    val emailVerifiedBy = EmailVerifiedBy(mkFormComponent("code", Value).id, emailVerifierService)

    val table = org.scalatest.prop.Tables.Table(
      ("formComponent", "expected"),
      (
        mkFormComponent("phoneNumber", Text(TelephoneNumber, ScopedExpr.normal(Value))),
        "input[id=phoneNumber][type=tel][autocomplete=tel]"
      ),
      (
        mkFormComponent("email", Text(Email, ScopedExpr.normal(Value))),
        "input[id=email][type=email][autocomplete=email][spellcheck=false]"
      ),
      (
        mkFormComponent("email", Text(emailVerifiedBy, ScopedExpr.normal(Value))),
        "input[id=email][type=email][autocomplete=email][spellcheck=false]"
      ),
      (
        mkFormComponent(
          "forename",
          Text(TextConstraint.default, ScopedExpr.normal(Value), autoComplete = Some(GivenName))
        ),
        "input[id=forename][type=text][autocomplete=given-name][spellcheck=false]"
      ),
      (
        mkFormComponent(
          "surname",
          Text(TextConstraint.default, ScopedExpr.normal(Value), autoComplete = Some(FamilyName))
        ),
        "input[id=surname][type=text][autocomplete=family-name][spellcheck=false]"
      ),
      (
        mkFormComponent(
          "org",
          Text(TextConstraint.default, ScopedExpr.normal(Value), autoComplete = Some(Organization))
        ),
        "input[id=org][type=text][autocomplete=organization][spellcheck=false]"
      )
    )

    org.scalatest.prop.TableDrivenPropertyChecks.forAll(table) { (formComponent, expected) =>
      val generatedHtml = testService.htmlFor(
        RenderUnit.pure(formComponent),
        formTemplateId,
        extraInfo,
        validationResult,
        NotChecked,
        UpscanInitiate.empty,
        Map.empty[FormComponentId, UpscanData]
      )

      Jsoup.parse(generatedHtml.body).select(expected).first shouldNot be(null)
    }
  }

  /* "SectionRenderingService" should "set a field to hidden if is onlyShowOnSummary is set to true" in {
   * val generatedHtml = testService
   *     .renderSection(
   *       Some(accessCode),
   *       form,
   *       SectionNumber.firstSection,
   *       mkFormDataRecalculated(
   *         VariadicFormData.ones(
   *           FormComponentId("nameOfBusiness")  -> "",
   *           FormComponentId("startDate-day")   -> "",
   *           FormComponentId("startDate-month") -> "",
   *           FormComponentId("startDate-year")  -> "",
   *           FormComponentId("iptRegNum")       -> ""
   *         )),
   *       formTemplate,
   *       Nil,
   *       Envelope.empty,
   *       envelopeId,
   *       ValidationResult.empty.valid,
   *       allSections.map(sc => sc.updateFields(sc.page.fields.map(f => f.copy(onlyShowOnSummary = true)))),
   *       0,
   *       Nil,
   *       retrievals,
   *       NotChecked
   *     )
   *
   *   val doc = Jsoup.parse(generatedHtml.body)
   *
   *   val hiddenFieldNames = toList(doc.getElementsByAttributeValue("type", "hidden")).map(_.attr("name"))
   *   val visibleFields = toList(doc.getElementsByAttributeValue("type", "text")).map(_.attr("name"))
   *
   *   hiddenFieldNames should be(
   *     List(
   *       "csrfToken",
   *       "firstName",
   *       "surname",
   *       "timeOfCall",
   *       "nameOfBusiness",
   *       "startDate-day",
   *       "startDate-month",
   *       "startDate-year",
   *       "iptRegNum",
   *       "hiddenfacePhoto",
   *       "save"
   *     ))
   *   visibleFields should be(List())
   * }
   * "SectionRenderingService" should "add in progress indicator if it is defined" in {
   *   val generatedHtml = testService
   *     .renderSection(
   *       Some(accessCode),
   *       form,
   *       SectionNumber.firstSection,
   *       FormDataRecalculated.empty,
   *       formTemplate,
   *       Nil,
   *       Envelope.empty,
   *       envelopeId,
   *       ValidationResult.empty.valid,
   *       List(allSections.head.updateProgressIndicator(Some(toSmartString("Progress Indicator")))),
   *       0,
   *       Nil,
   *       retrievals,
   *       NotChecked
   *     )
   *   val doc: Document = Jsoup.parse(generatedHtml.body)
   *   val progressIndicator = doc.getElementsByClass("hmrc-caption-xl").first()
   *   progressIndicator.toString should be(
   *     """<p class="govuk-!-margin-bottom-0 govuk-caption-m hmrc-caption-xl"><span class="govuk-visually-hidden">this.section.is_value</span>Progress Indicator</p>""")
   * }
   *
   * it should "generate second page" in {
   *   val generatedHtml = testService
   *     .renderSection(
   *       Some(accessCode),
   *       form,
   *       SectionNumber(1),
   *       mkFormDataRecalculated(
   *         VariadicFormData.ones(
   *           FormComponentId("firstName") -> "",
   *           FormComponentId("surname")   -> "",
   *           FormComponentId("facePhoto") -> ""
   *         )),
   *       formTemplate,
   *       Nil,
   *       Envelope.empty,
   *       envelopeId,
   *       ValidationResult.empty.valid,
   *       allSections,
   *       0,
   *       Nil,
   *       retrievals,
   *       NotChecked
   *     )
   *
   *   val doc = Jsoup.parse(generatedHtml.body)
   *   val hiddenFieldNames = toList(doc.getElementsByAttributeValue("type", "hidden")).map(_.attr("name"))
   *   val visibleFields = toList(doc.getElementsByAttributeValue("type", "text")).map(_.attr("name"))
   *
   *   hiddenFieldNames should be(List("csrfToken", "firstName", "surname", "facePhoto", "save"))
   *   visibleFields should be(List("nameOfBusiness", "startDate-day", "startDate-month", "startDate-year", "iptRegNum"))
   * }
   *
   * it should "return the HMTL representation of provided markdown" in new ExampleData {
   *
   *   override def `fieldValue - firstName` = {
   *     val markdown =
   *       """
   *         |You are now seeing markdown.
   *         |
   *         |# This is an H1
   *         |## This is an H2
   *         |### This is an H3
   *         |
   *         |Link:
   *         |
   *         |[This is a link](https://avatars1.githubusercontent.com/u/5755339?v=3&s=200)
   *         |
   *         |An image: ![Alt Text](/template/assets/images/gov.uk_logotype_crown.png)
   *         |
   *         |Now some code:
   *         |```
   *         |This is some code
   *         |Second line of code
   *         |Third line of code
   *         |```
   *         |
   *         |Ordered list
   *         |
   *         |1. One
   *         |2. Two
   *         |3. Three
   *         |
   *         |Unordered list
   *         |
   *         |* element one
   *         |* element two
   *         |* element three
   *         |
   *         || Table         | Col           | name  |
   *         || ------------- |:-------------:| -----:|
   *         || col 3 is      | right-aligned | $1600 |
   *         || col 2 is      | centered      |   $12 |
   *         || aa a a a a aa | bbbbbbbbb     |    $1 |
   *         |
   *     """.stripMargin
   *
   *     FormComponent(
   *       id = FormComponentId("testInfoField"),
   *       `type` = InformationMessage(StandardInfo, toSmartString(markdown)),
   *       label = toSmartString("This is the field label"),
   *       helpText = None,
   *       shortName = None,
   *       validIf = None,
   *       mandatory = true,
   *       editable = false,
   *       submissible = false,
   *       derived = true,
   *       errorMessage = None
   *     )
   *   }
   *
   *   override def `section - about you` =
   *     super.`section - about you`.updateFields(List(`fieldValue - firstName`))
   *
   *   override def allSections = List(
   *     `section - about you`
   *   )
   *
   *   val generatedHtml = testService
   *     .renderSection(
   *       Some(accessCode),
   *       form,
   *       SectionNumber(0),
   *       FormDataRecalculated.empty,
   *       formTemplate,
   *       Nil,
   *       Envelope.empty,
   *       envelopeId,
   *       ValidationResult.empty.valid,
   *       allSections,
   *       0,
   *       Nil,
   *       retrievals,
   *       NotChecked
   *     )
   *
   *   val doc = Jsoup.parse(generatedHtml.body)
   *
   *   val infoFieldDiv = doc.getElementsByClass("govuk-inset-text").first
   *
   *   infoFieldDiv.getElementsByTag("H1").last.text shouldBe "This is an H1"
   *   infoFieldDiv.getElementsByTag("H2").first.text shouldBe "This is an H2"
   *   infoFieldDiv.getElementsByTag("H3").first.text shouldBe "This is an H3"
   *   infoFieldDiv.getElementsByTag("A").size() shouldBe 1
   *   infoFieldDiv.getElementsByTag("IMG").size() shouldBe 1
   *   infoFieldDiv.getElementsByTag("CODE").size() shouldBe 1
   *   infoFieldDiv.getElementsByTag("PRE").size() shouldBe 1
   *   infoFieldDiv.getElementsByTag("OL").size() shouldBe 1
   *   infoFieldDiv.getElementsByTag("UL").size() shouldBe 1
   *
   *   val table = infoFieldDiv.getElementsByTag("TABLE")
   *   table.size() shouldBe 1
   *   table.first.getElementsByTag("TR").size shouldBe 4
   *   table.first.getElementsByTag("TD").size shouldBe 9
   * }
   *
   * it should "return HTML with dynamic groups and an add-group button (repeating groups)" in new ExampleData {
   *
   *   override def `group - type` = Group(
   *     fields = List(`fieldValue - firstName`),
   *     repeatsMax = Some(3),
   *     repeatsMin = Some(1),
   *     repeatLabel = Some(toSmartString("REPEAT_LABEL")),
   *     repeatAddAnotherText = Some(toSmartString("repeatAddAnotherText"))
   *   )
   *
   *   override def allSections = List(
   *     `section - group`
   *   )
   *
   *   val generatedHtml = testService
   *     .renderSection(
   *       Some(accessCode),
   *       form,
   *       SectionNumber(0),
   *       FormDataRecalculated.empty,
   *       formTemplate,
   *       Nil,
   *       Envelope.empty,
   *       envelopeId,
   *       ValidationResult.empty.valid,
   *       allSections,
   *       0,
   *       Nil,
   *       retrievals,
   *       NotChecked
   *     )
   *
   *   val doc = Jsoup.parse(generatedHtml.body)
   *
   *   val addButtonValue = "AddGroup-" + `fieldValue - group`.id.value
   *   val fieldName = `fieldValue - firstName`.id.value
   *   doc
   *     .getElementsByAttributeValue("href", addButtonValue)
   *     .size shouldBe 1 withClue "no limit reached, add button shown"
   *   doc.getElementsByAttributeValue("name", fieldName).size shouldBe 1 withClue "One repeat element"
   *   doc.getElementsContainingOwnText("REPEAT_LABEL").size shouldBe 1
   * }
   *
   * it should "hide add-group button when limit has been reached (repeating groups)" in new ExampleData {
   *
   *   val thisTestService = new SectionRenderingService(frontendAppConfig, lookupRegistry)
   *
   *   override def `group - type` = Group(
   *     fields = List(`fieldValue - firstName`),
   *     repeatsMax = Some(2),
   *     repeatsMin = Some(1),
   *     repeatLabel = Some(toSmartString("REPEAT_LABEL")),
   *     repeatAddAnotherText = Some(toSmartString("repeatAddAnotherText"))
   *   )
   *
   *   override def allSections = List(
   *     `section - group`
   *   )
   *
   *   val generatedHtml = thisTestService
   *     .renderSection(
   *       Some(accessCode),
   *       form,
   *       SectionNumber(0),
   *       mkFormDataRecalculated(
   *         VariadicFormData.ones(
   *           FormComponentId("firstName")   -> "",
   *           FormComponentId("1_firstName") -> ""
   *         )),
   *       formTemplate,
   *       Nil,
   *       Envelope.empty,
   *       envelopeId,
   *       ValidationResult.empty.valid,
   *       allSections,
   *       0,
   *       Nil,
   *       retrievals,
   *       NotChecked
   *     )
   *
   *   val doc = Jsoup.parse(generatedHtml.body)
   *
   *   val addButtonValue = "AddGroup-" + `fieldValue - group`.id.value
   *   val fieldName = `fieldValue - firstName`.id.value
   *   doc.getElementsByAttributeValue("href", addButtonValue).size shouldBe 0
   *   doc.getElementsByAttributeValue("name", fieldName).size shouldBe 1
   *   doc.getElementsByAttributeValue("name", "1_" + fieldName).size shouldBe 1
   *   doc.getElementsContainingOwnText(messages("linkText.removeRepeatedGroup")).size shouldBe 2
   * }
   *
   * it should "generate declaration page" in {
   *   val generatedHtml = testService
   *     .renderDeclarationSection(
   *       Some(accessCode),
   *       form,
   *       formTemplate,
   *       decSection,
   *       retrievals,
   *       ValidationResult.empty.valid,
   *       FormDataRecalculated.empty,
   *       Nil
   *     )
   *
   *   val doc = Jsoup.parse(generatedHtml.body)
   *
   *   val hiddenFieldNames = toList(doc.getElementsByAttributeValue("type", "hidden")).map(_.attr("name"))
   *   val visibleFields = toList(doc.getElementsByAttributeValue("type", "text")).map(_.attr("name"))
   *   val buttons = toList(doc.getElementsByTag("BUTTON")).map(_.childNode(0).outerHtml().trim())
   *
   *   hiddenFieldNames should be(List("csrfToken", "save"))
   *   visibleFields should be(List("fieldInDeclarationSections"))
   *   buttons should be(List(messages("button.acceptAndSubmit")))
   * }
   *
   * it should "generate declaration page with submit claim button" in {
   *   val generatedHtml = testService
   *     .renderDeclarationSection(
   *       Some(accessCode),
   *       form,
   *       formTemplate.copy(formCategory = HMRCClaimForm),
   *       decSection,
   *       retrievals,
   *       ValidationResult.empty.valid,
   *       FormDataRecalculated.empty,
   *       Nil
   *     )
   *
   *   val doc = Jsoup.parse(generatedHtml.body)
   *
   *   val hiddenFieldNames = toList(doc.getElementsByAttributeValue("type", "hidden")).map(_.attr("name"))
   *   val visibleFields = toList(doc.getElementsByAttributeValue("type", "text")).map(_.attr("name"))
   *   val buttons = toList(doc.getElementsByTag("BUTTON")).map(_.childNode(0).outerHtml().trim())
   *
   *   hiddenFieldNames should be(List("csrfToken", "save"))
   *   visibleFields should be(List("fieldInDeclarationSections"))
   *   buttons should be(List(messages("button.acceptAndSubmitForm")))
   * }
   *
   * it should "generate declaration page with submit return button" in {
   *   val generatedHtml = testService
   *     .renderDeclarationSection(
   *       Some(accessCode),
   *       form,
   *       formTemplate.copy(formCategory = HMRCReturnForm),
   *       decSection,
   *       retrievals,
   *       ValidationResult.empty.valid,
   *       FormDataRecalculated.empty,
   *       Nil
   *     )
   *
   *   val doc = Jsoup.parse(generatedHtml.body)
   *
   *   val hiddenFieldNames = toList(doc.getElementsByAttributeValue("type", "hidden")).map(_.attr("name"))
   *   val visibleFields = toList(doc.getElementsByAttributeValue("type", "text")).map(_.attr("name"))
   *   val buttons = toList(doc.getElementsByTag("BUTTON")).map(_.childNode(0).outerHtml().trim())
   *
   *   hiddenFieldNames should be(List("csrfToken", "save"))
   *   visibleFields should be(List("fieldInDeclarationSections"))
   *   buttons should be(List(messages("button.acceptAndSubmitForm")))
   * } */
}
