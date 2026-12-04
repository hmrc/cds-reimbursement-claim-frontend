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

package uk.gov.hmrc.cdsreimbursementclaimfrontend.claims

import org.scalatest.matchers.should.Matchers
import org.scalatest.wordspec.AnyWordSpec
import org.scalatestplus.scalacheck.ScalaCheckPropertyChecks
import play.api.libs.json.JsError
import play.api.libs.json.JsObject
import play.api.libs.json.Json
import uk.gov.hmrc.cdsreimbursementclaimfrontend.claims.OverpaymentsSingleClaim.*
import uk.gov.hmrc.cdsreimbursementclaimfrontend.claims.OverpaymentsSingleClaimGenerators.*
import uk.gov.hmrc.cdsreimbursementclaimfrontend.claims.RejectedGoodsSingleClaimGenerators.exampleMrn
import uk.gov.hmrc.cdsreimbursementclaimfrontend.models.ids.MRN
import uk.gov.hmrc.cdsreimbursementclaimfrontend.models.TaxCode
import uk.gov.hmrc.cdsreimbursementclaimfrontend.support.JsonFormatTest
import uk.gov.hmrc.cdsreimbursementclaimfrontend.utils.OrderedMap

class OverpaymentsSingleClaimFormatSpec
    extends AnyWordSpec
    with JsonFormatTest
    with Matchers
    with ScalaCheckPropertyChecks {

  implicit override val generatorDrivenConfig: PropertyCheckConfiguration =
    PropertyCheckConfiguration(minSuccessful = 1000)

  "OverpaymentsSingleClaim.Answers" should {
    "serialize into a JSON format and back" in {
      validateCanReadAndWriteJson(Answers(userEoriNumber = exampleEori))
      validateCanReadAndWriteJson(
        Answers(userEoriNumber = exampleEori, movementReferenceNumbers = Some(Seq(MRN("19GB03I52858027001"))))
      )
      validateCanReadAndWriteJson(
        Answers(
          userEoriNumber = exampleEori,
          movementReferenceNumbers = Some(Seq(exampleMrn)),
          correctedAmounts = Some(OrderedMap(exampleMrn -> OrderedMap(TaxCode.A00 -> Some(BigDecimal("12.99")))))
        )
      )
      validateCanReadAndWriteJson(
        Answers(
          userEoriNumber = exampleEori,
          movementReferenceNumbers = Some(Seq(exampleMrn)),
          correctedAmounts = Some(
            OrderedMap(
              exampleMrn -> OrderedMap[TaxCode, Option[BigDecimal]](
                TaxCode.A00 -> Some(BigDecimal("12.99")),
                TaxCode.A40 -> None
              )
            )
          )
        )
      )
      validateCanReadAndWriteJson(
        Answers(userEoriNumber = exampleEori, correctedAmounts = Some(OrderedMap.empty))
      )

      validateCanReadAndWriteJson(
        Answers(
          userEoriNumber = exampleEori,
          supportingEvidences = Seq(exampleUploadedFile)
        )
      )
      validateCanReadAndWriteJson(
        Answers(userEoriNumber = exampleEori, supportingEvidences = Seq.empty)
      )
    }

    "always write the unified shape" in {
      val answers = Answers(
        userEoriNumber = exampleEori,
        movementReferenceNumbers = Some(Seq(exampleMrn)),
        correctedAmounts = Some(OrderedMap(exampleMrn -> OrderedMap(TaxCode.A00 -> Some(BigDecimal("12.99")))))
      )
      val json    = Json.toJson(answers).as[JsObject]

      json.keys                                                          should contain("movementReferenceNumbers")
      json.keys                                                          should not contain "movementReferenceNumber"
      json.keys                                                          should not contain "importDeclaration"
      (json \ "correctedAmounts" \ exampleMrn.value \ "A00").isDefined shouldBe true
    }

    "read answers persisted in the legacy single MRN shape" in {
      val answers = Answers(
        userEoriNumber = exampleEori,
        movementReferenceNumbers = Some(Seq(exampleMrn)),
        importDeclarations = Some(Seq(exampleImportDeclaration.withDeclarationId(exampleMrn.value))),
        correctedAmounts = Some(
          OrderedMap(
            exampleMrn -> OrderedMap[TaxCode, Option[BigDecimal]](
              TaxCode.A00 -> Some(BigDecimal("12.99")),
              TaxCode.A40 -> None
            )
          )
        )
      )

      val legacyJson = LegacySingleClaimJson.downgradeAnswers(Json.toJson(answers).as[JsObject])

      legacyJson.keys          should contain("movementReferenceNumber")
      legacyJson.keys          should not contain "movementReferenceNumbers"
      legacyJson.as[Answers] shouldBe answers
    }

    "read legacy answers which have no corrected amounts yet" in {
      val answers    = Answers(userEoriNumber = exampleEori, movementReferenceNumbers = Some(Seq(exampleMrn)))
      val legacyJson = LegacySingleClaimJson.downgradeAnswers(Json.toJson(answers).as[JsObject])

      legacyJson.as[Answers] shouldBe answers
    }

    "reject JSON holding more than one MRN" in {
      val json = Json
        .toJson(Answers(userEoriNumber = exampleEori, movementReferenceNumbers = Some(Seq(exampleMrn))))
        .as[JsObject] + ("movementReferenceNumbers" -> Json.arr(exampleMrn.value, anotherExampleMrn.value))

      json.validate[Answers] shouldBe JsError("singleClaim.moreThanOneMovementReferenceNumber")
    }

    "reject JSON holding corrected amounts for an unknown MRN" in {
      val json = Json
        .toJson(Answers(userEoriNumber = exampleEori, movementReferenceNumbers = Some(Seq(exampleMrn))))
        .as[JsObject] + ("correctedAmounts" -> Json.obj(anotherExampleMrn.value -> Json.obj("A00" -> "1.00")))

      json.validate[Answers] shouldBe JsError("singleClaim.correctedAmountsForUnknownMovementReferenceNumber")
    }

    "reject legacy JSON holding more than one MRN" in {
      val json = Json.obj(
        "userEoriNumber"           -> exampleEori.value,
        "movementReferenceNumbers" -> Json.arr(exampleMrn.value, anotherExampleMrn.value)
      )

      json.validate[Answers] shouldBe JsError("singleClaim.moreThanOneMovementReferenceNumber")
    }
  }

  "OverpaymentsSingleClaim" should {
    "serialize claims into a JSON format and back" in {
      validateCanReadAndWriteJson(
        OverpaymentsSingleClaim.empty(exampleEori)
      )
      validateCanReadAndWriteJson(
        OverpaymentsSingleClaim
          .empty(exampleEori)
          .submitMovementReferenceNumberAndDeclaration(
            MRN("19GB03I52858027001"),
            exampleImportDeclaration.withDeclarationId("19GB03I52858027001")
          )
          .getOrFail
      )
    }

    "serialize complete claim into a JSON format" in {
      forAll(completeClaimGen) { claim =>
        validateCanReadAndWriteJson(claim)
      }
    }

    "serialize finalized claim into a JSON format" in {
      forAll(completeClaimGen) { claim =>
        val finalizedClaim    =
          claim.finalizeClaimWith("abc-123").getOrElse(fail("cannot finalize the test claim"))
        validateCanReadAndWriteJson(finalizedClaim)
        val deserializedClaim =
          Json.parse(Json.stringify(Json.toJson(finalizedClaim))).as[OverpaymentsSingleClaim]
        deserializedClaim.caseNumber shouldBe Some("abc-123")
      }
    }

    "serialize complete claim's output into a JSON format" in {
      forAll(completeClaimGen) { claim =>
        val output = claim.toOutput.getOrElse(fail("Could not get claim output."))
        validateCanReadAndWriteJson(output)
      }
    }

    "read a claim persisted in the legacy single MRN shape" in {
      forAll(completeClaimGen) { claim =>
        val legacyJson = LegacySingleClaimJson.downgradeClaim(Json.toJson(claim).as[JsObject])

        (legacyJson \ "answers" \ "movementReferenceNumber").isDefined shouldBe true
        legacyJson.as[OverpaymentsSingleClaim]                         shouldBe claim
      }
    }
  }

}
