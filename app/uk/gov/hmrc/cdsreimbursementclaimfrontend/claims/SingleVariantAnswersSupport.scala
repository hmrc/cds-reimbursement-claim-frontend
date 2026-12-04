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

package uk.gov.hmrc.cdsreimbursementclaimfrontend.claims

import play.api.libs.json.*

/** Helpers shared by the single claims, which now store their answers like the multiple claim */
object SingleVariantAnswersSupport {

  /** Rewrites a session persisted before the single and multiple claim models were unified into the current shape: */
  def migrateLegacyAnswers(js: JsObject): JsObject =
    js.value.get("movementReferenceNumber") match {
      case Some(mrn @ JsString(mrnValue)) =>
        val withMrns: JsObject =
          (js - "movementReferenceNumber") + ("movementReferenceNumbers" -> JsArray(Seq(mrn)))

        val withDeclarations: JsObject =
          js.value
            .get("importDeclaration")
            .fold(withMrns)(declaration =>
              (withMrns - "importDeclaration") + ("importDeclarations" -> JsArray(Seq(declaration)))
            )

        withDeclarations.value.get("correctedAmounts") match {
          case Some(amounts: JsObject) =>
            withDeclarations + ("correctedAmounts" -> Json.obj(mrnValue -> amounts))
          case _                       =>
            withDeclarations
        }

      case _ => js
    }

  /** A single claim must carry at most one MRN and one declaration, and amounts only for its own MRN. The types now
    * allow more, so reject answers which would otherwise have the extra data silently ignored.
    */
  def validateShape(answers: SingleVariantAnswers): Either[String, Unit] = {
    val mrns         = answers.movementReferenceNumbers.getOrElse(Seq.empty)
    val declarations = answers.importDeclarations.getOrElse(Seq.empty)
    val amountsMrns  = answers.correctedAmounts.map(_.keySet).getOrElse(Set.empty)

    if mrns.size > 1 then Left("singleClaim.moreThanOneMovementReferenceNumber")
    else if declarations.size > mrns.size then Left("singleClaim.declarationWithoutMovementReferenceNumber")
    else if !amountsMrns.subsetOf(mrns.toSet) then Left("singleClaim.correctedAmountsForUnknownMovementReferenceNumber")
    else Right(())
  }
}
