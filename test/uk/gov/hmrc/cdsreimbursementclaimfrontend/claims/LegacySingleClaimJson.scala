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

/** Test helper turning the JSON of a single claim (or of its answers) into the shape that was persisted before the
  * single and multiple claim models were unified
  */
object LegacySingleClaimJson {

  def downgradeClaim(claim: JsObject): JsObject =
    claim ++ Json.obj("answers" -> downgradeAnswers((claim \ "answers").as[JsObject]))

  def downgradeAnswers(answers: JsObject): JsObject = {
    val mrn: Option[JsValue]         =
      (answers \ "movementReferenceNumbers").asOpt[Seq[JsValue]].flatMap(_.headOption)
    val declaration: Option[JsValue] =
      (answers \ "importDeclarations").asOpt[Seq[JsValue]].flatMap(_.headOption)
    val amounts: Option[JsValue]     =
      for
        m      <- mrn
        all    <- (answers \ "correctedAmounts").asOpt[JsObject]
        perMrn <- all.value.get(m.as[String])
      yield perMrn

    val stripped = answers - "movementReferenceNumbers" - "importDeclarations" - "correctedAmounts"

    stripped ++ JsObject(
      mrn.map("movementReferenceNumber" -> _).toSeq ++
        declaration.map("importDeclaration" -> _).toSeq ++
        amounts.map("correctedAmounts" -> _).toSeq
    )
  }
}
