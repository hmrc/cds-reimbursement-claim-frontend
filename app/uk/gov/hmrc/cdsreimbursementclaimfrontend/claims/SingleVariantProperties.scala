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

import uk.gov.hmrc.cdsreimbursementclaimfrontend.models.declaration.ImportDeclaration
import uk.gov.hmrc.cdsreimbursementclaimfrontend.models.declaration.NdrcDetails
import uk.gov.hmrc.cdsreimbursementclaimfrontend.models.ids.MRN
import uk.gov.hmrc.cdsreimbursementclaimfrontend.models.Reimbursement
import uk.gov.hmrc.cdsreimbursementclaimfrontend.models.ReimbursementMethod
import uk.gov.hmrc.cdsreimbursementclaimfrontend.models.TaxCode
import uk.gov.hmrc.cdsreimbursementclaimfrontend.models.TaxCodes
import uk.gov.hmrc.cdsreimbursementclaimfrontend.models.UploadDocumentType
import uk.gov.hmrc.cdsreimbursementclaimfrontend.utils.OrderedMap

/** Common properties of the single claim variant. */
trait SingleVariantProperties extends CommonClaimProperties {

  override def answers: SingleVariantAnswers

  def filterAvailableDuties(duties: Seq[(TaxCode, Boolean)]): Seq[(TaxCode, Boolean)]

  /** Corrected amounts of the lead (and only) MRN of the single claim variant. */
  def getLeadCorrectedAmounts: Option[OrderedMap[TaxCode, Option[BigDecimal]]] =
    for
      mrn     <- getLeadMovementReferenceNumber
      allAmts <- answers.correctedAmounts
      perMrn  <- allAmts.get(mrn)
    yield perMrn
  
  def updateLeadCorrectedAmounts(
    f: OrderedMap[TaxCode, Option[BigDecimal]] => OrderedMap[TaxCode, Option[BigDecimal]]
  ): Either[String, Option[OrderedMap[MRN, OrderedMap[TaxCode, Option[BigDecimal]]]]] =
    getLeadMovementReferenceNumber.toRight("missing.leadMovementReferenceNumber").map { mrn =>
      val all     = answers.correctedAmounts.getOrElse(OrderedMap.empty[MRN, OrderedMap[TaxCode, Option[BigDecimal]]])
      val current = all.getOrElse(mrn, OrderedMap.empty[TaxCode, Option[BigDecimal]])
      Some(all.updated(mrn, f(current)))
    }

  /** Check if all the selected duties have correct amounts provided. */
  def hasCompleteReimbursementClaims: Boolean =
    getLeadCorrectedAmounts.exists(rc => rc.nonEmpty && rc.forall(_._2.isDefined))

  def getLeadMovementReferenceNumber: Option[MRN] =
    answers.movementReferenceNumbers.flatMap(_.headOption)

  def getLeadImportDeclaration: Option[ImportDeclaration] =
    answers.importDeclarations.flatMap(_.headOption)

  def getNdrcDetails: Option[List[NdrcDetails]] =
    getLeadImportDeclaration.flatMap(_.getNdrcDetailsList)

  def getNdrcDetailsFor(taxCode: TaxCode): Option[NdrcDetails] =
    getLeadImportDeclaration.flatMap(_.getNdrcDetailsFor(taxCode.value))

  def getAvailableDuties: Seq[(TaxCode, Boolean)] = {

    val duties: Seq[(TaxCode, Boolean)] = getNdrcDetails
      .flatMap { ndrcs =>
        val taxCodes = ndrcs
          .map(ndrc =>
            TaxCodes
              .find(ndrc.taxType)
              .map(taxCode => (taxCode, ndrc.isCmaEligible))
          )
          .collect { case Some(x) => x }
        if taxCodes.isEmpty then None else Some(taxCodes)
      }
      .getOrElse(Seq.empty)

    filterAvailableDuties(duties)
  }

  def getSelectedDuties: Option[Seq[TaxCode]] =
    getLeadCorrectedAmounts.map(_.keys.toSeq)

  def isTaxCodeSelected(taxCode: TaxCode): Boolean =
    getLeadCorrectedAmounts.exists(_.contains(taxCode))

  def isAllSelectedDutiesAreCMAEligible: Boolean =
    getLeadCorrectedAmounts.exists(isAllSelectedDutiesAreCMAEligible)

  def isAllSelectedDutiesAreCMAEligible(amounts: Map[TaxCode, Option[BigDecimal]]): Boolean =
    amounts.keySet
      .map(getNdrcDetailsFor)
      .collect { case Some(d) => d }
      .forall(_.isCmaEligible)

  def getSelectedTaxCodesWithCorrectAmount: Seq[(TaxCode, BigDecimal)] =
    getLeadCorrectedAmounts
      .map(
        _.collect { case (taxCode, Some(correctAmount)) => (taxCode, correctAmount) }.toSeq
      )
      .getOrElse(Seq.empty)

  def getAvailableTaxCodesWithPaidAmounts: Seq[(TaxCode, BigDecimal)] =
    getLeadImportDeclaration
      .flatMap(_.getNdrcDutiesWithAmount)
      .getOrElse(Seq.empty)

  def getReimbursements: Seq[Reimbursement] = {
    val taxCodesWithPaidAmounts: Map[TaxCode, BigDecimal] =
      getAvailableTaxCodesWithPaidAmounts.toMap

    getLeadCorrectedAmounts
      .map(
        _.toSeq
          .flatMap {
            case (taxCode, Some(reimbursementClaim)) =>
              taxCodesWithPaidAmounts.get(taxCode) match {
                case Some(paidAmount) =>
                  Reimbursement.fromCorrectedAmount(
                    taxCode,
                    reimbursementClaim,
                    getDefaultReimbursementMethod,
                    paidAmount
                  )

                case None => Seq.empty
              }

            case _ => Seq.empty
          }
      )
      .getOrElse(Seq.empty)
  }

  def getDefaultReimbursementMethod: ReimbursementMethod =
    answers.reimbursementMethod.getOrElse(ReimbursementMethod.BankAccountTransfer)

  def getUKDutyReimbursementTotal: Option[BigDecimal] =
    getReimbursementTotalBy(TaxCodes.ukTaxCodeSet)

  def getEUDutyReimbursementTotal: Option[BigDecimal] =
    getReimbursementTotalBy(TaxCodes.euTaxCodeSet)

  def getExciseDutyReimbursementTotal: Option[BigDecimal] =
    getReimbursementTotalBy(TaxCodes.exciseTaxCodeSet)

  private def getReimbursementTotalBy(include: TaxCode => Boolean): Option[BigDecimal] =
    getReimbursements.foldLeft[Option[BigDecimal]](None) { case (a, Reimbursement(taxCode, amount, _, _, _)) =>
      if include(taxCode) then Some(a.getOrElse(BigDecimal("0.00")) + amount)
      else a
    }

  def getTotalReimbursementAmount: BigDecimal =
    getReimbursements.map(_.amount).sum

  override def getDocumentTypesIfRequired: Option[Seq[UploadDocumentType]] =
    Some(UploadDocumentType.overpaymentsSingleDocumentTypes)

  def hasCmaReimbursementMethod =
    answers.reimbursementMethod.contains(ReimbursementMethod.CurrentMonthAdjustment)

}
