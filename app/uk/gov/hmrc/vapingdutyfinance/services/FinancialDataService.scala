/*
 * Copyright 2025 HM Revenue & Customs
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

package uk.gov.hmrc.vapingdutyfinance.services

import play.api.Logging
import uk.gov.hmrc.http.HeaderCarrier
import uk.gov.hmrc.vapingdutyfinance.connectors.FinancialDataConnector
import uk.gov.hmrc.vapingdutyfinance.models.*
import uk.gov.hmrc.vapingdutyfinance.models.financialdata.*
import uk.gov.hmrc.vapingdutyfinance.models.transactions.{PaymentOnAccount as PaymentOnAccountTransaction, *}

import java.time.{Clock, LocalDate}
import javax.inject.{Inject, Singleton}
import scala.concurrent.{ExecutionContext, Future}

@Singleton
class FinancialDataService @Inject()(
                                      connector: FinancialDataConnector,
                                      clock: Clock
                                    )(using ExecutionContext) extends Logging {

  private val UNKNOWN_CHARGE_REFERENCE    = "unknown"
  private val TO_TRANSACTION_LOG_PREFIX   = "[FinancialDataService][toTransaction]"
  private val DROPPING_TRANSACTION_SUFFIX = "- dropping transaction"
  private val VPD_CONTRACT_OBJECT_TYPE    = "ZVPD"

  def getPayments(
                   vpdId: String,
                   dateFrom: Option[LocalDate],
                   dateTo: Option[LocalDate]
                 )(using HeaderCarrier): Future[PaymentsResponse] =
    getFinancialData(vpdId, dateFrom, dateTo).map(response => transformToPayments(response))

  def getTransactions(
                       vpdId: String,
                       dateFrom: Option[LocalDate],
                       dateTo: Option[LocalDate]
                     )(using HeaderCarrier): Future[FinancialTransactionsResponse] =
    getFinancialData(vpdId, dateFrom, dateTo).map(response => transformToTransactions(response))

  private def getFinancialData(
                                vpdId: String,
                                dateFrom: Option[LocalDate],
                                dateTo: Option[LocalDate]
                              )(using HeaderCarrier): Future[FinancialDataResponse] = {
    val effectiveDateFrom = dateFrom.getOrElse(LocalDate.now(clock).minusYears(1))
    val effectiveDateTo   = dateTo  .getOrElse(LocalDate.now(clock))

    connector.getFinancialData(vpdId, effectiveDateFrom, effectiveDateTo)
  }

  private def transformToTransactions(response: FinancialDataResponse): FinancialTransactionsResponse =
    FinancialTransactionsResponse(
      transactions        = documentsOf(response).filter(isVpdRegime).flatMap(toTransaction),
      totalAccountBalance = totalAccountBalanceOf(response)
    )

  private def toTransaction(doc: DocumentDetails): Option[FinancialTransaction] =
    lineItems(doc).headOption.flatMap { firstLineItem =>
      val chargeReference   = doc.chargeReferenceNumber
      val outstandingAmount = doc.documentOutstandingAmount.getOrElse(BigDecimal(0))
      val clearedAmount     = doc.documentClearedAmount.getOrElse(BigDecimal(0))
      val clearedDate       = mostRecentPaymentDate(doc)
      val dueDate           = firstLineItem.netDueDate

      firstLineItem.mainTransaction.flatMap(MainTransactionType.fromCode).map {
        case MainTransactionType.Return =>
          Return(
            chargeReference,
            outstandingAmount,
            clearedAmount,
            clearedDate,
            dueDate,
            firstLineItem.periodKey,
            firstLineItem.periodFromDate
          )
        case MainTransactionType.LatePaymentInterest =>
          LatePaymentInterest(
            chargeReference,
            outstandingAmount,
            clearedAmount,
            clearedDate,
            dueDate
          )
        case MainTransactionType.CentralAssessment =>
          CentralAssessment(
            chargeReference,
            outstandingAmount,
            clearedAmount,
            clearedDate,
            dueDate,
            firstLineItem.periodKey,
            firstLineItem.periodFromDate
          )
        case MainTransactionType.CentralAssessmentInterest =>
          CentralAssessmentInterest(
            chargeReference,
            outstandingAmount,
            clearedAmount,
            clearedDate,
            dueDate
          )
        case MainTransactionType.PaymentOnAccount =>
          PaymentOnAccountTransaction(
            chargeReference,
            outstandingAmount,
            clearedAmount,
            clearedDate,
            dueDate,
            doc.documentTotalAmount.getOrElse(BigDecimal(0)),
            doc.postingDate,
            doc.contractObjectType
          )
      }.orElse {
        val chargeReferenceForLog = chargeReference.getOrElse(UNKNOWN_CHARGE_REFERENCE)
        firstLineItem.mainTransaction match {
          case Some(code) =>
            logger.error(
              s"$TO_TRANSACTION_LOG_PREFIX Unknown main transaction code '$code' for charge reference " +
                s"$chargeReferenceForLog $DROPPING_TRANSACTION_SUFFIX"
            )
          case None =>
            logger.error(
              s"$TO_TRANSACTION_LOG_PREFIX Missing main transaction code for charge reference " +
                s"$chargeReferenceForLog $DROPPING_TRANSACTION_SUFFIX"
            )
        }
        None
      }
    }

  private def documentsOf(response: FinancialDataResponse): Seq[DocumentDetails] =
    response.success.financialData.flatMap(_.documentDetails).getOrElse(Seq.empty)

  private def totalAccountBalanceOf(response: FinancialDataResponse): Option[BigDecimal] =
    response.success.financialData
      .flatMap(_.totalisation)
      .flatMap(_.regimeTotalisation)
      .flatMap(_.totalAccountBalance)

  private def transformToPayments(response: FinancialDataResponse): PaymentsResponse = {
    val documents = response.success.financialData.flatMap(_.documentDetails).getOrElse(Seq.empty)
    val totalAccountBalance = response.success.financialData
      .flatMap(_.totalisation)
      .flatMap(_.regimeTotalisation)
      .flatMap(_.totalAccountBalance)

    val (paymentOnAccountDocs, outstandingAndCleared) = documents.partition(isPaymentOnAccountDocument)

    val outstanding = outstandingAndCleared
      .filter(_.documentOutstandingAmount.exists(_ != 0))
      .flatMap(toOutstandingPayments)
      .filter(hasRequiredPeriod)

    val cleared = outstandingAndCleared
      .filter(_.documentClearedAmount.exists(_ > 0))
      .flatMap(toClearedPayments)

    val paymentOnAccount = paymentOnAccountDocs.map(toPaymentOnAccount)

    PaymentsResponse(
      outstanding = outstanding,
      paymentOnAccount = paymentOnAccount,
      cleared = cleared,
      totalAccountBalance = totalAccountBalance
    )
  }

  private def lineItems(doc: DocumentDetails): Seq[LineItemDetails] =
    doc.lineItemDetails.getOrElse(Seq.empty)

  private def isPaymentOnAccount(lineItem: LineItemDetails): Boolean =
    lineItem.mainTransaction.contains(MainTransactionType.PaymentOnAccount.code)

  private def isVpdRegime(doc: DocumentDetails): Boolean =
    doc.contractObjectType.contains(VPD_CONTRACT_OBJECT_TYPE)

  private def isPaymentOnAccountDocument(doc: DocumentDetails): Boolean =
    lineItems(doc).exists(isPaymentOnAccount) && isVpdRegime(doc)

  private def toOutstandingPayments(doc: DocumentDetails): Seq[OutstandingPayment] =
    lineItems(doc).headOption.flatMap { firstLineItem =>
      firstLineItem.mainTransaction
        .flatMap(MainTransactionType.fromCode)
        .map { mainTransactionType =>
          OutstandingPayment(
            chargeReference = doc.chargeReferenceNumber,
            amountDue       = doc.documentOutstandingAmount.getOrElse(BigDecimal(0)),
            dueDate         = firstLineItem.netDueDate,
            status          = determineStatus(firstLineItem.netDueDate),
            mainTransaction = mainTransactionType,
            periodKey       = firstLineItem.periodKey,
            periodFromDate  = firstLineItem.periodFromDate
          )
        }
        .orElse {
          firstLineItem.mainTransaction.foreach { code =>
            logger.error(
              s"Unknown or non-displayable main transaction code '$code' for charge reference " +
                s"${doc.chargeReferenceNumber.getOrElse(UNKNOWN_CHARGE_REFERENCE)} - dropping outstanding payment"
            )
          }
          None
        }
    }.toSeq

  private def hasRequiredPeriod(payment: OutstandingPayment): Boolean = {
    val isMissingPeriod = payment.mainTransaction == MainTransactionType.CentralAssessment &&
      (payment.periodKey.isEmpty || payment.periodFromDate.isEmpty)

    if (isMissingPeriod) {
      logger.error(
        "[FinancialDataService][hasRequiredPeriod] Central assessment for charge reference " +
          s"${payment.chargeReference.getOrElse(UNKNOWN_CHARGE_REFERENCE)} has no period key or period from date - dropping outstanding payment"
      )
    }
    !isMissingPeriod
  }

  private def toClearedPayments(doc: DocumentDetails): Seq[ClearedPayment] =
    Seq(
      ClearedPayment(
        chargeReference = doc.chargeReferenceNumber,
        amountPaid      = doc.documentClearedAmount.getOrElse(BigDecimal(0)),
        clearedDate     = mostRecentPaymentDate(doc)
      )
    )

  private def mostRecentPaymentDate(doc: DocumentDetails): Option[LocalDate] = {
    lineItems(doc)
      .flatMap(_.clearingDate)
      .maxOption
  }

  private def toPaymentOnAccount(doc: DocumentDetails): PaymentOnAccount =
    PaymentOnAccount(
      amount = doc.documentTotalAmount.getOrElse(BigDecimal(0)).abs,
      paymentDate = doc.postingDate
    )

  private def determineStatus(netDueDate: Option[LocalDate]): PaymentStatus = {
    netDueDate match {
      case Some(dueDate) if dueDate.isBefore(LocalDate.now(clock)) => PaymentStatus.Overdue
      case Some(_) => PaymentStatus.Due
      case None => PaymentStatus.Due
    }
  }
}
