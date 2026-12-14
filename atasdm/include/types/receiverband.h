/*!
 * \file receiverband.h
 * \brief The definition of the ReceiverBand enumeration and strings
 * \author Jamie Stevens
 * \version 0.1
 * \copyright GPLv3
 * \date 2023-Mar-14 Initial revision
 */

#ifndef ASDMLIB_TYPES_RECEIVERBAND_H
#define ASDMLIB_TYPES_RECEIVERBAND_H

/*!
 * \brief The frequency band enumeration
 */
typedef enum {
  /*!
   * \brief ALMA Receiver band 01
   */
  RECEIVERBAND_ALMA_RB_01 = 0,
  /*!
   * \brief ALMA Receiver band 02
   */
  RECEIVERBAND_ALMA_RB_02,
  /*!
   * \brief ALMA Receiver band 03
   */
  RECEIVERBAND_ALMA_RB_03,
  /*!
   * \brief ALMA Receiver band 04
   */
  RECEIVERBAND_ALMA_RB_04,
  /*!
   * \brief ALMA Receiver band 05
   */
  RECEIVERBAND_ALMA_RB_05,
  /*!
   * \brief ALMA Receiver band 06
   */
  RECEIVERBAND_ALMA_RB_06,
  /*!
   * \brief ALMA Receiver band 07
   */
  RECEIVERBAND_ALMA_RB_07,
  /*!
   * \brief ALMA Receiver band 08
   */
  RECEIVERBAND_ALMA_RB_08,
  /*!
   * \brief ALMA Receiver band 09
   */
  RECEIVERBAND_ALMA_RB_09,
  /*!
   * \brief ALMA Receiver band 10
   */
  RECEIVERBAND_ALMA_RB_10,
  /*!
   * \brief All ALMA receiver bands
   */
  RECEIVERBAND_ALMA_RB_ALL,
  /*!
   * \brief ALMA transmitter Holography receiver
   */
  RECEIVERBAND_ALMA_HOLOGRAPHY_RECEIVER,
  /*!
   * \brief Plateau de Bure receiver band 1
   */
  RECEIVERBAND_BURE_01,
  /*!
   * \brief Plateau de Bure receiver band 2
   */
  RECEIVERBAND_BURE_02,
  /*!
   * \brief Plateau de Bure receiver band 3
   */
  RECEIVERBAND_BURE_03,
  /*!
   * \brief Plateau de Bure receiver band 4
   */
  RECEIVERBAND_BURE_04,
  /*!
   * \brief ELVA band 4
   */
  RECEIVERBAND_EVLA_4,
  /*!
   * \brief EVLA P band
   */
  RECEIVERBAND_EVLA_P,
  /*!
   * \brief EVLA L band
   */
  RECEIVERBAND_EVLA_L,
  /*!
   * \brief EVLA C band
   */
  RECEIVERBAND_EVLA_C,
  /*!
   * \brief EVLA S band
   */
  RECEIVERBAND_EVLA_S,
  /*!
   * \brief EVLA X band
   */
  RECEIVERBAND_EVLA_X,
  /*!
   * \brief EVLA Ku band
   */
  RECEIVERBAND_EVLA_Ku,
  /*!
   * \brief EVLA K band
   */
  RECEIVERBAND_EVLA_K,
  /*!
   * \brief EVLA Ka band
   */
  RECEIVERBAND_EVLA_Ka,
  /*!
   * \brief EVLA Q band
   */
  RECEIVERBAND_EVLA_Q,
  /*!
   * \brief receiver band of unspecified origin
   */
  RECEIVERBAND_UNSPECIFIED,
  /*!
   * \brief ATCA 16cm band
   */
  RECEIVERBAND_ATCA_16CM,
  /*!
   * \brief ATCA 4cm band
   */
  RECEIVERBAND_ATCA_4CM,
  /*!
   * \brief ATCA 15mm band
   */
  RECEIVERBAND_ATCA_15MM,
  /*!
   * \brief ATCA 7mm band
   */
  RECEIVERBAND_ATCA_7MM,
  /*!
   * \brief ATCA 3mm band
   */
  RECEIVERBAND_ATCA_3MM,
  /*!
   * \brief The count of receiver bands
   */
  RECEIVERBAND_COUNT
} ReceiverBand;

/*!
 * \brief The string array for the ReceiverBand enumeration
 */
#define RECEIVERBAND_STRINGS                                                   \
  {                                                                            \
    "ALMA_RB_01", "ALMA_RB_02", "ALMA_RB_03", "ALMA_RB_04", "ALMA_RB_05",      \
        "ALMA_RB_06", "ALMA_RB_07", "ALMA_RB_08", "ALMA_RB_09", "ALMA_RB_10",  \
        "ALMA_RB_ALL", "ALMA_HOLOGRAPHY_RECEIVER", "BURE_01", "BURE_02",       \
        "BURE_03", "BURE_04", "EVLA_4", "EVLA_P", "EVLA_L", "EVLA_C",          \
        "EVLA_S", "EVLA_X", "EVLA_Ku", "EVLA_K", "EVLA_Ka", "EVLA_Q",          \
        "UNSPECIFIED", "ATCA_16CM", "ATCA_4CM", "ATCA_15MM", "ATCA_7MM",       \
        "ATCA_3MM"                                                             \
  }


#endif
