/*!
 * \file subscanintent.h
 * \brief The definition of the SubscanIntent enumeration and strings
 * \author Jamie Stevens
 * \version 0.1
 * \copyright GPLv3
 * \date 2023-Apr-14 Initial revision
 */

#ifndef ASDMLIB_TYPES_SUBSCANINTENT_H
#define ASDMLIB_TYPES_SUBSCANINTENT_H

/*!
 * \brief The SubscanIntent enumeration
 */
typedef enum {
  /*!
   * \brief On-source measurement
   */
  SUBSCANINTENT_ON_SOURCE = 0,
  /*!
   * \brief Off-source measurement
   */
  SUBSCANINTENT_OFF_SOURCE,
  /*!
   * \brief Pointing measurement, some antennas are on-source,
   *        some are off-source
   */
  SUBSCANINTENT_MIXED,
  /*!
   * \brief Reference measurement (used for boresight in holography)
   */
  SUBSCANINTENT_REFERENCE,
  /*!
   * \brief Antennas are scanning
   */
  SUBSCANINTENT_SCANNING,
  /*!
   * \brief Hot-load measurement
   */
  SUBSCANINTENT_HOT,
  /*!
   * \brief Ambient-load measurement
   */
  SUBSCANINTENT_AMBIENT,
  /*!
   * \brief Signal sideband measurement
   */
  SUBSCANINTENT_SIGNAL,
  /*!
   * \brief Image sideband measurement
   */
  SUBSCANINTENT_IMAGE,
  /*!
   * \brief Reserved for development
   */
  SUBSCANINTENT_TEST,
  /*!
   * \brief Unspecified
   */
  SUBSCANINTENT_UNSPECIFIED,
  /*!
   * \brief The count of subscan intents
   */
  SUBSCANINTENT_COUNT
} SubscanIntent;

/*!
 * \brief The string array for the SubscanIntent enumeration
 */
#define SUBSCANINTENT_STRINGS                                                  \
  {                                                                            \
    "ON_SOURCE", "OFF_SOURCE", "MIXED", "REFERENCE", "SCANNING", "HOT",        \
        "AMBIENT", "SIGNAL", "IMAGE", "TEST", "UNSPECIFIED"                    \
  }

#endif
