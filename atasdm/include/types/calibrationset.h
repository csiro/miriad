/*!
 * \file calibrationset.h
 * \brief The definition of the CalibrationSet enumeration and strings
 * \author Jamie Stevens
 * \version 0.1
 * \copyright GPLv3
 * \date 2023-Apr-26 Initial revision
 */

#ifndef ASDMLIB_TYPES_CALIBRATIONSET_H
#define ASDMLIB_TYPES_CALIBRATIONSET_H

/*!
 * \brief The CalibrationSet enumeration
 */
typedef enum {
  /*!
   * \brief Scan is not part of a calibration set
   */
  CALIBRATIONSET_NONE = 0,
  /*!
   * \brief Amplitude calibration scan (calibration curve to be derived)
   */
  CALIBRATIONSET_AMPLI_CURVE,
  /*!
   * \brief Antenna positions measurement
   */
  CALIBRATIONSET_ANTENNA_POSITIONS,
  /*!
   * \brief Phase calibration scan (calibration curve to be derived)
   */
  CALIBRATIONSET_PHASE_CURVE,
  /*!
   * \brief Pointing calibration scan (pointing model to be derived)
   */
  CALIBRATIONSET_POINTING_MODEL,
  /*!
   * \brief Accumulate a scan in a calibration set
   */
  CALIBRATIONSET_ACCUMULATE,
  /*!
   * \brief Reserved for development
   */
  CALIBRATIONSET_TEST,
  /*!
   * \brief Unspecified calibration intent
   */
  CALIBRATIONSET_UNSPECIFIED,
  /*!
   * \brief The count of calibration set types
   */
  CALIBRATIONSET_COUNT
} CalibrationSet;

/*!
 * \brief The string array for the CalibrationSet enumeration
 */
#define CALIBRATIONSET_STRINGS                                                 \
  {                                                                            \
    "NONE", "AMPLI_CURVE", "ANTENNA_POSITION", "PHASE_CURVE",                  \
        "POINTING_MODEL", "ACCUMULATE", "TEST", "UNSPECIFIED"                  \
  }

#endif
