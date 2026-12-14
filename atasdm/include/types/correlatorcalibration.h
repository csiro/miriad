/*!
 * \file correlatorcalibration.h
 * \brief The definition of the CorrelatorCalibration enumeration and strings
 * \author Jamie Stevens
 * \version 0.1
 * \copyright GPLv3
 * \date 2023-Apr-14 Initial revision
 */

#ifndef ASDMLIB_TYPES_CORRELATORCALIBRATION_H
#define ASDMLIB_TYPES_CORRELATORCALIBRATION_H

/*!
 * \brief The CorrelatorCalibration enumeration
 */
typedef enum {
  /*!
   * \brief No internal correlator calibration
   */
  CORRELATORCALIBRATION_NONE = 0,
  /*!
   * \brief Internal correlator calibration
   */
  CORRELATORCALIBRATION_CORRELATOR_CALIBRATION,
  /*!
   * \brief A real observation
   */
  CORRELATORCALIBRATION_REAL_OBSERVATION,
  /*!
   * \brief The count of correlator calibrations
   */
  CORRELATORCALIBRATION_COUNT
} CorrelatorCalibration;

/*!
 * \brief The string array for the CorrelatorCalibration enumeration
 */
#define CORRELATORCALIBRATION_STRINGS                                          \
  { "NONE", "CORRELATOR_CALIBRATION", "REAL_OBSERVATION" }

#endif
