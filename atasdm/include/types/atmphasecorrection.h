/*!
 * \file atmphasecorrection.h
 * \brief The definition of the AtmPhaseCorrection enumeration and strings
 * \author Jamie Stevens
 * \version 0.1
 * \copyright GPLv3
 * \date 2023-Mar-24 Initial revision
 */

#ifndef ASDMLIB_TYPES_ATMPHASECORRECTION_H
#define ASDMLIB_TYPES_ATMPHASECORRECTION_H

/*!
 * \brief The AtmPhaseCorrection enumeration
 */
typedef enum {
  /*!
   * \brief Data has no WVR phase correction
   */
  ATMPHASECORRECTION_AP_UNCORRECTED = 0,
  /*!
   * \brief Data phases have been corrected using WVR data
   */
  ATMPHASECORRECTION_AP_CORRECTED,
  /*!
   * \brief The count of phase corrections
   */
  ATMPHASECORRECTION_COUNT
} AtmPhaseCorrection;

/*!
 * \brief The string array for the AtmPhaseCorrection enumeration
 */
#define ATMPHASECORRECTION_STRINGS                                             \
  { "AP_UNCORRECTED", "AP_CORRECTED" }

#endif
