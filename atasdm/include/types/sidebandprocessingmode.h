/*!
 * \file sidebandprocessingmode.h
 * \brief The definition of the SidebandProcessingMode enumeration and strings
 * \author Jamie Stevens
 * \version 0.1
 * \copyright GPLv3
 * \date 2023-Mar-14 Initial revision
 */

#ifndef ASDMLIB_TYPES_SIDEBANDPROCESSINGMODE_H
#define ASDMLIB_TYPES_SIDEBANDPROCESSINGMODE_H

/*!
 * \brief The sideband processing mode enumeration
 */
typedef enum {
  /*!
   * \brief No processing
   */
  SIDEBANDPROCESSINGMODE_NONE = 0,
  /*!
   * \brief Side band separation using 90-degree phase shifting
   */
  SIDEBANDPROCESSINGMODE_PHASE_SWITCH_SEPARATION,
  /*!
   * \brief Side band separation using offsets of first and second oscillators
   */
  SIDEBANDPROCESSINGMODE_FREQUENCY_OFFSET_SEPARATION,
  /*!
   * \brief Side band rejection 90-degree phase switching
   */
  SIDEBANDPROCESSINGMODE_PHASE_SWITCH_REJECTION,
  /*!
   * \brief Side band rejection using offsets of first and second oscillators
   */
  SIDEBANDPROCESSINGMODE_FREQUENCY_OFFSET_REJECTION,
  /*!
   * \brief The count of sideband processing modes
   */
  SIDEBANDPROCESSINGMODE_COUNT
} SidebandProcessingMode;

/*!
 * \brief The string array for the sideband processing mode
 */
#define SIDEBANDPROCESSINGMODE_STRINGS                                         \
  {                                                                            \
    "NONE", "PHASE_SWITCH_SEPARATION", "FREQUENCY_OFFSET_SEPARATION",          \
        "PHASE_SWITCH_REJECTION", "FREQUENCY_OFFSET_REJECTION"                 \
  }

#endif
