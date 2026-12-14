/*!
 * \file switchingmode.h
 * \brief The definition of the SwitchingMode enumeration and strings
 * \author Jamie Stevens
 * \version 0.1
 * \copyright GPLv3
 * \date 2023-Apr-14 Initial revision
 */

#ifndef ASDMLIB_TYPES_SWITCHINGMODE_H
#define ASDMLIB_TYPES_SWITCHINGMODE_H

/*!
 * \brief The SwitchingMode enumeration
 */
typedef enum {
  /*!
   * \brief No switching
   */
  SWITCHINGMODE_NO_SWITCHING = 0,
  /*!
   * \brief Receiver beam is switched between sky and load
   */
  SWITCHINGMODE_LOAD_SWITCHING,
  /*!
   * \brief Antenna (main reflector) pointing direction is switched
   */
  SWITCHINGMODE_POSITION_SWITCHING,
  /*!
   * \brief 90 degrees phase switching
   */
  SWITCHINGMODE_PHASE_SWITCHING,
  /*!
   * \brief LO frequency is switched
   */
  SWITCHINGMODE_FREQUENCY_SWITCHING,
  /*!
   * \brief Switching between different directions by nutating the sub-reflector
   */
  SWITCHINGMODE_NUTATOR_SWITCHING,
  /*!
   * \brief Switching using a chopper wheel
   */
  SWITCHINGMODE_CHOPPER_WHEEL,
  /*!
   * \brief The count of switching modes
   */
  SWITCHINGMODE_COUNT
} SwitchingMode;

/*!
 * \brief The string array for the SwitchingMode enumeration
 */
#define SWITCHINGMODE_STRINGS                                                  \
  {                                                                            \
    "NO_SWITCHING", "LOAD_SWITCHING", "POSITION_SWITCHING", "PHASE_SWITCHING", \
        "FREQUENCY_SWITCHING", "NUTATOR_SWITCHING", "CHOPPER_WHEEL"            \
  }

#endif
