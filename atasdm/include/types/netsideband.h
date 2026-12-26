/*!
 * \file netsideband.h
 * \brief The definition of the NetSideband enumeration and strings
 * \author Jamie Stevens
 * \version 0.1
 * \copyright GPLv3
 * \date 2023-Mar-14 Initial revision
 */

#ifndef ASDMLIB_TYPES_NETSIDEBAND_H
#define ASDMLIB_TYPES_NETSIDEBAND_H

/*!
 * \brief The net sideband enumeration
 */
typedef enum {
  /*!
   * \brief No side band (no frequency conversion)
   */
  NETSIDEBAND_NOSB = 0,
  /*!
   * \brief Lower side band
   */
  NETSIDEBAND_LSB,
  /*!
   * \brief Upper side band
   */
  NETSIDEBAND_USB,
  /*!
   * \brief Double side band
   */
  NETSIDEBAND_DSB,
  /*!
   * \brief The count of sidebands
   */
  NETSIDEBAND_COUNT
} NetSideband;

/*!
 * \brief The string array for the sideband names
 */
#define NETSIDEBAND_STRINGS                                                    \
  { "NOSB", "LSB", "USB", "DSB" }

#endif
