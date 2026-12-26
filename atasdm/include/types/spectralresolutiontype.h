/*!
 * \file spectralresolutiontype.h
 * \brief The definition of the SpectralResolutionType enumeration and strings
 * \author Jamie Stevens
 * \version 0.1
 * \copyright GPLv3
 * \date 2023-Mar-14 Initial revision
 */

#ifndef ASDMLIB_TYPES_SPECTRALRESOLUTIONTYPE_H
#define ASDMLIB_TYPES_SPECTRALRESOLUTIONTYPE_H

/*!
 * \brief The spectral resolution type enumeration
 */
typedef enum {
  /*!
   * \brief Averaging more than one channel together
   */
  SPECTRALRESOLUTIONTYPE_CHANNEL_AVERAGE = 0,
  /*!
   * \brief Average all channels together
   */
  SPECTRALRESOLUTIONTYPE_BASEBAND_WIDE,
  /*!
   * \brief Output at full resolution
   */
  SPECTRALRESOLUTIONTYPE_FULL_RESOLUTION,
  /*!
   * \brief Output zoom resolution (ATCA addition)
   */
  SPECTRALRESOLUTIONTYPE_ZOOM,
  /*!
   * \brief The count of sideband processing modes
   */
  SPECTRALRESOLUTIONTYPE_COUNT
} SpectralResolutionType;

/*!
 * \brief The string array for the frequency reference codes
 */
#define SPECTRALRESOLUTIONTYPE_STRINGS                                         \
  { "CHANNEL_AVERAGE", "BASEBAND_WIDE", "FULL_RESOLUTION", "ZOOM" }


#endif
