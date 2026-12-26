/*!
 * \file receiversideband.h
 * \brief The definition of the ReceiverSideband enumeration and strings
 * \author Jamie Stevens
 * \version 0.1
 * \copyright GPLv3
 * \date 2023-Mar-16 Initial revision
 */

#ifndef ASDMLIB_TYPES_RECEIVERSIDEBAND_H
#define ASDMLIB_TYPES_RECEIVERSIDEBAND_H

/*!
 * \brief The receiver sideband enumeration
 */
typedef enum {
  /*!
   * \brief Direct output signal (no frequency conversion)
   */
  RECEIVERSIDEBAND_NOSB = 0,
  /*!
   * \brief Double sideband output
   */
  RECEIVERSIDEBAND_DSB,
  /*!
   * \brief Single side band receiver
   */
  RECEIVERSIDEBAND_SSB,
  /*!
   * \brief Receiver with dual output
   */
  RECEIVERSIDEBAND_TSB,
  /*!
   * \brief The count of receiver sidebands
   */
  RECEIVERSIDEBAND_COUNT
} ReceiverSideband;

/*!
 * \brief The string array for the receiver sidebands
 */
#define RECEIVERSIDEBAND_STRINGS                                               \
  { "NOSB", "DSB", "SSB", "TSB" }


#endif
