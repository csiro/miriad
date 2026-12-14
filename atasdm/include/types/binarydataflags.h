/*!
 * \file binarydataflags.h
 * \brief The definition of the BinaryDataFlags enumeration and strings
 * \author Jamie Stevens
 * \version 0.1
 * \copyright GPLv3
 * \date 2026-Feb-13 Initial revision
 */

#ifndef ASDMLIB_TYPES_BINARYDATAFLAGS_H
#define ASDMLIB_TYPES_BINARYDATAFLAGS_H

/*!
 * \brief The binary data flags enumeration
 *
 * This enumeration is actually a binary bit designation,
 * so each of these will be turned into a binary number.
 */
typedef enum {
  NO_FLAGGING_PRESENT = 0,
  INTEGRATION_FULLY_BLANKED = 1<<0,
  WVR_APC = 1<<1,
  CORRELATOR_MISSING_STATUS = 1<<2,
  MISSING_ANTENNA_EVENT = 1<<3,
  DELTA_SIGMA_OVERFLOW = 1<<4,
  DELAY_CORRECTION_NOT_APPLIED = 1<<5,
  SYNCHRONIZATION_ERROR = 1<<6,
  FFT_OVERFLOW = 1<<7,
  TFB_SCALING_FACTOR_NOT_RETRIEVED = 1<<8,
  ZERO_LAG_NOT_RECEIVED = 1<<9,
  SIGMA_OVERFLOW = 1<<10,
  UNUSABLE_CAI_OUTPUT = 1<<11,
  QC_FAILED = 1<<12,
  NOISY_TDM_CHANNELS = 1<<13,
  SPECTRAL_NORMALIZATION_FAILED = 1<<14,
  DROPPED_PACKETS = 1<<15,
  DETECTOR_SATURATED = 1<<16,
  NO_DATA_FROM_DIGITAL_POWER_METER = 1<<17,
  RESERVED_18 = 1<<18,
  RESERVED_19 = 1<<19,
  RESERVED_20 = 1<<20,
  RESERVED_21 = 1<<21,
  RESERVED_22 = 1<<22,
  RESERVED_23 = 1<<23,
  RESERVED_24 = 1<<24,
  RESERVED_25 = 1<<25,
  RESERVED_26 = 1<<26,
  RESERVED_27 = 1<<27,
  RESERVED_28 = 1<<28,
  RESERVED_29 = 1<<29,
  RESERVED_30 = 1<<30,
  ALL_PURPOSE_ERROR = 1<<31
} BinaryDataFlag;

#endif
