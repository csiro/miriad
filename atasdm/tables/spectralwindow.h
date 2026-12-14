/*!
 * \file spectralwindow.h
 * \brief Structure that describes all the spectral windows in a dataset
 * \author Jamie Stevens
 * \version 0.1
 * \copyright GPLv3
 * \date 2023-Mar-14 Initial revision
 */

#ifndef ASDMLIB_TABLE_SPECTRALWINDOW_H
#define ASDMLIB_TABLE_SPECTRALWINDOW_H

#include <stdbool.h>
#include "include/types.h"

/*!
 * \brief Our type definition for the SpectralWindow structure
 */
typedef struct spectralwindow_table_s SpectralWindowTable;

/*!
 * \brief Structure for the (A)SDM spectral window table
 */
struct spectralwindow_table_s {
  /*!
   * \brief The ID tag for this spectral window
   */
  SpectralWindowTag spectralWindowId;
  /*!
   * \brief The baseband identifier (i.e. where did this spectral window
   *        come from)
   */
  BasebandName basebandName;
  /*!
   * \brief The net sideband of this spectral window
   */
  NetSideband netSideband;
  /*!
   * \brief The number of frequency channels
   */
  unsigned long int numChan;
  /*!
   * \brief The reference frequency in Hz
   */
  double refFreq;
  /*!
   * \brief The sideband processing mode (i.e. how did the sideband get
   *        selected)
   */
  SidebandProcessingMode sidebandProcessingMode;
  /*!
   * \brief The total bandwidth in Hz
   */
  double totBandwidth;
  /*!
   * \brief The windowing function for the channel data
   */
  WindowFunction windowFunction;
  /*!
   * \brief The number of channels used in any post-FFT averaging
   */
  int numBin;
  /*!
   * \brief The frequency of the first channel in Hz
   */
  double chanFreqStart;
  /*!
   * \brief The increment between two successive frequency channels in Hz
   */
  double chanFreqStep;
  /*!
   * \brief The entire array of frequencies in Hz
   *
   * This array has length numChan.
   */
  double *chanFreqArray;
  /*!
   * \brief The nominal channel width in Hz
   */
  double chanWidth;
  /*!
   * \brief The entire array of channel widths in Hz
   *
   * This array has length numChan.
   */
  double *chanWidthArray;
  /*!
   * \brief The number of bits used in the signal representation
   */
  CorrelationBit correlationBit;
  /*!
   * \brief The effective noise bandwidth in Hz
   */
  double effectiveBw;
  /*!
   * \brief The array of effective bandwidths
   *
   * This array has length numChan.
   */
  double *effectiveBwArray;
  /*!
   * \brief The frequency group number
   */
  int freqGroup;
  /*!
   * \brief The frequency group name
   */
  char freqGroupName[TAG_LENGTH];
  /*!
   * \brief Indicates if each channel is a line (true) or a baseline (false)
   *
   * This array has length numChan.
   */
  bool *lineArray;
  /*!
   * \brief The reference frame of the frequencies
   */
  FrequencyReferenceCode measFreqRef;
  /*!
   * \brief The name for this spectral window
   */
  char name[TAG_LENGTH];
  /*!
   * \brief Indicates if the data are oversampled (true) or not (false)
   */
  bool oversampling;
  /*!
   * \brief Indicates if a quantization correction has been applied (true)
   *        or not applied (false)
   */
  bool quantization;
  /*!
   * \brief The reference channel "number", the equivalent channel number
   *        corresponding to the reference frequency
   */
  double refChan;
  /*!
   * \brief The effective spectral resolution of one channel in Hz
   */
  double resolution;
  /*!
   * \brief The array of effective spectral resolutions in Hz
   *
   * This array has length numChan.
   */
  double *resolutionArray;
  /*!
   * \brief The number of associated spectral windows in this table
   */
  int numAssocValues;
  /*!
   * \brief The nature of each association
   *
   * This array has length numAssocValues.
   */
  SpectralResolutionType *assocNature;
  /*!
   * \brief The list of associated spectral window IDs
   *
   * This array has length numAssocValues.
   */
  SpectralWindowTag *assocSpectralWindowId;
  /*!
   * \brief This is a linked list
   */
  SpectralWindowTable *next;
};

// Routines we have to deal with this table, in spectralwindow.c.
SpectralWindowTable *new_SpectralWindowTable_row_simple(
    SpectralWindowTable **head, BasebandName baseband_name, NetSideband net_sideband,
    unsigned long int num_chan, double ref_freq, double ref_chan,
    SidebandProcessingMode sideband_processing_mode, double total_bandwidth,
    WindowFunction window_function, int num_bin, double chan_freq_start,
    double chan_freq_step, double chan_width, CorrelationBit correlation_bit,
    double effective_bw, FrequencyReferenceCode meas_freq_ref, char *sw_name,
    bool oversampling, bool quantization, double resolution);
SpectralWindowTable *find_SpectralWindowTable_row(SpectralWindowTable **head,
                                                  SpectralWindowTag id);
void free_SpectralWindowTable_row(SpectralWindowTable *row);
void free_SpectralWindowTable(SpectralWindowTable **head);

#endif
