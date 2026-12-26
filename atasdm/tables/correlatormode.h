/*!
 * \file correlatormode.h
 * \brief Structure that describes a correlator processing mode
 * \author Jamie Stevens
 * \version 0.1
 * \copyright GPLv3
 * \date 2023-Mar-23 Initial revision
 */

#ifndef ASDMLIB_TABLE_CORRELATORMODE_H
#define ASDMLIB_TABLE_CORRELATORMODE_H

#include "include/types.h"

/*!
 * \brief Our type definition for the CorrelatorModeTable structure
 */
typedef struct correlatormode_table_s CorrelatorModeTable;

/*!
 * \brief Structure for the (A)SDM SwitchCycle table
 */
struct correlatormode_table_s {
  /*!
   * \brief The ID tag for this correlator mode
   */
  CorrelatorModeTag correlatorModeId;
  /*!
   * \brief The number of basebands
   */
  int numBaseband;
  /*!
   * \brief Each baseband identification
   *
   * This 1D array has length numBaseband.
   */
  BasebandName *basebandNames;
  /*!
   * \brief The configuration of each baseband
   *
   * This 1D array has length numBaseband.
   */
  int *basebandConfig;
  /*!
   * \brief The accumulation mode for the correlator
   */
  AccumMode accumMode;
  /*!
   * \brief The number of data bins for switch cycles
   */
  int binMode;
  /*!
   * \brief The number of axes in the binary data blocks
   */
  int numAxes;
  /*!
   * \brief The order of axes in the binary data blocks
   *
   * This 1D array has length numAxes.
   */
  AxisName *axesOrderArray;
  /*!
   * \brief The filters used for each baseband
   *
   * This 1D array has length numBaseband.
   */
  FilterMode *filterMode;
  /*!
   * \brief The name of the correlator doing the processing
   */
  CorrelatorName correlatorName;
  /*!
   * \brief The type of the correlator
   */
  CorrelatorType correlator_type;
  /*!
   * \brief This is a linked list
   */
  CorrelatorModeTable *next;
};

// Routines we have to deal with this table, in correlatormode.c.
CorrelatorModeTable *
new_CorrelatorModeTable_row(CorrelatorModeTable **head, int num_baseband,
                            BasebandName *baseband_names, int *baseband_configs,
                            AccumMode accum_mode, int num_bins, int num_axes,
                            AxisName *axes_order, FilterMode *filter_mode,
                            CorrelatorName correlator_name, CorrelatorType correlator_type);
CorrelatorModeTable *find_CorrelatorModeTable_row(CorrelatorModeTable **head,
                                                  CorrelatorModeTag id);
void free_CorrelatorModeTable_row(CorrelatorModeTable *row);
void free_CorrelatorModeTable(CorrelatorModeTable **head);

#endif
