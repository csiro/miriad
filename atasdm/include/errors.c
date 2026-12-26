/*!
 * \file errors.c
 * \brief Error code translation routine
 * \author Jamie Stevens
 * \version 0.1
 * \copyright GPLv3
 * \date 2022-Feb-24 Initial revision
 */

#include <stdio.h>
#include "include/errors.h"

#define MAXLENGTH_ERROR_STRING 10000


/*!
* \brief Initialise the error structure
* \param error the error structure
*/
void asdm_init_error(asdmlib_err* error) {
  error->errorcode = ASDMLIB_ERROR_NO_ERROR;
  error->error_sourcefile = NULL;
  error->error_linenumber = 0;
  error->error_xml = NULL;
}


const char *asdm_error_string(asdmlib_err *error) {
  static const char *error_strings[ASDMLIB_GENERIC_ERROR + 1] = ASDMLIB_ERRORS_STRINGS;
  static char err_string[MAXLENGTH_ERROR_STRING];
  
  if ((error->errorcode < ASDMLIB_ERROR_NO_ERROR) ||
      (error->errorcode > ASDMLIB_GENERIC_ERROR)) {
    return "Invalid error code specified";
  }

  snprintf(err_string, MAXLENGTH_ERROR_STRING, "%s at %s:%d",
	   error_strings[error->errorcode], error->error_sourcefile,
	   error->error_linenumber);
    
  return err_string;
}
