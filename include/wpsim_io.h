#ifndef WPSIM_IO_H
#define WPSIM_IO_H

#include <stdint.h>

#ifdef __cplusplus
extern "C" {
#endif

/* Status / error codes */
#define WPSIM_OK              0
#define WPSIM_EOF             1
#define WPSIM_ERR_IO         -1
#define WPSIM_ERR_FORMAT     -2
#define WPSIM_ERR_INVALID_ARG -3
#define WPSIM_ERR_STATE      -4
#define WPSIM_ERR_NOT_FOUND  -5

/* Projection codes */
#define WPSIM_IPROJ_LATLON              0
#define WPSIM_IPROJ_MERCATOR            1
#define WPSIM_IPROJ_LAMBERT_CONFORMAL   3
#define WPSIM_IPROJ_GAUSSIAN            4
#define WPSIM_IPROJ_POLAR_STEREOGRAPHIC 5

typedef struct wpsim_proj_c {
  int32_t iproj;
  float   nlats;
  float   startlat;
  float   startlon;
  float   deltalat;
  float   deltalon;
  float   dx;
  float   dy;
  float   xlonc;
  float   truelat1;
  float   truelat2;
  float   earth_radius;
  int32_t is_wind_grid_rel;
  char    startloc[9];
} wpsim_proj_c;

typedef struct wpsim_record_meta_c {
  int32_t      version;
  int32_t      nx;
  int32_t      ny;
  float        xlvl;
  float        xfcst;
  char         field[10];
  char         hdate[25];
  char         units[26];
  char         map_source[33];
  char         desc[47];
  int32_t      has_slab;
  wpsim_proj_c proj;
} wpsim_record_meta_c;

typedef struct wpsim_index_entry_c {
  int32_t file_idx;
  int64_t byte_offset;
  int32_t nx;
  int32_t ny;
  int32_t iproj;
  float   xlvl;
  float   xfcst;
  char    hdate[25];
  char    field[10];
  char    units[26];
  char    map_source[33];
  char    desc[47];
} wpsim_index_entry_c;

typedef void wpsim_file_t;
typedef void wpsim_record_t;
typedef void wpsim_dataset_t;

/* Record API */
wpsim_record_t* wpsim_record_create(void);
void    wpsim_record_destroy(wpsim_record_t* rec);
int32_t wpsim_record_get_meta(wpsim_record_t* rec, wpsim_record_meta_c* meta,
                              char* errmsg, int32_t errmsg_len);
int32_t wpsim_record_get_slab_copy(wpsim_record_t* rec, float* buf, int64_t n_elems,
                                   char* errmsg, int32_t errmsg_len);
const float* wpsim_record_slab_ptr(wpsim_record_t* rec);

/* Single-file API */
wpsim_file_t* wpsim_file_create(void);
void    wpsim_file_destroy(wpsim_file_t* f);
int32_t wpsim_file_open(wpsim_file_t* f, const char* file, const char* mode,
                        char* errmsg, int32_t errmsg_len);
int32_t wpsim_file_close(wpsim_file_t* f, char* errmsg, int32_t errmsg_len);
int32_t wpsim_file_rewind(wpsim_file_t* f, char* errmsg, int32_t errmsg_len);
int32_t wpsim_file_tell(wpsim_file_t* f, int64_t* pos, char* errmsg, int32_t errmsg_len);
int32_t wpsim_file_read_next(wpsim_file_t* f, wpsim_record_t* rec, int32_t* eof,
                             int32_t read_slab, char* errmsg, int32_t errmsg_len);
int32_t wpsim_file_read_at(wpsim_file_t* f, int64_t pos, wpsim_record_t* rec,
                           int32_t read_slab, char* errmsg, int32_t errmsg_len);
int32_t wpsim_file_read_all(wpsim_file_t* f, int32_t read_slab,
                            char* errmsg, int32_t errmsg_len);
int32_t wpsim_file_num_records(wpsim_file_t* f);
int32_t wpsim_file_get_record(wpsim_file_t* f, int32_t idx_1based, wpsim_record_t* rec,
                              char* errmsg, int32_t errmsg_len);
int32_t wpsim_file_write_2d(wpsim_file_t* f, const wpsim_proj_c* proj,
                            const char* field, const char* hdate,
                            int32_t nx, int32_t ny, const float* slab,
                            int32_t has_xlvl, float xlvl,
                            const char* units, const char* map_source, const char* desc,
                            int32_t has_xfcst, float xfcst,
                            char* errmsg, int32_t errmsg_len);
int32_t wpsim_file_write_3d(wpsim_file_t* f, const wpsim_proj_c* proj,
                            const char* field, const char* hdate,
                            int32_t nx, int32_t ny, int32_t nz, const float* slab,
                            int32_t has_levels, const float* levels,
                            const char* units, const char* map_source, const char* desc,
                            int32_t has_xfcst, float xfcst,
                            char* errmsg, int32_t errmsg_len);
int32_t wpsim_file_write_soil(wpsim_file_t* f, const wpsim_proj_c* proj,
                              const char* field, const char* hdate,
                              int32_t nx, int32_t ny, int32_t nz, const float* slab,
                              const char* layers_flat, int32_t layer_stride,
                              const char* units, const char* map_source, const char* desc,
                              int32_t has_xfcst, float xfcst,
                              char* errmsg, int32_t errmsg_len);

/* Multi-file dataset API */
wpsim_dataset_t* wpsim_dataset_create(void);
void    wpsim_dataset_destroy(wpsim_dataset_t* ds);
int32_t wpsim_dataset_open_files(wpsim_dataset_t* ds, const char* files_flat,
                                 int32_t nfiles, int32_t path_stride, const char* mode,
                                 char* errmsg, int32_t errmsg_len);
int32_t wpsim_dataset_open_write(wpsim_dataset_t* ds, const char* dir,
                                 const char* prefix, int32_t date_len, const char* mode,
                                 char* errmsg, int32_t errmsg_len);
int32_t wpsim_dataset_close(wpsim_dataset_t* ds, char* errmsg, int32_t errmsg_len);
int32_t wpsim_dataset_index(wpsim_dataset_t* ds, char* errmsg, int32_t errmsg_len);
int32_t wpsim_dataset_num_records(wpsim_dataset_t* ds);
int32_t wpsim_dataset_get_index_entry(wpsim_dataset_t* ds, int32_t idx_1based,
                                      wpsim_index_entry_c* entry,
                                      char* errmsg, int32_t errmsg_len);
int32_t wpsim_dataset_get_record(wpsim_dataset_t* ds, int32_t idx_1based,
                                 wpsim_record_t* rec, int32_t read_slab,
                                 char* errmsg, int32_t errmsg_len);
int32_t wpsim_dataset_read_next(wpsim_dataset_t* ds, wpsim_record_t* rec,
                                int32_t* eof, int32_t read_slab,
                                char* errmsg, int32_t errmsg_len);
int32_t wpsim_dataset_rewind(wpsim_dataset_t* ds, char* errmsg, int32_t errmsg_len);
int32_t wpsim_dataset_write_2d(wpsim_dataset_t* ds, const wpsim_proj_c* proj,
                               const char* field, const char* hdate,
                               int32_t nx, int32_t ny, const float* slab,
                               int32_t has_xlvl, float xlvl,
                               const char* units, const char* map_source, const char* desc,
                               int32_t has_xfcst, float xfcst,
                               char* errmsg, int32_t errmsg_len);
int32_t wpsim_dataset_write_3d(wpsim_dataset_t* ds, const wpsim_proj_c* proj,
                               const char* field, const char* hdate,
                               int32_t nx, int32_t ny, int32_t nz, const float* slab,
                               int32_t has_levels, const float* levels,
                               const char* units, const char* map_source, const char* desc,
                               int32_t has_xfcst, float xfcst,
                               char* errmsg, int32_t errmsg_len);
int32_t wpsim_dataset_write_soil(wpsim_dataset_t* ds, const wpsim_proj_c* proj,
                                 const char* field, const char* hdate,
                                 int32_t nx, int32_t ny, int32_t nz, const float* slab,
                                 const char* layers_flat, int32_t layer_stride,
                                 const char* units, const char* map_source, const char* desc,
                                 int32_t has_xfcst, float xfcst,
                                 char* errmsg, int32_t errmsg_len);
int32_t wpsim_dataset_num_written_files(wpsim_dataset_t* ds);
int32_t wpsim_dataset_get_written_file(wpsim_dataset_t* ds, int32_t idx_1based,
                                       char* buf, int32_t buf_len,
                                       char* errmsg, int32_t errmsg_len);

/* Temporal interpolation API */
int32_t wpsim_interpolate_single(const char* file1, const char* file2,
                                 const char* target_date, const char* out_file,
                                 int32_t strict, float tol,
                                 char* errmsg, int32_t errmsg_len);
int32_t wpsim_interpolate_multi(const char* file1, const char* file2,
                                const char* dates_flat, int32_t ndates, int32_t date_stride,
                                const char* out_dir, const char* prefix, int32_t date_len,
                                int32_t strict, float tol,
                                char* errmsg, int32_t errmsg_len);

#ifdef __cplusplus
}
#endif

#endif /* WPSIM_IO_H */
