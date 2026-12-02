# usr/bin/env-python3
# -*- coding: utf-8 -*-

'''this script calculates the fertilizer requirements for any 6 years only catering for plant/harvest dates

also, the path to the landuse.lum file is fixed because of some issues with some model files....
'''

# the fertilizer from beusen is in mtonnes so i multiply by 1000 to put it in kgs.
import pandas as pd
import xarray as xr
import rioxarray as rio
import numpy as np
import sys
import os
import shutil
import itertools
import glob


# ============================================================================
# SETTINGS
# ============================================================================
import config   # shared project paths (config.py in the same folder)

# path and model selection come from config.py
MODELS_ROOT = config.MODELS_ROOT.as_posix()

# Which model folders to run: set ONLY_MODELS in config.py
# (empty list there = all models). To override for this script only,
# replace the line below with e.g. ONLY_MODELS = ['CAPRI'].
ONLY_MODELS = config.ONLY_MODELS
# ============================================================================

data_models = sorted(
    d for d in os.listdir(MODELS_ROOT)
    if os.path.isdir(os.path.join(MODELS_ROOT, d))
    and (not ONLY_MODELS or any(k.upper() in d.upper() for k in ONLY_MODELS)))

# inputs every model needs (relative to the model folder)
REQUIRED_INPUTS = [
    'scenario_files/hru-data.hru',
    'scenario_files/hru.con',
    'scenario_files/landuse.lum',
    'scenario_files/plant_harvest_dates',
    'Nfertilizer_input',
    'Pfertilizer_input',
]


class SkipModel(Exception):
    """Raised when a model cannot be processed; the model is skipped."""


time_period = 'future'
# landuse_year = args[2]
landuse_year = 2015
numb_years = 6
non_irrigated_lum = 'agrl_lum'
irrigated_lum = 'agrr_lum'


# for scenario in scenarios:

def process_model(datazone):
    print('\n\t working on model - {}'.format(datazone))

    required = REQUIRED_INPUTS + [
        'scenario_files/plant_harvest_dates/reclassified_landuse/'
        'reclassified_landuse_{}.tif'.format(landuse_year)]
    missing = [p for p in required
               if not os.path.exists(os.path.join(MODELS_ROOT, datazone, p))]
    if missing:
        raise SkipModel('missing input(s): ' + ', '.join(missing))

    wkdir = MODELS_ROOT + '/{}/'.format(
        datazone)
    try:
        os.chdir(wkdir)
    except OSError:
        raise SkipModel("the specified model at {0} is invalid".format(wkdir))

    os.makedirs("management_tables", exist_ok=True)

    os.chdir("management_tables")
    # hru landuses spcifically agrl
    file_1 = MODELS_ROOT + '/{}/scenario_files/hru-data.hru'.format(
        datazone)
    df_1 = pd.read_csv(file_1, delimiter=r'\s+', skiprows=1)
    df_1 = df_1.drop(['topo', 'hydro', 'soil', 'soil_plant_init',
                      'surf_stor', 'name', 'id', 'snow', 'field'], axis=1)
    # hru coordinates
    file_2 = MODELS_ROOT + '/{}/scenario_files/hru.con'.format(
        datazone)
    df_2 = pd.read_csv(file_2, delimiter=r'\s+', skiprows=1)
    df_2 = df_2.drop(['id', 'name', 'gis_id', 'area', 'elev',
                      'wst', 'cst', 'ovfl', 'rule', 'out_tot'], axis=1)

    df = pd.concat([df_1, df_2], axis=1)
    # functions

    def get_coordinates(lum_use):
        '''
        this function returns hrus and the corresponding coordinates
        '''
        df_lum = df[df['lu_mgt'] == lum_use]
        df_lum = df_lum.reset_index(drop=True)
        lats = df_lum['lat'].tolist()
        lons = df_lum['lon'].tolist()
        col_hrus = df_lum['hru'].tolist()
        lats_lons = list(zip(lats, lons))
        coordinates = dict(zip(col_hrus, lats_lons))
        return coordinates, col_hrus

    hru_coords, col_hru = get_coordinates(non_irrigated_lum)
    hru_coords_irr, col_hru_irr = get_coordinates(irrigated_lum)

    crop_path = MODELS_ROOT + '/{}/scenario_files/plant_harvest_dates/reclassified_landuse/reclassified_landuse_{}.tif'.format(
        datazone, landuse_year)

    def crop_extraction(crop_coord):
        '''
        this extracts the specific crops from the defined landuse_year map
        '''
        print('\t >extracting crops from landuse map')
        crop_dic = {}
        if not crop_coord:
            return crop_dic
        crop_array = rio.open_rasterio(crop_path)
        for i in crop_coord:
            crop_values = crop_array.sel(
                x=crop_coord[i][1], y=crop_coord[i][0], method="nearest")
            merged_crops = list(itertools.chain(*[crop_values.values]))
            merged_crops_clean = list(map(lambda x: 6.0 if str(
                x) == 'nan' or x < 0 or x > 3000 else x, merged_crops))
            crop_dic[i] = merged_crops_clean
        crop_array.close()
        return crop_dic

    crops = crop_extraction(hru_coords)
    crops_irr = crop_extraction(hru_coords_irr)

    plant_date_dir = MODELS_ROOT + '/{}/scenario_files/plant_harvest_dates/plant_rainfed'.format(
        datazone)
    plant_date_dir_irr = MODELS_ROOT + '/{}/scenario_files/plant_harvest_dates/plant_irrigated'.format(
        datazone)
    harvest_date_dir = MODELS_ROOT + '/{}/scenario_files/plant_harvest_dates/harvest_rainfed'.format(
        datazone)
    harvest_date_dir_irr = MODELS_ROOT + '/{}/scenario_files/plant_harvest_dates/harvest_irrigated'.format(
        datazone)

    def check_tiffs(path_tiffs, number_tiffs):
        if len(glob.glob1(path_tiffs, "*.tif")) != number_tiffs:
            raise SkipModel(
                "found {0} tiffs in {1}, expected {2} - check plant & harvest folders".format(
                    len(glob.glob1(path_tiffs, "*.tif")), path_tiffs, number_tiffs))
        else:
            return path_tiffs

    plant_rainfed_tiffs = check_tiffs(plant_date_dir, 5)
    plant_irrigated_tiffs = check_tiffs(plant_date_dir_irr, 5)
    harvest_rainfed_tiffs = check_tiffs(harvest_date_dir, 5)
    harvest_irrigated_tiffs = check_tiffs(harvest_date_dir_irr, 5)

    def extract_plant_harv(crop_coord, date_dir, operation, hru_type):
        os.chdir(date_dir)
        date_files = {}
        print('\t >extracting {0} dates for {1} HRUs from rasters'.format(
            operation, hru_type))
        if not crop_coord:
            return date_files
        tif_names = sorted(k for k in os.listdir(date_dir) if k.endswith('.tif'))
        open_arrays = [rio.open_rasterio(k) for k in tif_names]
        for i in crop_coord:
            date_list = []
            for date_array in open_arrays:
                date_values = date_array.sel(
                    x=crop_coord[i][1], y=crop_coord[i][0], method="nearest")
                date_list.append(date_values.values)
            merged_dates = list(itertools.chain(*date_list))
            merged_dates_clean = list(
                map(lambda x: 0.0 if str(x) == 'nan' or x < 0 or x > 3000 else x, merged_dates))
            date_files[i] = merged_dates_clean
        for da in open_arrays:
            da.close()
        return date_files

    plant_date_files = extract_plant_harv(
        hru_coords, plant_date_dir, 'plant', 'rainfed')
    plant_date_files_irr = extract_plant_harv(
        hru_coords_irr, plant_date_dir_irr, 'plant', 'irrigated')
    harvest_date_files = extract_plant_harv(
        hru_coords, harvest_date_dir, 'harvest', 'rainfed')
    harvest_date_files_irr = extract_plant_harv(
        hru_coords_irr, harvest_date_dir_irr, 'harvest', 'irrigated')

    n_file_dir = MODELS_ROOT + '/{}/Nfertilizer_input'.format(
        datazone)
    p_file_dir = MODELS_ROOT + '/{}/Pfertilizer_input'.format(
        datazone)

    def check_fert(path_fert, number_tiffs):
        if len(glob.glob1(path_fert, "*.tif")) != number_tiffs:
            raise SkipModel(
                "found {0} tiffs in {1}, expected {2} - check fertilizer folders".format(
                    len(glob.glob1(path_fert, "*.tif")), path_fert, number_tiffs))
        else:
            return path_fert

    nitrogen_files = check_fert(n_file_dir, 6)
    phosphorus_files = check_fert(p_file_dir, 6)

    def extract_fertilizer(crop_coord, fert_dir, file_name, type_fert):
        os.chdir(fert_dir)
        fery_files = {}
        print('\t >extracting {} fertilizer from rasters'.format(type_fert))
        if not crop_coord:
            return fery_files
        tif_names = sorted(k for k in os.listdir(fert_dir) if file_name in k and k.endswith('.tif'))
        open_arrays = [rio.open_rasterio(k) for k in tif_names]
        for i in crop_coord:
            n_list = []
            for n_fert_array in open_arrays:
                n_values = n_fert_array.sel(
                    x=crop_coord[i][1], y=crop_coord[i][0], method="nearest")
                n_list.append(n_values.values)
            merged = list(itertools.chain(*n_list))
            merged_clean = list(map(lambda x: 0.0 if str(
                x) == 'nan' or x < 0 or x > 3000 else x, merged))
            fery_files[i] = merged_clean
        for da in open_arrays:
            da.close()
        return fery_files

    nfery_files = extract_fertilizer(hru_coords, n_file_dir, 'N_fert', 'N')
    nfery_files_irr = extract_fertilizer(
        hru_coords_irr, n_file_dir, 'N_fert', 'N')
    pfery_files = extract_fertilizer(hru_coords, p_file_dir, 'P_fert', 'P')
    pfery_files_irr = extract_fertilizer(
        hru_coords_irr, p_file_dir, 'P_fert', 'P')

    # combining the dictionaries-rainfed
    plant_harv_dict = {key: (crops[key], plant_date_files[key],
                             harvest_date_files[key]) for key in plant_date_files}
    nfery_pfery_dict = {
        key: (nfery_files[key], pfery_files[key]) for key in nfery_files}
    # combining the dictionaries-irrigated
    plant_harv_dict_irr = {key: (crops_irr[key], plant_date_files_irr[key],
                                 harvest_date_files_irr[key]) for key in plant_date_files_irr}
    nfery_pfery_dict_irr = {
        key: (nfery_files_irr[key], pfery_files_irr[key]) for key in nfery_files_irr}

    # functions for indexing
    os.chdir(MODELS_ROOT + '/{}/management_tables'.format(datazone))

    def l_padding(var, padding):
        l_padded = var.ljust(padding)
        return l_padded

    def r_padding(var, padding):
        r_padded = var.rjust(padding)
        return r_padded

    print('\t >writing to tables')
    # new management file
    mgt_file = 'management.sch'
    mf = open(mgt_file, 'w+')
    mf1 = 'management.sch: -{}- version albert 2026'.format(
        datazone) + '\n'
    mf.write(mf1)
    mf2 = l_padding('name', 27) + l_padding('numb_ops', 12) + l_padding('numb_auto', 21) + l_padding('op_typ', 12) + l_padding('mon', 12) + l_padding('day', 12) + l_padding('hu_sch', 12) + l_padding('op_data1',
                                                                                                                                                                                                       12) + l_padding('op_data2', 12) + l_padding('op_data3', 10) + '\n'
    mf.write(mf2)
    # with fertilizer and planting in the same dtl,

    # landuse.lum file - for adding the new landuse mgt operation
    # get a copy of the file in the wrkdir
    # original_lum_file = '/vscmnt/brussel_pixiu_data/_data_brussel/vo/000/bvo00033/data_repo/CoSWATPlus/v0.3.4/{}/Scenarios/Default/TxtInOut/landuse.lum'.format(datazone)
    original_lum_file = MODELS_ROOT + '/{}/scenario_files/landuse.lum'.format(
        datazone)
    copy_lum_file = MODELS_ROOT + '/{}/management_tables/landuse_copy.lum'.format(
        datazone)
    shutil.copy2(original_lum_file, copy_lum_file)

    lum_file = MODELS_ROOT + '/{}/management_tables/landuse_copy.lum'.format(
        datazone)
    with open(lum_file, 'r') as f:
        for i in range(2):
            f.readline()
        agrl_line_1 = f.readline().split()
        agrl_line_2 = f.readline().split()
        agrl_line_3 = f.readline().split()
        agrl_line_4 = f.readline().split()
        agrl_line_5 = f.readline().split()
        agrl_line_6 = f.readline().split()
        agrl_line_6a = f.readline().split()
        agrl_line_6b = f.readline().split()
        agrl_line_6c = f.readline().split()
        agrl_line_6d = f.readline().split()
        agrl_line_6e = f.readline().split()
        agrl_line_6f = f.readline().split()
        agrl_line_6g = f.readline().split()
        agrl_line_6h = f.readline().split()
        agrl_line_6i = f.readline().split()
        agrl_line_6j = f.readline().split()

    # decision table for fertilizer
    conditions = numb_years + 8
    alternatives = numb_years + 2
    actions = numb_years*2 + 3
    conditions_irr = numb_years + 9
    alternatives_irr = numb_years + 4
    actions_irr = numb_years*2 + 4
    lum_dtl = 'lum.dtl'
    g = open(lum_dtl, 'w+')
    # heading
    heading = 'lum.dtl: -{}- albert version 2026'.format(datazone) + '\n'
    g.write(heading)
    # number of tables
    count_tables = len(nfery_files) + len(nfery_files_irr)
    numb_tables = str(count_tables) + '\n' + '\n'
    g.write(numb_tables)

    community_plant = {}
    list_mgt = []
    list_mgt_irr = []
    for h, n in zip(nfery_pfery_dict, plant_harv_dict):
        line1 = l_padding('name', 25) + l_padding('conds', 11) + \
            l_padding('alts', 10) + l_padding('acts', 10) + '\n'
        line2 = l_padding('fert_hru{0}'.format(h), 29) + l_padding(str(conditions), 10) + \
            l_padding(str(alternatives), 10) + \
            l_padding(str(actions), 10) + '\n'
        line3 = l_padding('var', 27) + l_padding('obj', 6) + l_padding('obj_num', 18) + \
            l_padding('lim_var', 19) + l_padding('lim_op',
                                                 11) + l_padding('lim_const', 15)
        for j in range(1, 3 + numb_years):
            line3 = line3 + l_padding('alt' + str(j), 10)
        line3 = line3 + '\n'
        if plant_harv_dict[h][0][0] == 1.0:  # wheat
            line4 = l_padding('jday', 27) + l_padding('hru', 12) + l_padding('0', 15) + l_padding('null', 21) + l_padding('-', 8) + l_padding('{}'.format(plant_harv_dict[h][1][0])+'0000', 16) + l_padding(
                '=', 10) + l_padding('=', 10) + l_padding('=', 10) + l_padding('=', 10) + l_padding('=', 10) + l_padding('=', 10) + l_padding('-', 10) + l_padding('-', 10) + '\n'
            line5 = l_padding('jday', 27) + l_padding('hru', 12) + l_padding('0', 15) + l_padding('null', 21) + l_padding('-', 8) + l_padding('{}'.format(plant_harv_dict[h][2][0])+'0000', 16) + l_padding(
                '-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('=', 10) + l_padding('-', 10) + '\n'
            line14 = l_padding('plant', 27) + l_padding('hru', 12) + l_padding('0', 9) + l_padding('plant_swht', 22) + l_padding('swht', 12) + l_padding('0.00000', 12) + l_padding('1.00000', 11) + l_padding(
                'null', 14) + l_padding('y', 4) + l_padding('y', 4) + l_padding('y', 4) + l_padding('y', 4) + l_padding('y', 4) + l_padding('y', 4) + l_padding('n', 4) + l_padding('n', 4) + '\n'
            line15 = l_padding('harvest_kill', 27) + l_padding('hru', 12) + l_padding('0', 9) + l_padding('grain_harv', 22) + l_padding('swht', 12) + l_padding('0.00000', 12) + l_padding('1.00000', 11) + \
                l_padding('grain', 14) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding(
                'n', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('y', 4) + l_padding('n', 4) + '\n'
            community_plant['agrl_lum_{}'.format(h)] = 'swht_comm'

        elif plant_harv_dict[h][0][0] == 2.0:  # maize
            line4 = l_padding('jday', 27) + l_padding('hru', 12) + l_padding('0', 15) + l_padding('null', 21) + l_padding('-', 8) + l_padding('{}'.format(plant_harv_dict[h][1][1])+'0000', 16) + l_padding(
                '=', 10) + l_padding('=', 10) + l_padding('=', 10) + l_padding('=', 10) + l_padding('=', 10) + l_padding('=', 10) + l_padding('-', 10) + l_padding('-', 10) + '\n'
            line5 = l_padding('jday', 27) + l_padding('hru', 12) + l_padding('0', 15) + l_padding('null', 21) + l_padding('-', 8) + l_padding('{}'.format(plant_harv_dict[h][2][1])+'0000', 16) + l_padding(
                '-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('=', 10) + l_padding('-', 10) + '\n'
            line14 = l_padding('plant', 27) + l_padding('hru', 12) + l_padding('0', 9) + l_padding('plant_corn', 22) + l_padding('corn', 12) + l_padding('0.00000', 12) + l_padding('1.00000', 11) + l_padding(
                'null', 14) + l_padding('y', 4) + l_padding('y', 4) + l_padding('y', 4) + l_padding('y', 4) + l_padding('y', 4) + l_padding('y', 4) + l_padding('n', 4) + l_padding('n', 4) + '\n'
            line15 = l_padding('harvest_kill', 27) + l_padding('hru', 12) + l_padding('0', 9) + l_padding('grain_harv', 22) + l_padding('corn', 12) + l_padding('0.00000', 12) + l_padding('1.00000', 11) + \
                l_padding('grain', 14) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding(
                'n', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('y', 4) + l_padding('n', 4) + '\n'
            community_plant['agrl_lum_{}'.format(h)] = 'corn_comm'
        elif plant_harv_dict[h][0][0] == 3.0:  # soyabean
            line4 = l_padding('jday', 27) + l_padding('hru', 12) + l_padding('0', 15) + l_padding('null', 21) + l_padding('-', 8) + l_padding('{}'.format(plant_harv_dict[h][1][2])+'0000', 16) + l_padding(
                '=', 10) + l_padding('=', 10) + l_padding('=', 10) + l_padding('=', 10) + l_padding('=', 10) + l_padding('=', 10) + l_padding('-', 10) + l_padding('-', 10) + '\n'
            line5 = l_padding('jday', 27) + l_padding('hru', 12) + l_padding('0', 15) + l_padding('null', 21) + l_padding('-', 8) + l_padding('{}'.format(plant_harv_dict[h][2][2])+'0000', 16) + l_padding(
                '-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('=', 10) + l_padding('-', 10) + '\n'
            line14 = l_padding('plant', 27) + l_padding('hru', 12) + l_padding('0', 9) + l_padding('plant_soyb', 22) + l_padding('soyb', 12) + l_padding('0.00000', 12) + l_padding('1.00000', 11) + l_padding(
                'null', 14) + l_padding('y', 4) + l_padding('y', 4) + l_padding('y', 4) + l_padding('y', 4) + l_padding('y', 4) + l_padding('y', 4) + l_padding('n', 4) + l_padding('n', 4) + '\n'
            line15 = l_padding('harvest_kill', 27) + l_padding('hru', 12) + l_padding('0', 9) + l_padding('grain_harv', 22) + l_padding('soyb', 12) + l_padding('0.00000', 12) + l_padding('1.00000', 11) + \
                l_padding('grain', 14) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding(
                'n', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('y', 4) + l_padding('n', 4) + '\n'
            community_plant['agrl_lum_{}'.format(h)] = 'soyb_comm'

        # using rice in this version}
        elif plant_harv_dict[h][0][0] == 4.0:
            line4 = l_padding('jday', 27) + l_padding('hru', 12) + l_padding('0', 15) + l_padding('null', 21) + l_padding('-', 8) + l_padding('{}'.format(plant_harv_dict[h][1][3])+'0000', 16) + l_padding(
                '=', 10) + l_padding('=', 10) + l_padding('=', 10) + l_padding('=', 10) + l_padding('=', 10) + l_padding('=', 10) + l_padding('-', 10) + l_padding('-', 10) + '\n'
            line5 = l_padding('jday', 27) + l_padding('hru', 12) + l_padding('0', 15) + l_padding('null', 21) + l_padding('-', 8) + l_padding('{}'.format(plant_harv_dict[h][2][3])+'0000', 16) + l_padding(
                '-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('=', 10) + l_padding('-', 10) + '\n'
            line14 = l_padding('plant', 27) + l_padding('hru', 12) + l_padding('0', 9) + l_padding('plant_rice', 22) + l_padding('rice', 12) + l_padding('0.00000', 12) + l_padding('1.00000', 11) + l_padding(
                'null', 14) + l_padding('y', 4) + l_padding('y', 4) + l_padding('y', 4) + l_padding('y', 4) + l_padding('y', 4) + l_padding('y', 4) + l_padding('n', 4) + l_padding('n', 4) + '\n'
            line15 = l_padding('harvest_kill', 27) + l_padding('hru', 12) + l_padding('0', 9) + l_padding('grain_rice', 22) + l_padding('rice', 12) + l_padding('0.00000', 12) + l_padding('1.00000', 11) + \
                l_padding('grain', 14) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding(
                'n', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('y', 4) + l_padding('n', 4) + '\n'
            community_plant['agrl_lum_{}'.format(h)] = 'rice_comm'

        elif plant_harv_dict[h][0][0] == 5.0:  # sugarcane
            line4 = l_padding('jday', 27) + l_padding('hru', 12) + l_padding('0', 15) + l_padding('null', 21) + l_padding('-', 8) + l_padding('{}'.format(plant_harv_dict[h][1][4])+'0000', 16) + l_padding(
                '=', 10) + l_padding('=', 10) + l_padding('=', 10) + l_padding('=', 10) + l_padding('=', 10) + l_padding('=', 10) + l_padding('-', 10) + l_padding('-', 10) + '\n'
            line5 = l_padding('jday', 27) + l_padding('hru', 12) + l_padding('0', 15) + l_padding('null', 21) + l_padding('-', 8) + l_padding('{}'.format(plant_harv_dict[h][2][4])+'0000', 16) + l_padding(
                '-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('=', 10) + l_padding('-', 10) + '\n'
            line14 = l_padding('plant', 27) + l_padding('hru', 12) + l_padding('0', 9) + l_padding('plant_sugc', 22) + l_padding('sugc', 12) + l_padding('0.00000', 12) + l_padding('1.00000', 11) + l_padding(
                'null', 14) + l_padding('y', 4) + l_padding('y', 4) + l_padding('y', 4) + l_padding('y', 4) + l_padding('y', 4) + l_padding('y', 4) + l_padding('n', 4) + l_padding('n', 4) + '\n'
            line15 = l_padding('harvest_kill', 27) + l_padding('hru', 12) + l_padding('0', 9) + l_padding('grain_harv', 22) + l_padding('sugc', 12) + l_padding('0.00000', 12) + l_padding('1.00000', 11) + \
                l_padding('grain', 14) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding(
                'n', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('y', 4) + l_padding('n', 4) + '\n'
            community_plant['agrl_lum_{}'.format(h)] = 'sugc_comm'

        # incase there is a pixel mismatch-and bare soil is gotten, use maize but put the plant/harvest date as (plant 100, harvest 349 - common days of corn)
        elif plant_harv_dict[h][0][0] == 6.0:
            line4 = l_padding('jday', 27) + l_padding('hru', 12) + l_padding('0', 15) + l_padding('null', 21) + l_padding('-', 8) + l_padding('0.0000', 16) + l_padding(
                '=', 10) + l_padding('=', 10) + l_padding('=', 10) + l_padding('=', 10) + l_padding('=', 10) + l_padding('=', 10) + l_padding('-', 10) + l_padding('-', 10) + '\n'
            line5 = l_padding('jday', 27) + l_padding('hru', 12) + l_padding('0', 15) + l_padding('null', 21) + l_padding('-', 8) + l_padding('0.0000', 16) + l_padding(
                '-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('=', 10) + l_padding('-', 10) + '\n'
            line14 = l_padding('plant', 27) + l_padding('hru', 12) + l_padding('0', 9) + l_padding('plant_corn', 22) + l_padding('corn', 12) + l_padding('0.00000', 12) + l_padding('1.00000', 11) + l_padding(
                'null', 14) + l_padding('y', 4) + l_padding('y', 4) + l_padding('y', 4) + l_padding('y', 4) + l_padding('y', 4) + l_padding('y', 4) + l_padding('n', 4) + l_padding('n', 4) + '\n'
            line15 = l_padding('harvest_kill', 27) + l_padding('hru', 12) + l_padding('0', 9) + l_padding('grain_harv', 22) + l_padding('corn', 12) + l_padding('0.00000', 12) + l_padding('1.00000', 11) + \
                l_padding('grain', 14) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding(
                'n', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('y', 4) + l_padding('n', 4) + '\n'
            community_plant['agrl_lum_{}'.format(h)] = 'corn_comm'
        else:
            raise ValueError(f"Unsupported rainfed crop code {plant_harv_dict[h][0][0]!r} for HRU {h}")

        line6 = l_padding('year_rot', 27) + l_padding('hru', 12) + l_padding('0', 15) + l_padding('null', 21) + l_padding('-', 8) + l_padding('1.00000', 16) + l_padding(
            '>', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + '\n'
        line7 = l_padding('year_rot', 27) + l_padding('hru', 12) + l_padding('0', 15) + l_padding('null', 21) + l_padding('-', 8) + l_padding('9.00000', 16) + l_padding(
            '-', 10) + l_padding('>', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + '\n'
        line7a = l_padding('year_rot', 27) + l_padding('hru', 12) + l_padding('0', 15) + l_padding('null', 21) + l_padding('-', 8) + l_padding('10.00000', 16) + l_padding(
            '<', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + '\n'
        line8 = l_padding('year_rot', 27) + l_padding('hru', 12) + l_padding('0', 15) + l_padding('null', 21) + l_padding('-', 8) + l_padding('19.00000', 16) + l_padding(
            '-', 10) + l_padding('-', 10) + l_padding('>', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + '\n'
        line8a = l_padding('year_rot', 27) + l_padding('hru', 12) + l_padding('0', 15) + l_padding('null', 21) + l_padding('-', 8) + l_padding('20.00000', 16) + l_padding(
            '-', 10) + l_padding('<', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + '\n'
        line9 = l_padding('year_rot', 27) + l_padding('hru', 12) + l_padding('0', 15) + l_padding('null', 21) + l_padding('-', 8) + l_padding('30.00000', 16) + l_padding(
            '-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('>', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + '\n'
        line9a = l_padding('year_rot', 27) + l_padding('hru', 12) + l_padding('0', 15) + l_padding('null', 21) + l_padding('-', 8) + l_padding('31.00000', 16) + l_padding(
            '-', 10) + l_padding('-', 10) + l_padding('<', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + '\n'
        line10 = l_padding('year_rot', 27) + l_padding('hru', 12) + l_padding('0', 15) + l_padding('null', 21) + l_padding('-', 8) + l_padding('34.00000', 16) + l_padding(
            '-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('>', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + '\n'
        line10a = l_padding('year_rot', 27) + l_padding('hru', 12) + l_padding('0', 15) + l_padding('null', 21) + l_padding('-', 8) + l_padding('35.00000', 16) + l_padding(
            '-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('<', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + '\n'
        line11 = l_padding('year_rot', 27) + l_padding('hru', 12) + l_padding('0', 15) + l_padding('null', 21) + l_padding('-', 8) + l_padding('39.00000', 16) + l_padding(
            '-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('>', 10) + l_padding('-', 10) + l_padding('-', 10) + '\n'
        line11a = l_padding('year_rot', 27) + l_padding('hru', 12) + l_padding('0', 15) + l_padding('null', 21) + l_padding('-', 8) + l_padding('40.00000', 16) + l_padding(
            '-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('<', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + '\n'
        line12 = l_padding('year_rot', 27) + l_padding('hru', 12) + l_padding('0', 15) + l_padding('null', 21) + l_padding('-', 8) + l_padding('45.00000', 16) + l_padding(
            '-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('>', 10) + '\n'
        line13 = l_padding('act_typ', 27) + l_padding('obj', 6) + l_padding('obj_num', 21) + l_padding('name', 16) + l_padding(
            'option', 15) + l_padding('const', 10) + l_padding('const2', 14) + l_padding('fp', 9) + l_padding('outcome', 9) + '\n'

        # nitrogen application
        line16 = l_padding('fertilize', 27) + l_padding('hru', 12) + l_padding('0', 9) + l_padding('ElementalN', 22) + l_padding('elem_n', 12) + l_padding(str(round(nfery_pfery_dict[h][0][0]*1, 0))+'0000', 12) + l_padding(
            '1.00000', 11) + l_padding('broadcast', 14) + l_padding('y', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + '\n'
        line17 = l_padding('fertilize', 27) + l_padding('hru', 12) + l_padding('0', 9) + l_padding('ElementalN', 22) + l_padding('elem_n', 12) + l_padding(str(round(nfery_pfery_dict[h][0][1]*1, 0))+'0000', 12) + l_padding(
            '1.00000', 11) + l_padding('broadcast', 14) + l_padding('n', 4) + l_padding('y', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + '\n'
        line18 = l_padding('fertilize', 27) + l_padding('hru', 12) + l_padding('0', 9) + l_padding('ElementalN', 22) + l_padding('elem_n', 12) + l_padding(str(round(nfery_pfery_dict[h][0][2]*1, 0))+'0000', 12) + l_padding(
            '1.00000', 11) + l_padding('broadcast', 14) + l_padding('n', 4) + l_padding('n', 4) + l_padding('y', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + '\n'
        line19 = l_padding('fertilize', 27) + l_padding('hru', 12) + l_padding('0', 9) + l_padding('ElementalN', 22) + l_padding('elem_n', 12) + l_padding(str(round(nfery_pfery_dict[h][0][3]*1, 0))+'0000', 12) + l_padding(
            '1.00000', 11) + l_padding('broadcast', 14) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('y', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + '\n'
        line20 = l_padding('fertilize', 27) + l_padding('hru', 12) + l_padding('0', 9) + l_padding('ElementalN', 22) + l_padding('elem_n', 12) + l_padding(str(round(nfery_pfery_dict[h][0][4]*1, 0))+'0000', 12) + l_padding(
            '1.00000', 11) + l_padding('broadcast', 14) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('y', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + '\n'
        line21 = l_padding('fertilize', 27) + l_padding('hru', 12) + l_padding('0', 9) + l_padding('ElementalN', 22) + l_padding('elem_n', 12) + l_padding(str(round(nfery_pfery_dict[h][0][5]*1, 0))+'0000', 12) + l_padding(
            '1.00000', 11) + l_padding('broadcast', 14) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('y', 4) + l_padding('n', 4) + l_padding('n', 4) + '\n'

    # phosphorus application
        line22 = l_padding('fertilize', 27) + l_padding('hru', 12) + l_padding('0', 9) + l_padding('ElementalP', 22) + l_padding('elem_p', 12) + l_padding(str(round(nfery_pfery_dict[h][1][0]*1, 0))+'0000', 12) + l_padding(
            '1.00000', 11) + l_padding('broadcast', 14) + l_padding('y', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + '\n'
        line23 = l_padding('fertilize', 27) + l_padding('hru', 12) + l_padding('0', 9) + l_padding('ElementalP', 22) + l_padding('elem_p', 12) + l_padding(str(round(nfery_pfery_dict[h][1][1]*1, 0))+'0000', 12) + l_padding(
            '1.00000', 11) + l_padding('broadcast', 14) + l_padding('n', 4) + l_padding('y', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + '\n'
        line24 = l_padding('fertilize', 27) + l_padding('hru', 12) + l_padding('0', 9) + l_padding('ElementalP', 22) + l_padding('elem_p', 12) + l_padding(str(round(nfery_pfery_dict[h][1][2]*1, 0))+'0000', 12) + l_padding(
            '1.00000', 11) + l_padding('broadcast', 14) + l_padding('n', 4) + l_padding('n', 4) + l_padding('y', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + '\n'
        line25 = l_padding('fertilize', 27) + l_padding('hru', 12) + l_padding('0', 9) + l_padding('ElementalP', 22) + l_padding('elem_p', 12) + l_padding(str(round(nfery_pfery_dict[h][1][3]*1, 0))+'0000', 12) + l_padding(
            '1.00000', 11) + l_padding('broadcast', 14) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('y', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + '\n'
        line26 = l_padding('fertilize', 27) + l_padding('hru', 12) + l_padding('0', 9) + l_padding('ElementalP', 22) + l_padding('elem_p', 12) + l_padding(str(round(nfery_pfery_dict[h][1][4]*1, 0))+'0000', 12) + l_padding(
            '1.00000', 11) + l_padding('broadcast', 14) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('y', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + '\n'
        line27 = l_padding('fertilize', 27) + l_padding('hru', 12) + l_padding('0', 9) + l_padding('ElementalP', 22) + l_padding('elem_p', 12) + l_padding(str(round(nfery_pfery_dict[h][1][5]*1, 0))+'0000', 12) + l_padding(
            '1.00000', 11) + l_padding('broadcast', 14) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('y', 4) + l_padding('n', 4) + l_padding('n', 4) + '\n'
        line28 = l_padding('rot_reset', 27) + l_padding('hru', 12) + l_padding('0', 12) + l_padding('reset_1', 21) + l_padding('null', 11) + l_padding('1.00000', 11) + l_padding('0.00000', 11) + \
            l_padding('null', 14) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding(
            'n', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('y', 4) + '\n'+'\n'
        g.write(line1), g.write(line2), g.write(line3), g.write(line4), g.write(line5), g.write(line6), g.write(line7), g.write(line7a), g.write(line8), g.write(line8a), g.write(line9), g.write(line9a), g.write(line10), g.write(line10a), g.write(line11), g.write(line11a), g.write(line12), g.write(line13), g.write(line14), g.write(
            line15), g.write(line16), g.write(line17), g.write(line18), g.write(line19), g.write(line20), g.write(line21), g.write(line22), g.write(line23), g.write(line24), g.write(line25), g.write(line26), g.write(line27), g.write(line28)

    # managament file
        mf3 = l_padding('agrl_{}'.format(h), 34) + l_padding('0',
                                                             13) + l_padding('1', 21) + '\n'
        mf4 = r_padding('fert_hru{0}'.format(h), 66) + '\n'
        mf.write(mf3)
        mf.write(mf4)
    # landuse file
        with open(lum_file, 'a') as l_file:
            if agrl_line_1[0] == 'agrl_lum':
                lum = l_padding(agrl_line_1[0]+'_{0}'.format(h), 34) + l_padding(agrl_line_1[1], 13) + l_padding(agrl_line_1[2], 19) + l_padding('agrl_{}'.format(h), 16) + l_padding(agrl_line_1[4], 17) + l_padding(agrl_line_1[5], 25) + l_padding(
                    agrl_line_1[6], 18) + l_padding(agrl_line_1[7], 10) + l_padding(agrl_line_1[8], 26) + l_padding(agrl_line_1[9], 18) + l_padding(agrl_line_1[10], 18) + l_padding(agrl_line_1[11], 18) + l_padding(agrl_line_1[12], 18) + l_padding(agrl_line_1[13], 18) + '\n'
                l_file.write(lum)
                list_mgt.append(agrl_line_1[0]+'_{0}'.format(h))
            elif agrl_line_2[0] == 'agrl_lum':
                lum = l_padding(agrl_line_2[0]+'_{0}'.format(h), 34) + l_padding(agrl_line_2[1], 13) + l_padding(agrl_line_2[2], 19) + l_padding('agrl_{}'.format(h), 16) + l_padding(agrl_line_2[4], 17) + l_padding(agrl_line_2[5], 25) + l_padding(
                    agrl_line_2[6], 18) + l_padding(agrl_line_2[7], 10) + l_padding(agrl_line_2[8], 26) + l_padding(agrl_line_2[9], 18) + l_padding(agrl_line_2[10], 18) + l_padding(agrl_line_2[11], 18) + l_padding(agrl_line_2[12], 18) + l_padding(agrl_line_2[13], 18) + '\n'
                l_file.write(lum)
                list_mgt.append(agrl_line_2[0]+'_{0}'.format(h))
            elif agrl_line_3[0] == 'agrl_lum':
                lum = l_padding(agrl_line_3[0]+'_{0}'.format(h), 34) + l_padding(agrl_line_3[1], 13) + l_padding(agrl_line_3[2], 19) + l_padding('agrl_{}'.format(h), 16) + l_padding(agrl_line_3[4], 17) + l_padding(agrl_line_3[5], 25) + l_padding(
                    agrl_line_3[6], 18) + l_padding(agrl_line_3[7], 10) + l_padding(agrl_line_3[8], 26) + l_padding(agrl_line_3[9], 18) + l_padding(agrl_line_3[10], 18) + l_padding(agrl_line_3[11], 18) + l_padding(agrl_line_3[12], 18) + l_padding(agrl_line_3[13], 18) + '\n'
                l_file.write(lum)
                list_mgt.append(agrl_line_3[0]+'_{0}'.format(h))
            elif agrl_line_4[0] == 'agrl_lum':
                lum = l_padding(agrl_line_4[0]+'_{0}'.format(h), 34) + l_padding(agrl_line_4[1], 13) + l_padding(agrl_line_4[2], 19) + l_padding('agrl_{}'.format(h), 16) + l_padding(agrl_line_4[4], 17) + l_padding(agrl_line_4[5], 25) + l_padding(
                    agrl_line_4[6], 18) + l_padding(agrl_line_4[7], 10) + l_padding(agrl_line_4[8], 26) + l_padding(agrl_line_4[9], 18) + l_padding(agrl_line_4[10], 18) + l_padding(agrl_line_4[11], 18) + l_padding(agrl_line_4[12], 18) + l_padding(agrl_line_4[13], 18) + '\n'
                l_file.write(lum)
                list_mgt.append(agrl_line_4[0]+'_{0}'.format(h))
            elif agrl_line_5[0] == 'agrl_lum':
                lum = l_padding(agrl_line_5[0]+'_{0}'.format(h), 34) + l_padding(agrl_line_5[1], 13) + l_padding(agrl_line_5[2], 19) + l_padding('agrl_{}'.format(h), 16) + l_padding(agrl_line_5[4], 17) + l_padding(agrl_line_5[5], 25) + l_padding(
                    agrl_line_5[6], 18) + l_padding(agrl_line_5[7], 10) + l_padding(agrl_line_5[8], 26) + l_padding(agrl_line_5[9], 18) + l_padding(agrl_line_5[10], 18) + l_padding(agrl_line_5[11], 18) + l_padding(agrl_line_5[12], 18) + l_padding(agrl_line_5[13], 18) + '\n'
                l_file.write(lum)
                list_mgt.append(agrl_line_5[0]+'_{0}'.format(h))
            elif agrl_line_6[0] == 'agrl_lum':
                lum = l_padding(agrl_line_6[0]+'_{0}'.format(h), 34) + l_padding(agrl_line_6[1], 13) + l_padding(agrl_line_6[2], 19) + l_padding('agrl_{}'.format(h), 16) + l_padding(agrl_line_6[4], 17) + l_padding(agrl_line_6[5], 25) + l_padding(
                    agrl_line_6[6], 18) + l_padding(agrl_line_6[7], 10) + l_padding(agrl_line_6[8], 26) + l_padding(agrl_line_6[9], 18) + l_padding(agrl_line_6[10], 18) + l_padding(agrl_line_6[11], 18) + l_padding(agrl_line_6[12], 18) + l_padding(agrl_line_6[13], 18) + '\n'
                l_file.write(lum)
                list_mgt.append(agrl_line_6[0]+'_{0}'.format(h))
            elif agrl_line_6a[0] == 'agrl_lum':
                lum = l_padding(agrl_line_6a[0]+'_{0}'.format(h), 34) + l_padding(agrl_line_6a[1], 13) + l_padding(agrl_line_6a[2], 19) + l_padding('agrl_{}'.format(h), 16) + l_padding(agrl_line_6a[4], 17) + l_padding(agrl_line_6a[5], 25) + l_padding(
                    agrl_line_6a[6], 18) + l_padding(agrl_line_6a[7], 10) + l_padding(agrl_line_6a[8], 26) + l_padding(agrl_line_6a[9], 18) + l_padding(agrl_line_6a[10], 18) + l_padding(agrl_line_6a[11], 18) + l_padding(agrl_line_6a[12], 18) + l_padding(agrl_line_6a[13], 18) + '\n'
                l_file.write(lum)
                list_mgt.append(agrl_line_6a[0]+'_{0}'.format(h))
            elif agrl_line_6b[0] == 'agrl_lum':
                lum = l_padding(agrl_line_6b[0]+'_{0}'.format(h), 34) + l_padding(agrl_line_6b[1], 13) + l_padding(agrl_line_6b[2], 19) + l_padding('agrl_{}'.format(h), 16) + l_padding(agrl_line_6b[4], 17) + l_padding(agrl_line_6b[5], 25) + l_padding(
                    agrl_line_6b[6], 18) + l_padding(agrl_line_6b[7], 10) + l_padding(agrl_line_6b[8], 26) + l_padding(agrl_line_6b[9], 18) + l_padding(agrl_line_6b[10], 18) + l_padding(agrl_line_6b[11], 18) + l_padding(agrl_line_6b[12], 18) + l_padding(agrl_line_6b[13], 18) + '\n'
                l_file.write(lum)
                list_mgt.append(agrl_line_6b[0]+'_{0}'.format(h))
            elif agrl_line_6c[0] == 'agrl_lum':
                lum = l_padding(agrl_line_6c[0]+'_{0}'.format(h), 34) + l_padding(agrl_line_6c[1], 13) + l_padding(agrl_line_6c[2], 19) + l_padding('agrl_{}'.format(h), 16) + l_padding(agrl_line_6c[4], 17) + l_padding(agrl_line_6c[5], 25) + l_padding(
                    agrl_line_6c[6], 18) + l_padding(agrl_line_6c[7], 10) + l_padding(agrl_line_6c[8], 26) + l_padding(agrl_line_6c[9], 18) + l_padding(agrl_line_6c[10], 18) + l_padding(agrl_line_6c[11], 18) + l_padding(agrl_line_6c[12], 18) + l_padding(agrl_line_6c[13], 18) + '\n'
                l_file.write(lum)
                list_mgt.append(agrl_line_6c[0]+'_{0}'.format(h))
            elif agrl_line_6d[0] == 'agrl_lum':
                lum = l_padding(agrl_line_6d[0]+'_{0}'.format(h), 34) + l_padding(agrl_line_6d[1], 13) + l_padding(agrl_line_6d[2], 19) + l_padding('agrl_{}'.format(h), 16) + l_padding(agrl_line_6d[4], 17) + l_padding(agrl_line_6d[5], 25) + l_padding(
                    agrl_line_6d[6], 18) + l_padding(agrl_line_6d[7], 10) + l_padding(agrl_line_6d[8], 26) + l_padding(agrl_line_6d[9], 18) + l_padding(agrl_line_6d[10], 18) + l_padding(agrl_line_6d[11], 18) + l_padding(agrl_line_6d[12], 18) + l_padding(agrl_line_6d[13], 18) + '\n'
                l_file.write(lum)
                list_mgt.append(agrl_line_6d[0]+'_{0}'.format(h))
            elif agrl_line_6e[0] == 'agrl_lum':
                lum = l_padding(agrl_line_6e[0]+'_{0}'.format(h), 34) + l_padding(agrl_line_6e[1], 13) + l_padding(agrl_line_6e[2], 19) + l_padding('agrl_{}'.format(h), 16) + l_padding(agrl_line_6e[4], 17) + l_padding(agrl_line_6e[5], 25) + l_padding(
                    agrl_line_6e[6], 18) + l_padding(agrl_line_6e[7], 10) + l_padding(agrl_line_6e[8], 26) + l_padding(agrl_line_6e[9], 18) + l_padding(agrl_line_6e[10], 18) + l_padding(agrl_line_6e[11], 18) + l_padding(agrl_line_6e[12], 18) + l_padding(agrl_line_6e[13], 18) + '\n'
                l_file.write(lum)
                list_mgt.append(agrl_line_6e[0]+'_{0}'.format(h))
            elif agrl_line_6f[0] == 'agrl_lum':
                lum = l_padding(agrl_line_6f[0]+'_{0}'.format(h), 34) + l_padding(agrl_line_6f[1], 13) + l_padding(agrl_line_6f[2], 19) + l_padding('agrl_{}'.format(h), 16) + l_padding(agrl_line_6f[4], 17) + l_padding(agrl_line_6f[5], 25) + l_padding(
                    agrl_line_6f[6], 18) + l_padding(agrl_line_6f[7], 10) + l_padding(agrl_line_6f[8], 26) + l_padding(agrl_line_6f[9], 18) + l_padding(agrl_line_6f[10], 18) + l_padding(agrl_line_6f[11], 18) + l_padding(agrl_line_6f[12], 18) + l_padding(agrl_line_6f[13], 18) + '\n'
                l_file.write(lum)
                list_mgt.append(agrl_line_6f[0]+'_{0}'.format(h))
            elif agrl_line_6g[0] == 'agrl_lum':
                lum = l_padding(agrl_line_6g[0]+'_{0}'.format(h), 34) + l_padding(agrl_line_6g[1], 13) + l_padding(agrl_line_6g[2], 19) + l_padding('agrl_{}'.format(h), 16) + l_padding(agrl_line_6g[4], 17) + l_padding(agrl_line_6g[5], 25) + l_padding(
                    agrl_line_6g[6], 18) + l_padding(agrl_line_6g[7], 10) + l_padding(agrl_line_6g[8], 26) + l_padding(agrl_line_6g[9], 18) + l_padding(agrl_line_6g[10], 18) + l_padding(agrl_line_6g[11], 18) + l_padding(agrl_line_6g[12], 18) + l_padding(agrl_line_6g[13], 18) + '\n'
                l_file.write(lum)
                list_mgt.append(agrl_line_6g[0]+'_{0}'.format(h))
            elif agrl_line_6h[0] == 'agrl_lum':
                lum = l_padding(agrl_line_6h[0]+'_{0}'.format(h), 34) + l_padding(agrl_line_6h[1], 13) + l_padding(agrl_line_6h[2], 19) + l_padding('agrl_{}'.format(h), 16) + l_padding(agrl_line_6h[4], 17) + l_padding(agrl_line_6h[5], 25) + l_padding(
                    agrl_line_6h[6], 18) + l_padding(agrl_line_6h[7], 10) + l_padding(agrl_line_6h[8], 26) + l_padding(agrl_line_6h[9], 18) + l_padding(agrl_line_6h[10], 18) + l_padding(agrl_line_6h[11], 18) + l_padding(agrl_line_6h[12], 18) + l_padding(agrl_line_6h[13], 18) + '\n'
                l_file.write(lum)
                list_mgt.append(agrl_line_6h[0]+'_{0}'.format(h))
            elif agrl_line_6i[0] == 'agrl_lum':
                lum = l_padding(agrl_line_6i[0]+'_{0}'.format(h), 34) + l_padding(agrl_line_6i[1], 13) + l_padding(agrl_line_6i[2], 19) + l_padding('agrl_{}'.format(h), 16) + l_padding(agrl_line_6i[4], 17) + l_padding(agrl_line_6i[5], 25) + l_padding(
                    agrl_line_6i[6], 18) + l_padding(agrl_line_6i[7], 10) + l_padding(agrl_line_6i[8], 26) + l_padding(agrl_line_6i[9], 18) + l_padding(agrl_line_6i[10], 18) + l_padding(agrl_line_6i[11], 18) + l_padding(agrl_line_6i[12], 18) + l_padding(agrl_line_6i[13], 18) + '\n'
                l_file.write(lum)
                list_mgt.append(agrl_line_6i[0]+'_{0}'.format(h))
            elif agrl_line_6j[0] == 'agrl_lum':
                lum = l_padding(agrl_line_6j[0]+'_{0}'.format(h), 34) + l_padding(agrl_line_6j[1], 13) + l_padding(agrl_line_6j[2], 19) + l_padding('agrl_{}'.format(h), 16) + l_padding(agrl_line_6j[4], 17) + l_padding(agrl_line_6j[5], 25) + l_padding(
                    agrl_line_6j[6], 18) + l_padding(agrl_line_6j[7], 10) + l_padding(agrl_line_6j[8], 26) + l_padding(agrl_line_6j[9], 18) + l_padding(agrl_line_6j[10], 18) + l_padding(agrl_line_6j[11], 18) + l_padding(agrl_line_6j[12], 18) + l_padding(agrl_line_6j[13], 18) + '\n'
                l_file.write(lum)
                list_mgt.append(agrl_line_6j[0]+'_{0}'.format(h))

    # irrigated HRUs
    for h, n in zip(nfery_pfery_dict_irr, plant_harv_dict_irr):
        line29 = l_padding('name', 25) + l_padding('conds', 11) + \
            l_padding('alts', 10) + l_padding('acts', 10) + '\n'
        line30 = l_padding('fert_hru{0}'.format(h), 29) + l_padding(str(conditions_irr), 10) + \
            l_padding(str(alternatives_irr), 10) + \
            l_padding(str(actions_irr), 10) + '\n'
        line31 = l_padding('var', 27) + l_padding('obj', 6) + l_padding('obj_num', 18) + \
            l_padding('lim_var', 19) + l_padding('lim_op',
                                                 11) + l_padding('lim_const', 15)
        for j in range(1, 5 + numb_years):
            line31 = line31 + l_padding('alt' + str(j), 10)
        line31 = line31 + '\n'
        if plant_harv_dict_irr[h][0][0] == 1.0:  # wheat
            line_xx = l_padding('w_stress', 27) + l_padding('hru', 12) + l_padding('0', 15) + l_padding('null', 21) + l_padding('-', 8) + l_padding('0.70000', 16) + l_padding('-', 10) + l_padding(
                '-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('<', 10)+l_padding('<', 10) + l_padding('-', 10) + '\n'
            line32 = l_padding('jday', 27) + l_padding('hru', 12) + l_padding('0', 15) + l_padding('null', 21) + l_padding('-', 8) + l_padding('{}'.format(plant_harv_dict_irr[h][1][0])+'0000', 16) + l_padding(
                '=', 10) + l_padding('=', 10) + l_padding('=', 10) + l_padding('=', 10) + l_padding('=', 10) + l_padding('=', 10) + l_padding('-', 10) + l_padding('>', 10) + l_padding('-', 10) + l_padding('-', 10) + '\n'
            line33 = l_padding('jday', 27) + l_padding('hru', 12) + l_padding('0', 15) + l_padding('null', 21) + l_padding('-', 8) + l_padding('{}'.format(plant_harv_dict_irr[h][2][0])+'0000', 16) + l_padding(
                '-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('=', 10) + l_padding('-', 10) + l_padding('<', 10) + l_padding('-', 10) + '\n'
            line42 = l_padding('plant', 27) + l_padding('hru', 12) + l_padding('0', 9) + l_padding('plant_swht', 22) + l_padding('swht', 12) + l_padding('0.00000', 12) + l_padding('1.00000', 11) + l_padding(
                'null', 14) + l_padding('y', 4) + l_padding('y', 4) + l_padding('y', 4) + l_padding('y', 4) + l_padding('y', 4) + l_padding('y', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + '\n'
            line43 = l_padding('harvest_kill', 27) + l_padding('hru', 12) + l_padding('0', 9) + l_padding('grain_harv', 22) + l_padding('swht', 12) + l_padding('0.00000', 12) + l_padding('1.00000', 11) + \
                l_padding('grain', 14) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding(
                'n', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('y', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + '\n'
            line_yy = l_padding('irr_demand', 27) + l_padding('hru', 12) + l_padding('0', 9) + l_padding('drip_high', 22) + l_padding('drip', 10) + l_padding('50.00000', 14) + l_padding('0.00000', 12) + l_padding('unlim', 13) + \
                l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + \
                l_padding('n', 4) + l_padding('n', 4) + l_padding('y', 4) + \
                l_padding('y', 4) + l_padding('n', 4) + '\n'
            community_plant['agrl_lum_{}'.format(h)] = 'swht_comm'

        elif plant_harv_dict_irr[h][0][0] == 2.0:  # maize
            line_xx = l_padding('w_stress', 27) + l_padding('hru', 12) + l_padding('0', 15) + l_padding('null', 21) + l_padding('-', 8) + l_padding('0.70000', 16) + l_padding('-', 10) + l_padding(
                '-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('<', 10)+l_padding('<', 10) + l_padding('-', 10) + '\n'
            line32 = l_padding('jday', 27) + l_padding('hru', 12) + l_padding('0', 15) + l_padding('null', 21) + l_padding('-', 8) + l_padding('{}'.format(plant_harv_dict_irr[h][1][1])+'0000', 16) + l_padding(
                '=', 10) + l_padding('=', 10) + l_padding('=', 10) + l_padding('=', 10) + l_padding('=', 10) + l_padding('=', 10) + l_padding('-', 10) + l_padding('>', 10) + l_padding('-', 10) + l_padding('-', 10) + '\n'
            line33 = l_padding('jday', 27) + l_padding('hru', 12) + l_padding('0', 15) + l_padding('null', 21) + l_padding('-', 8) + l_padding('{}'.format(plant_harv_dict_irr[h][2][1])+'0000', 16) + l_padding(
                '-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('=', 10) + l_padding('-', 10) + l_padding('<', 10) + l_padding('-', 10) + '\n'
            line42 = l_padding('plant', 27) + l_padding('hru', 12) + l_padding('0', 9) + l_padding('plant_corn', 22) + l_padding('corn', 12) + l_padding('0.00000', 12) + l_padding('1.00000', 11) + l_padding(
                'null', 14) + l_padding('y', 4) + l_padding('y', 4) + l_padding('y', 4) + l_padding('y', 4) + l_padding('y', 4) + l_padding('y', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + '\n'
            line43 = l_padding('harvest_kill', 27) + l_padding('hru', 12) + l_padding('0', 9) + l_padding('grain_harv', 22) + l_padding('corn', 12) + l_padding('0.00000', 12) + l_padding('1.00000', 11) + \
                l_padding('grain', 14) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding(
                'n', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('y', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + '\n'
            line_yy = l_padding('irr_demand', 27) + l_padding('hru', 12) + l_padding('0', 9) + l_padding('drip_high', 22) + l_padding('drip', 10) + l_padding('50.00000', 14) + l_padding('0.00000', 12) + l_padding('unlim', 13) + \
                l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + \
                l_padding('n', 4) + l_padding('n', 4) + l_padding('y', 4) + \
                l_padding('y', 4) + l_padding('n', 4) + '\n'
            community_plant['agrl_lum_{}'.format(h)] = 'corn_comm'

        elif plant_harv_dict_irr[h][0][0] == 3.0:  # soyabean
            line_xx = l_padding('w_stress', 27) + l_padding('hru', 12) + l_padding('0', 15) + l_padding('null', 21) + l_padding('-', 8) + l_padding('0.90000', 16) + l_padding('-', 10) + l_padding(
                '-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('<', 10)+l_padding('<', 10) + l_padding('-', 10) + '\n'
            line32 = l_padding('jday', 27) + l_padding('hru', 12) + l_padding('0', 15) + l_padding('null', 21) + l_padding('-', 8) + l_padding('{}'.format(plant_harv_dict_irr[h][1][2])+'0000', 16) + l_padding(
                '=', 10) + l_padding('=', 10) + l_padding('=', 10) + l_padding('=', 10) + l_padding('=', 10) + l_padding('=', 10) + l_padding('-', 10) + l_padding('>', 10) + l_padding('-', 10) + l_padding('-', 10) + '\n'
            line33 = l_padding('jday', 27) + l_padding('hru', 12) + l_padding('0', 15) + l_padding('null', 21) + l_padding('-', 8) + l_padding('{}'.format(plant_harv_dict_irr[h][2][2])+'0000', 16) + l_padding(
                '-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('=', 10) + l_padding('-', 10) + l_padding('<', 10) + l_padding('-', 10) + '\n'
            line42 = l_padding('plant', 27) + l_padding('hru', 12) + l_padding('0', 9) + l_padding('plant_soyb', 22) + l_padding('soyb', 12) + l_padding('0.00000', 12) + l_padding('1.00000', 11) + l_padding(
                'null', 14) + l_padding('y', 4) + l_padding('y', 4) + l_padding('y', 4) + l_padding('y', 4) + l_padding('y', 4) + l_padding('y', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + '\n'
            line43 = l_padding('harvest_kill', 27) + l_padding('hru', 12) + l_padding('0', 9) + l_padding('grain_harv', 22) + l_padding('soyb', 12) + l_padding('0.00000', 12) + l_padding('1.00000', 11) + \
                l_padding('grain', 14) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding(
                'n', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('y', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + '\n'
            line_yy = l_padding('irr_demand', 27) + l_padding('hru', 12) + l_padding('0', 9) + l_padding('drip_high', 22) + l_padding('drip', 10) + l_padding('50.00000', 14) + l_padding('0.00000', 12) + l_padding('unlim', 13) + \
                l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + \
                l_padding('n', 4) + l_padding('n', 4) + l_padding('y', 4) + \
                l_padding('y', 4) + l_padding('n', 4) + '\n'
            community_plant['agrl_lum_{}'.format(h)] = 'soyb_comm'

        # using rice
        elif plant_harv_dict_irr[h][0][0] == 4.0:
            line_xx = l_padding('w_stress', 27) + l_padding('hru', 12) + l_padding('0', 15) + l_padding('null', 21) + l_padding('-', 8) + l_padding('0.70000', 16) + l_padding('-', 10) + l_padding(
                '-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('<', 10)+l_padding('<', 10) + l_padding('-', 10) + '\n'
            line32 = l_padding('jday', 27) + l_padding('hru', 12) + l_padding('0', 15) + l_padding('null', 21) + l_padding('-', 8) + l_padding('{}'.format(plant_harv_dict_irr[h][1][3])+'0000', 16) + l_padding(
                '=', 10) + l_padding('=', 10) + l_padding('=', 10) + l_padding('=', 10) + l_padding('=', 10) + l_padding('=', 10) + l_padding('-', 10) + l_padding('>', 10) + l_padding('-', 10) + l_padding('-', 10) + '\n'
            line33 = l_padding('jday', 27) + l_padding('hru', 12) + l_padding('0', 15) + l_padding('null', 21) + l_padding('-', 8) + l_padding('{}'.format(plant_harv_dict_irr[h][2][3])+'0000', 16) + l_padding(
                '-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('=', 10) + l_padding('-', 10) + l_padding('<', 10) + l_padding('-', 10) + '\n'
            line42 = l_padding('plant', 27) + l_padding('hru', 12) + l_padding('0', 9) + l_padding('plant_rice', 22) + l_padding('rice', 12) + l_padding('0.00000', 12) + l_padding('1.00000', 11) + l_padding(
                'null', 14) + l_padding('y', 4) + l_padding('y', 4) + l_padding('y', 4) + l_padding('y', 4) + l_padding('y', 4) + l_padding('y', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + '\n'
            line43 = l_padding('harvest_kill', 27) + l_padding('hru', 12) + l_padding('0', 9) + l_padding('grain_rice', 22) + l_padding('rice', 12) + l_padding('0.00000', 12) + l_padding('1.00000', 11) + \
                l_padding('grain', 14) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding(
                'n', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('y', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + '\n'
            line_yy = l_padding('irr_demand', 27) + l_padding('hru', 12) + l_padding('0', 9) + l_padding('drip_high', 22) + l_padding('drip', 10) + l_padding('50.00000', 14) + l_padding('0.00000', 12) + l_padding('unlim', 13) + \
                l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + \
                l_padding('n', 4) + l_padding('n', 4) + l_padding('y', 4) + \
                l_padding('y', 4) + l_padding('n', 4) + '\n'
            community_plant['agrl_lum_{}'.format(h)] = 'rice_comm'

        elif plant_harv_dict_irr[h][0][0] == 5.0:  # sugarcane
            line_xx = l_padding('w_stress', 27) + l_padding('hru', 12) + l_padding('0', 15) + l_padding('null', 21) + l_padding('-', 8) + l_padding('0.90000', 16) + l_padding('-', 10) + l_padding(
                '-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('<', 10)+l_padding('<', 10) + l_padding('-', 10) + '\n'
            line32 = l_padding('jday', 27) + l_padding('hru', 12) + l_padding('0', 15) + l_padding('null', 21) + l_padding('-', 8) + l_padding('{}'.format(plant_harv_dict_irr[h][1][4])+'0000', 16) + l_padding(
                '=', 10) + l_padding('=', 10) + l_padding('=', 10) + l_padding('=', 10) + l_padding('=', 10) + l_padding('=', 10) + l_padding('-', 10) + l_padding('>', 10) + l_padding('-', 10) + l_padding('-', 10) + '\n'
            line33 = l_padding('jday', 27) + l_padding('hru', 12) + l_padding('0', 15) + l_padding('null', 21) + l_padding('-', 8) + l_padding('{}'.format(plant_harv_dict_irr[h][2][4])+'0000', 16) + l_padding(
                '-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('=', 10) + l_padding('-', 10) + l_padding('<', 10) + l_padding('-', 10) + '\n'
            line42 = l_padding('plant', 27) + l_padding('hru', 12) + l_padding('0', 9) + l_padding('plant_sugc', 22) + l_padding('sugc', 12) + l_padding('0.00000', 12) + l_padding('1.00000', 11) + l_padding(
                'null', 14) + l_padding('y', 4) + l_padding('y', 4) + l_padding('y', 4) + l_padding('y', 4) + l_padding('y', 4) + l_padding('y', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + '\n'
            line43 = l_padding('harvest_kill', 27) + l_padding('hru', 12) + l_padding('0', 9) + l_padding('grain_harv', 22) + l_padding('sugc', 12) + l_padding('0.00000', 12) + l_padding('1.00000', 11) + \
                l_padding('grain', 14) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding(
                'n', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('y', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + '\n'
            line_yy = l_padding('irr_demand', 27) + l_padding('hru', 12) + l_padding('0', 9) + l_padding('drip_high', 22) + l_padding('drip', 10) + l_padding('50.00000', 14) + l_padding('0.00000', 12) + l_padding('unlim', 13) + \
                l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + \
                l_padding('n', 4) + l_padding('n', 4) + l_padding('y', 4) + \
                l_padding('y', 4) + l_padding('n', 4) + '\n'
            community_plant['agrl_lum_{}'.format(h)] = 'sugc_comm'

        # incase there is a pixel mismatch-and bare soil is gotten, use maize
        elif plant_harv_dict_irr[h][0][0] == 6.0:
            line_xx = l_padding('w_stress', 27) + l_padding('hru', 12) + l_padding('0', 15) + l_padding('null', 21) + l_padding('-', 8) + l_padding('0.90000', 16) + l_padding('-', 10) + l_padding(
                '-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('<', 10)+l_padding('<', 10) + l_padding('-', 10) + '\n'
            line32 = l_padding('jday', 27) + l_padding('hru', 12) + l_padding('0', 15) + l_padding('null', 21) + l_padding('-', 8) + l_padding('0.0000', 16) + l_padding(
                '=', 10) + l_padding('=', 10) + l_padding('=', 10) + l_padding('=', 10) + l_padding('=', 10) + l_padding('=', 10) + l_padding('-', 10) + l_padding('>', 10) + l_padding('-', 10) + l_padding('-', 10) + '\n'
            line33 = l_padding('jday', 27) + l_padding('hru', 12) + l_padding('0', 15) + l_padding('null', 21) + l_padding('-', 8) + l_padding('0.0000', 16) + l_padding(
                '-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('=', 10) + l_padding('-', 10) + l_padding('<', 10) + l_padding('-', 10) + '\n'
            line42 = l_padding('plant', 27) + l_padding('hru', 12) + l_padding('0', 9) + l_padding('plant_corn', 22) + l_padding('corn', 12) + l_padding('0.00000', 12) + l_padding('1.00000', 11) + l_padding(
                'null', 14) + l_padding('y', 4) + l_padding('y', 4) + l_padding('y', 4) + l_padding('y', 4) + l_padding('y', 4) + l_padding('y', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + '\n'
            line43 = l_padding('harvest_kill', 27) + l_padding('hru', 12) + l_padding('0', 9) + l_padding('grain_harv', 22) + l_padding('corn', 12) + l_padding('0.00000', 12) + l_padding('1.00000', 11) + \
                l_padding('grain', 14) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding(
                'n', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('y', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + '\n'
            line_yy = l_padding('irr_demand', 27) + l_padding('hru', 12) + l_padding('0', 9) + l_padding('drip_high', 22) + l_padding('drip', 12) + l_padding('50.00000', 14) + l_padding('0.00000', 12) + l_padding('unlim', 13) + \
                l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + \
                l_padding('n', 4) + l_padding('n', 4) + l_padding('y', 4) + \
                l_padding('y', 4) + l_padding('n', 4) + '\n'
            community_plant['agrl_lum_{}'.format(h)] = 'corn_comm'
        else:
            raise ValueError(f"Unsupported irrigated crop code {plant_harv_dict_irr[h][0][0]!r} for HRU {h}")

        line34 = l_padding('year_rot', 27) + l_padding('hru', 12) + l_padding('0', 15) + l_padding('null', 21) + l_padding('-', 8) + l_padding('0.00000', 16) + l_padding(
            '>', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + '\n'
        line34a = l_padding('year_rot', 27) + l_padding('hru', 12) + l_padding('0', 15) + l_padding('null', 21) + l_padding('-', 8) + l_padding('10.00000', 16) + l_padding(
            '<', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + '\n'
        line35 = l_padding('year_rot', 27) + l_padding('hru', 12) + l_padding('0', 15) + l_padding('null', 21) + l_padding('-', 8) + l_padding('9.00000', 16) + l_padding(
            '-', 10) + l_padding('>', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + '\n'
        line35a = l_padding('year_rot', 27) + l_padding('hru', 12) + l_padding('0', 15) + l_padding('null', 21) + l_padding('-', 8) + l_padding('19.00000', 16) + l_padding(
            '-', 10) + l_padding('<', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + '\n'
        line36 = l_padding('year_rot', 27) + l_padding('hru', 12) + l_padding('0', 15) + l_padding('null', 21) + l_padding('-', 8) + l_padding('18.00000', 16) + l_padding(
            '-', 10) + l_padding('-', 10) + l_padding('>', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + '\n'
        line36a = l_padding('year_rot', 27) + l_padding('hru', 12) + l_padding('0', 15) + l_padding('null', 21) + l_padding('-', 8) + l_padding('28.00000', 16) + l_padding(
            '-', 10) + l_padding('-', 10) + l_padding('<', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + '\n'
        line37 = l_padding('year_rot', 27) + l_padding('hru', 12) + l_padding('0', 15) + l_padding('null', 21) + l_padding('-', 8) + l_padding('27.00000', 16) + l_padding(
            '-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('>', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + '\n'
        line37a = l_padding('year_rot', 27) + l_padding('hru', 12) + l_padding('0', 15) + l_padding('null', 21) + l_padding('-', 8) + l_padding('36.00000', 16) + l_padding(
            '-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('<', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + '\n'
        line38 = l_padding('year_rot', 27) + l_padding('hru', 12) + l_padding('0', 15) + l_padding('null', 21) + l_padding('-', 8) + l_padding('35.00000', 16) + l_padding(
            '-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('>', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + '\n'
        line38a = l_padding('year_rot', 27) + l_padding('hru', 12) + l_padding('0', 15) + l_padding('null', 21) + l_padding('-', 8) + l_padding('41.00000', 16) + l_padding(
            '-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('<', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + '\n'
        line39 = l_padding('year_rot', 27) + l_padding('hru', 12) + l_padding('0', 15) + l_padding('null', 21) + l_padding('-', 8) + l_padding('40.00000', 16) + l_padding(
            '-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('>', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + '\n'
        line40 = l_padding('year_rot', 27) + l_padding('hru', 12) + l_padding('0', 15) + l_padding('null', 21) + l_padding('-', 8) + l_padding('45.00000', 16) + l_padding(
            '-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('-', 10) + l_padding('>', 10) + '\n'
        line41 = l_padding('act_typ', 27) + l_padding('obj', 6) + l_padding('obj_num', 21) + l_padding('name', 16) + l_padding(
            'option', 15) + l_padding('const', 10) + l_padding('const2', 14) + l_padding('fp', 9) + l_padding('outcome', 9) + '\n'

        # nitrogen application
        line44 = l_padding('fertilize', 27) + l_padding('hru', 12) + l_padding('0', 9) + l_padding('ElementalN', 22) + l_padding('elem_n', 12) + l_padding(str(round(nfery_pfery_dict_irr[h][0][0]*1, 0))+'0000', 12) + l_padding(
            '1.00000', 11) + l_padding('broadcast', 14) + l_padding('y', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + '\n'
        line45 = l_padding('fertilize', 27) + l_padding('hru', 12) + l_padding('0', 9) + l_padding('ElementalN', 22) + l_padding('elem_n', 12) + l_padding(str(round(nfery_pfery_dict_irr[h][0][1]*1, 0))+'0000', 12) + l_padding(
            '1.00000', 11) + l_padding('broadcast', 14) + l_padding('n', 4) + l_padding('y', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + '\n'
        line46 = l_padding('fertilize', 27) + l_padding('hru', 12) + l_padding('0', 9) + l_padding('ElementalN', 22) + l_padding('elem_n', 12) + l_padding(str(round(nfery_pfery_dict_irr[h][0][2]*1, 0))+'0000', 12) + l_padding(
            '1.00000', 11) + l_padding('broadcast', 14) + l_padding('n', 4) + l_padding('n', 4) + l_padding('y', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + '\n'
        line47 = l_padding('fertilize', 27) + l_padding('hru', 12) + l_padding('0', 9) + l_padding('ElementalN', 22) + l_padding('elem_n', 12) + l_padding(str(round(nfery_pfery_dict_irr[h][0][3]*1, 0))+'0000', 12) + l_padding(
            '1.00000', 11) + l_padding('broadcast', 14) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('y', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + '\n'
        line48 = l_padding('fertilize', 27) + l_padding('hru', 12) + l_padding('0', 9) + l_padding('ElementalN', 22) + l_padding('elem_n', 12) + l_padding(str(round(nfery_pfery_dict_irr[h][0][4]*1, 0))+'0000', 12) + l_padding(
            '1.00000', 11) + l_padding('broadcast', 14) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('y', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + '\n'
        line49 = l_padding('fertilize', 27) + l_padding('hru', 12) + l_padding('0', 9) + l_padding('ElementalN', 22) + l_padding('elem_n', 12) + l_padding(str(round(nfery_pfery_dict_irr[h][0][5]*1, 0))+'0000', 12) + l_padding(
            '1.00000', 11) + l_padding('broadcast', 14) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('y', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + '\n'

    # phosphorus application
        line50 = l_padding('fertilize', 27) + l_padding('hru', 12) + l_padding('0', 9) + l_padding('ElementalP', 22) + l_padding('elem_p', 12) + l_padding(str(round(nfery_pfery_dict_irr[h][1][0]*1, 0))+'0000', 12) + l_padding(
            '1.00000', 11) + l_padding('broadcast', 14) + l_padding('y', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + '\n'
        line51 = l_padding('fertilize', 27) + l_padding('hru', 12) + l_padding('0', 9) + l_padding('ElementalP', 22) + l_padding('elem_p', 12) + l_padding(str(round(nfery_pfery_dict_irr[h][1][1]*1, 0))+'0000', 12) + l_padding(
            '1.00000', 11) + l_padding('broadcast', 14) + l_padding('n', 4) + l_padding('y', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + '\n'
        line52 = l_padding('fertilize', 27) + l_padding('hru', 12) + l_padding('0', 9) + l_padding('ElementalP', 22) + l_padding('elem_p', 12) + l_padding(str(round(nfery_pfery_dict_irr[h][1][2]*1, 0))+'0000', 12) + l_padding(
            '1.00000', 11) + l_padding('broadcast', 14) + l_padding('n', 4) + l_padding('n', 4) + l_padding('y', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + '\n'
        line53 = l_padding('fertilize', 27) + l_padding('hru', 12) + l_padding('0', 9) + l_padding('ElementalP', 22) + l_padding('elem_p', 12) + l_padding(str(round(nfery_pfery_dict_irr[h][1][3]*1, 0))+'0000', 12) + l_padding(
            '1.00000', 11) + l_padding('broadcast', 14) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('y', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + '\n'
        line54 = l_padding('fertilize', 27) + l_padding('hru', 12) + l_padding('0', 9) + l_padding('ElementalP', 22) + l_padding('elem_p', 12) + l_padding(str(round(nfery_pfery_dict_irr[h][1][4]*1, 0))+'0000', 12) + l_padding(
            '1.00000', 11) + l_padding('broadcast', 14) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('y', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + '\n'
        line55 = l_padding('fertilize', 27) + l_padding('hru', 12) + l_padding('0', 9) + l_padding('ElementalP', 22) + l_padding('elem_p', 12) + l_padding(str(round(nfery_pfery_dict_irr[h][1][5]*1, 0))+'0000', 12) + l_padding(
            '1.00000', 11) + l_padding('broadcast', 14) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('y', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + '\n'
        line56 = l_padding('rot_reset', 27) + l_padding('hru', 12) + l_padding('0', 12) + l_padding('reset_1', 21) + l_padding('null', 11) + l_padding('1.00000', 11) + l_padding('0.00000', 11) + \
            l_padding('null', 14) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding(
            'n', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('n', 4) + l_padding('y', 4) + '\n'+'\n'
        g.write(line29), g.write(line30), g.write(line31), g.write(line_xx), g.write(line32), g.write(line33), g.write(line34), g.write(line34a), g.write(line35), g.write(line35a), g.write(line36), g.write(line36a), g.write(line37), g.write(line37a), g.write(line38), g.write(line38a), g.write(line39), g.write(line40), g.write(line41), g.write(line42), g.write(
            line43), g.write(line_yy), g.write(line44), g.write(line45), g.write(line46), g.write(line47), g.write(line48), g.write(line49), g.write(line50), g.write(line51), g.write(line52), g.write(line53), g.write(line54), g.write(line55), g.write(line56)
        # managament file - irrigated hrus
        mf5 = l_padding('agrl_{}'.format(h), 34) + l_padding('0',
                                                             13) + l_padding('1', 21) + '\n'
        mf6 = r_padding('fert_hru{0}'.format(h), 66) + '\n'
        # mf7 = r_padding('irr_str8 ', 66) + '\n'
        mf.write(mf5)
        mf.write(mf6)
        # mf.write(mf7)
        # landuse file-irrigated
        with open(lum_file, 'a') as l_file:
            if agrl_line_1[0] == 'agrl_lum':
                lum = l_padding(agrl_line_1[0]+'_{0}'.format(h), 34) + l_padding(agrl_line_1[1], 13) + l_padding(agrl_line_1[2], 19) + l_padding('agrl_{}'.format(h), 16) + l_padding(agrl_line_1[4], 17) + l_padding(agrl_line_1[5], 25) + l_padding(
                    agrl_line_1[6], 18) + l_padding(agrl_line_1[7], 10) + l_padding(agrl_line_1[8], 26) + l_padding(agrl_line_1[9], 18) + l_padding(agrl_line_1[10], 18) + l_padding(agrl_line_1[11], 18) + l_padding(agrl_line_1[12], 18) + l_padding(agrl_line_1[13], 18) + '\n'
                l_file.write(lum)
                list_mgt_irr.append(agrl_line_1[0]+'_{0}'.format(h))
            elif agrl_line_2[0] == 'agrl_lum':
                lum = l_padding(agrl_line_2[0]+'_{0}'.format(h), 34) + l_padding(agrl_line_2[1], 13) + l_padding(agrl_line_2[2], 19) + l_padding('agrl_{}'.format(h), 16) + l_padding(agrl_line_2[4], 17) + l_padding(agrl_line_2[5], 25) + l_padding(
                    agrl_line_2[6], 18) + l_padding(agrl_line_2[7], 10) + l_padding(agrl_line_2[8], 26) + l_padding(agrl_line_2[9], 18) + l_padding(agrl_line_2[10], 18) + l_padding(agrl_line_2[11], 18) + l_padding(agrl_line_2[12], 18) + l_padding(agrl_line_2[13], 18) + '\n'
                l_file.write(lum)
                list_mgt_irr.append(agrl_line_2[0]+'_{0}'.format(h))
            elif agrl_line_3[0] == 'agrl_lum':
                lum = l_padding(agrl_line_3[0]+'_{0}'.format(h), 34) + l_padding(agrl_line_3[1], 13) + l_padding(agrl_line_3[2], 19) + l_padding('agrl_{}'.format(h), 16) + l_padding(agrl_line_3[4], 17) + l_padding(agrl_line_3[5], 25) + l_padding(
                    agrl_line_3[6], 18) + l_padding(agrl_line_3[7], 10) + l_padding(agrl_line_3[8], 26) + l_padding(agrl_line_3[9], 18) + l_padding(agrl_line_3[10], 18) + l_padding(agrl_line_3[11], 18) + l_padding(agrl_line_3[12], 18) + l_padding(agrl_line_3[13], 18) + '\n'
                l_file.write(lum)
                list_mgt_irr.append(agrl_line_3[0]+'_{0}'.format(h))
            elif agrl_line_4[0] == 'agrl_lum':
                lum = l_padding(agrl_line_4[0]+'_{0}'.format(h), 34) + l_padding(agrl_line_4[1], 13) + l_padding(agrl_line_4[2], 19) + l_padding('agrl_{}'.format(h), 16) + l_padding(agrl_line_4[4], 17) + l_padding(agrl_line_4[5], 25) + l_padding(
                    agrl_line_4[6], 18) + l_padding(agrl_line_4[7], 10) + l_padding(agrl_line_4[8], 26) + l_padding(agrl_line_4[9], 18) + l_padding(agrl_line_4[10], 18) + l_padding(agrl_line_4[11], 18) + l_padding(agrl_line_4[12], 18) + l_padding(agrl_line_4[13], 18) + '\n'
                l_file.write(lum)
                list_mgt_irr.append(agrl_line_4[0]+'_{0}'.format(h))
            elif agrl_line_5[0] == 'agrl_lum':
                lum = l_padding(agrl_line_5[0]+'_{0}'.format(h), 34) + l_padding(agrl_line_5[1], 13) + l_padding(agrl_line_5[2], 19) + l_padding('agrl_{}'.format(h), 16) + l_padding(agrl_line_5[4], 17) + l_padding(agrl_line_5[5], 25) + l_padding(
                    agrl_line_5[6], 18) + l_padding(agrl_line_5[7], 10) + l_padding(agrl_line_5[8], 26) + l_padding(agrl_line_5[9], 18) + l_padding(agrl_line_5[10], 18) + l_padding(agrl_line_5[11], 18) + l_padding(agrl_line_5[12], 18) + l_padding(agrl_line_5[13], 18) + '\n'
                l_file.write(lum)
                list_mgt_irr.append(agrl_line_5[0]+'_{0}'.format(h))
            elif agrl_line_6[0] == 'agrl_lum':
                lum = l_padding(agrl_line_6[0]+'_{0}'.format(h), 34) + l_padding(agrl_line_6[1], 13) + l_padding(agrl_line_6[2], 19) + l_padding('agrl_{}'.format(h), 16) + l_padding(agrl_line_6[4], 17) + l_padding(agrl_line_6[5], 25) + l_padding(
                    agrl_line_6[6], 18) + l_padding(agrl_line_6[7], 10) + l_padding(agrl_line_6[8], 26) + l_padding(agrl_line_6[9], 18) + l_padding(agrl_line_6[10], 18) + l_padding(agrl_line_6[11], 18) + l_padding(agrl_line_6[12], 18) + l_padding(agrl_line_6[13], 18) + '\n'
                l_file.write(lum)
                list_mgt_irr.append(agrl_line_6[0]+'_{0}'.format(h))
            elif agrl_line_6a[0] == 'agrl_lum':
                lum = l_padding(agrl_line_6a[0]+'_{0}'.format(h), 34) + l_padding(agrl_line_6a[1], 13) + l_padding(agrl_line_6a[2], 19) + l_padding('agrl_{}'.format(h), 16) + l_padding(agrl_line_6a[4], 17) + l_padding(agrl_line_6a[5], 25) + l_padding(
                    agrl_line_6a[6], 18) + l_padding(agrl_line_6a[7], 10) + l_padding(agrl_line_6a[8], 26) + l_padding(agrl_line_6a[9], 18) + l_padding(agrl_line_6a[10], 18) + l_padding(agrl_line_6a[11], 18) + l_padding(agrl_line_6a[12], 18) + l_padding(agrl_line_6a[13], 18) + '\n'
                l_file.write(lum)
                list_mgt_irr.append(agrl_line_6a[0]+'_{0}'.format(h))
            elif agrl_line_6b[0] == 'agrl_lum':
                lum = l_padding(agrl_line_6b[0]+'_{0}'.format(h), 34) + l_padding(agrl_line_6b[1], 13) + l_padding(agrl_line_6b[2], 19) + l_padding('agrl_{}'.format(h), 16) + l_padding(agrl_line_6b[4], 17) + l_padding(agrl_line_6b[5], 25) + l_padding(
                    agrl_line_6b[6], 18) + l_padding(agrl_line_6b[7], 10) + l_padding(agrl_line_6b[8], 26) + l_padding(agrl_line_6b[9], 18) + l_padding(agrl_line_6b[10], 18) + l_padding(agrl_line_6b[11], 18) + l_padding(agrl_line_6b[12], 18) + l_padding(agrl_line_6b[13], 18) + '\n'
                l_file.write(lum)
                list_mgt_irr.append(agrl_line_6b[0]+'_{0}'.format(h))
            elif agrl_line_6c[0] == 'agrl_lum':
                lum = l_padding(agrl_line_6c[0]+'_{0}'.format(h), 34) + l_padding(agrl_line_6c[1], 13) + l_padding(agrl_line_6c[2], 19) + l_padding('agrl_{}'.format(h), 16) + l_padding(agrl_line_6c[4], 17) + l_padding(agrl_line_6c[5], 25) + l_padding(
                    agrl_line_6c[6], 18) + l_padding(agrl_line_6c[7], 10) + l_padding(agrl_line_6c[8], 26) + l_padding(agrl_line_6c[9], 18) + l_padding(agrl_line_6c[10], 18) + l_padding(agrl_line_6c[11], 18) + l_padding(agrl_line_6c[12], 18) + l_padding(agrl_line_6c[13], 18) + '\n'
                l_file.write(lum)
                list_mgt_irr.append(agrl_line_6c[0]+'_{0}'.format(h))
            elif agrl_line_6d[0] == 'agrl_lum':
                lum = l_padding(agrl_line_6d[0]+'_{0}'.format(h), 34) + l_padding(agrl_line_6d[1], 13) + l_padding(agrl_line_6d[2], 19) + l_padding('agrl_{}'.format(h), 16) + l_padding(agrl_line_6d[4], 17) + l_padding(agrl_line_6d[5], 25) + l_padding(
                    agrl_line_6d[6], 18) + l_padding(agrl_line_6d[7], 10) + l_padding(agrl_line_6d[8], 26) + l_padding(agrl_line_6d[9], 18) + l_padding(agrl_line_6d[10], 18) + l_padding(agrl_line_6d[11], 18) + l_padding(agrl_line_6d[12], 18) + l_padding(agrl_line_6d[13], 18) + '\n'
                l_file.write(lum)
                list_mgt_irr.append(agrl_line_6d[0]+'_{0}'.format(h))
            elif agrl_line_6e[0] == 'agrl_lum':
                lum = l_padding(agrl_line_6e[0]+'_{0}'.format(h), 34) + l_padding(agrl_line_6e[1], 13) + l_padding(agrl_line_6e[2], 19) + l_padding('agrl_{}'.format(h), 16) + l_padding(agrl_line_6e[4], 17) + l_padding(agrl_line_6e[5], 25) + l_padding(
                    agrl_line_6e[6], 18) + l_padding(agrl_line_6e[7], 10) + l_padding(agrl_line_6e[8], 26) + l_padding(agrl_line_6e[9], 18) + l_padding(agrl_line_6e[10], 18) + l_padding(agrl_line_6e[11], 18) + l_padding(agrl_line_6e[12], 18) + l_padding(agrl_line_6e[13], 18) + '\n'
                l_file.write(lum)
                list_mgt_irr.append(agrl_line_6e[0]+'_{0}'.format(h))
            elif agrl_line_6f[0] == 'agrl_lum':
                lum = l_padding(agrl_line_6f[0]+'_{0}'.format(h), 34) + l_padding(agrl_line_6f[1], 13) + l_padding(agrl_line_6f[2], 19) + l_padding('agrl_{}'.format(h), 16) + l_padding(agrl_line_6f[4], 17) + l_padding(agrl_line_6f[5], 25) + l_padding(
                    agrl_line_6f[6], 18) + l_padding(agrl_line_6f[7], 10) + l_padding(agrl_line_6f[8], 26) + l_padding(agrl_line_6f[9], 18) + l_padding(agrl_line_6f[10], 18) + l_padding(agrl_line_6f[11], 18) + l_padding(agrl_line_6f[12], 18) + l_padding(agrl_line_6f[13], 18) + '\n'
                l_file.write(lum)
                list_mgt_irr.append(agrl_line_6f[0]+'_{0}'.format(h))
            elif agrl_line_6g[0] == 'agrl_lum':
                lum = l_padding(agrl_line_6g[0]+'_{0}'.format(h), 34) + l_padding(agrl_line_6g[1], 13) + l_padding(agrl_line_6g[2], 19) + l_padding('agrl_{}'.format(h), 16) + l_padding(agrl_line_6g[4], 17) + l_padding(agrl_line_6g[5], 25) + l_padding(
                    agrl_line_6g[6], 18) + l_padding(agrl_line_6g[7], 10) + l_padding(agrl_line_6g[8], 26) + l_padding(agrl_line_6g[9], 18) + l_padding(agrl_line_6g[10], 18) + l_padding(agrl_line_6g[11], 18) + l_padding(agrl_line_6g[12], 18) + l_padding(agrl_line_6g[13], 18) + '\n'
                l_file.write(lum)
                list_mgt_irr.append(agrl_line_6g[0]+'_{0}'.format(h))
            elif agrl_line_6h[0] == 'agrl_lum':
                lum = l_padding(agrl_line_6h[0]+'_{0}'.format(h), 34) + l_padding(agrl_line_6h[1], 13) + l_padding(agrl_line_6h[2], 19) + l_padding('agrl_{}'.format(h), 16) + l_padding(agrl_line_6h[4], 17) + l_padding(agrl_line_6h[5], 25) + l_padding(
                    agrl_line_6h[6], 18) + l_padding(agrl_line_6h[7], 10) + l_padding(agrl_line_6h[8], 26) + l_padding(agrl_line_6h[9], 18) + l_padding(agrl_line_6h[10], 18) + l_padding(agrl_line_6h[11], 18) + l_padding(agrl_line_6h[12], 18) + l_padding(agrl_line_6h[13], 18) + '\n'
                l_file.write(lum)
                list_mgt_irr.append(agrl_line_6h[0]+'_{0}'.format(h))
            elif agrl_line_6i[0] == 'agrl_lum':
                lum = l_padding(agrl_line_6i[0]+'_{0}'.format(h), 34) + l_padding(agrl_line_6i[1], 13) + l_padding(agrl_line_6i[2], 19) + l_padding('agrl_{}'.format(h), 16) + l_padding(agrl_line_6i[4], 17) + l_padding(agrl_line_6i[5], 25) + l_padding(
                    agrl_line_6i[6], 18) + l_padding(agrl_line_6i[7], 10) + l_padding(agrl_line_6i[8], 26) + l_padding(agrl_line_6i[9], 18) + l_padding(agrl_line_6i[10], 18) + l_padding(agrl_line_6i[11], 18) + l_padding(agrl_line_6i[12], 18) + l_padding(agrl_line_6i[13], 18) + '\n'
                l_file.write(lum)
                list_mgt_irr.append(agrl_line_6i[0]+'_{0}'.format(h))
            elif agrl_line_6j[0] == 'agrl_lum':
                lum = l_padding(agrl_line_6j[0]+'_{0}'.format(h), 34) + l_padding(agrl_line_6j[1], 13) + l_padding(agrl_line_6j[2], 19) + l_padding('agrl_{}'.format(h), 16) + l_padding(agrl_line_6j[4], 17) + l_padding(agrl_line_6j[5], 25) + l_padding(
                    agrl_line_6j[6], 18) + l_padding(agrl_line_6j[7], 10) + l_padding(agrl_line_6j[8], 26) + l_padding(agrl_line_6j[9], 18) + l_padding(agrl_line_6j[10], 18) + l_padding(agrl_line_6j[11], 18) + l_padding(agrl_line_6j[12], 18) + l_padding(agrl_line_6j[13], 18) + '\n'
                l_file.write(lum)
                list_mgt_irr.append(agrl_line_6j[0]+'_{0}'.format(h))

    g.close()
    mf.close()

    # changing the hru-data file
    hru_dict = dict(zip(col_hru, list_mgt))
    hru_data_file = MODELS_ROOT + '/{}/scenario_files/hru-data.hru'.format(
        datazone)
    file_df = pd.read_csv(hru_data_file, delimiter=r'\s+', skiprows=1)
    for k in hru_dict:
        file_df.loc[file_df['id'] == k, 'lu_mgt'] = hru_dict[k]
    # irrigated hrus
    hru_dict_irr = dict(zip(col_hru_irr, list_mgt_irr))
    for x in hru_dict_irr:
        file_df.loc[file_df['id'] == x, 'lu_mgt'] = hru_dict_irr[x]
    file_df = file_df.replace(np.nan, 'null')
    draft_hru_data = MODELS_ROOT + '/{}/management_tables/useless_data.hru'.format(
        datazone)
    file_df.to_csv(draft_hru_data, sep='\t', index=False)

    new_hru_data_file = MODELS_ROOT + '/{}/management_tables/hru-data.hru'.format(
        datazone)
    hru_txt = open(new_hru_data_file, 'w+')
    with open(draft_hru_data, 'r') as f:
        for line in f:
            new_line = line.split()
            re_line = r_padding(new_line[0], 8) + r_padding(new_line[1], 18) + r_padding(new_line[2], 18) + r_padding(new_line[3], 18) + \
                r_padding(new_line[4], 18) + r_padding(new_line[5], 18) + \
                r_padding(new_line[6], 18) + r_padding(new_line[7], 18) + \
                r_padding(new_line[8], 18) + \
                r_padding(new_line[9], 18) + '\n'
            hru_txt.write(re_line)
    hru_txt.close()

    with open(new_hru_data_file, 'r') as contents:
        save = contents.read()
    with open(new_hru_data_file, 'w') as contents:
        contents.write(
            'hru-data.hru:-{}- albert version 2020'.format(datazone) + '\n')
    with open(new_hru_data_file, 'a') as contents:
        contents.write(save)

    # Recreating the landuse.lum file
    landuse_file = MODELS_ROOT + '/{}/management_tables/landuse_copy.lum'.format(
        datazone)
    landuse_df = pd.read_csv(landuse_file, delimiter=r'\s+', skiprows=1)
    for k in community_plant:
        landuse_df.loc[landuse_df['name'] ==
                       k, 'plnt_com'] = community_plant[k]
    landuse_df = landuse_df.replace(np.nan, 'null')
    landuse_df.to_csv('landuse_draft.lum', sep='\t', index=False)
    draft_landuse_file = MODELS_ROOT + '/{}/management_tables/landuse_draft.lum'.format(
        datazone)
    new_landuse_file = MODELS_ROOT + '/{}/management_tables/landuse.lum'.format(
        datazone)
    hru_txt = open(new_landuse_file, 'w+')
    with open(draft_landuse_file, 'r') as f:
        for line in f:
            new_line = line.split()
            re_line = r_padding(new_line[0], 8) + r_padding(new_line[1], 18) + r_padding(new_line[2], 18) + r_padding(new_line[3], 18) + \
                r_padding(new_line[4], 18) + r_padding(new_line[5], 18) + \
                r_padding(new_line[6], 18) + r_padding(new_line[7], 18) + \
                r_padding(new_line[8], 18) + r_padding(new_line[9], 18) + r_padding(
                new_line[10], 18) + r_padding(new_line[11], 18) + r_padding(new_line[12], 18) + r_padding(new_line[13], 18) + '\n'
            hru_txt.write(re_line)
    hru_txt.close()
    with open(new_landuse_file, 'r') as contents:
        save = contents.read()
    with open(new_landuse_file, 'w') as contents:
        contents.write(
            'landuse.lum:-{}- albert version 2026'.format(datazone) + '\n')
    with open(new_landuse_file, 'a') as contents:
        contents.write(save)
    os.remove('landuse_copy.lum'), os.remove('landuse_draft.lum')

    # creating a new plant.ini file
    plant_file_dir = MODELS_ROOT + '/{}/management_tables/plant.ini'.format(
        datazone)
    plnt_file = open(plant_file_dir, 'w+')
    line100 = 'plant.ini:-{}- written by SWAT+ editor version albert -2026'.format(
        datazone) + '\n'
    line200 = l_padding('pcom_name', 27) + l_padding('plt_cnt', 18) + l_padding('rot_yr_ini', 18) + l_padding('plt_name', 18) + l_padding('lc_status', 18) + l_padding(
        'lai_init', 18) + l_padding('bm_init', 18) + l_padding('phu_init', 18) + l_padding('plnt_pop', 18) + l_padding('yrs_init', 18) + l_padding('rsd_init', 18) + '\n'
    line300 = l_padding('agrl_comm', 33) + l_padding('1', 21) +\
        l_padding('1', 27) + '\n'
    line400 = r_padding('agrl', 62) + r_padding('n', 12) + r_padding('0.00000', 17) + r_padding('0.00000', 17) + \
        r_padding('0.00000', 17) + r_padding('0.00000', 19) + \
        r_padding('0.00000', 19) + r_padding('10000.00000', 19) + '\n'
    line500 = l_padding('corn_comm', 33) + l_padding('1', 21) + \
        l_padding('1', 27) + '\n'
    line600 = r_padding('corn', 62) + r_padding('n', 12) + r_padding('0.00000', 17) + r_padding('0.00000', 17) + \
        r_padding('0.00000', 17) + r_padding('0.00000', 19) + \
        r_padding('0.00000', 19) + r_padding('10000.00000', 19) + '\n'
    line700 = l_padding('soyb_comm', 33) + l_padding('1', 21) + \
        l_padding('1', 27) + '\n'
    line800 = r_padding('soyb', 62) + r_padding('n', 12) + r_padding('0.00000', 17) + r_padding('0.00000', 17) + \
        r_padding('0.00000', 17) + r_padding('0.00000', 19) + \
        r_padding('0.00000', 19) + r_padding('10000.00000', 19) + '\n'
    line900 = l_padding('rice_comm', 33) + l_padding('1', 21) + \
        l_padding('1', 27) + '\n'
    line1000 = r_padding('rice', 62) + r_padding('n', 12) + r_padding('0.00000', 17) + r_padding('0.00000', 17) + \
        r_padding('0.00000', 17) + r_padding('0.00000', 19) + \
        r_padding('0.00000', 19) + r_padding('10000.00000', 19) + '\n'
    line1100 = l_padding('swht_comm', 33) + l_padding('1', 21) + \
        l_padding('1', 27) + '\n'
    line1200 = r_padding('swht', 62) + r_padding('n', 12) + r_padding('0.00000', 17) + r_padding('0.00000', 17) + \
        r_padding('0.00000', 17) + r_padding('0.00000', 19) + \
        r_padding('0.00000', 19) + r_padding('10000.00000', 19) + '\n'
    line1300 = l_padding('sugc_comm', 33) + l_padding('1', 21) + \
        l_padding('1', 27) + '\n'
    line1400 = r_padding('sugc', 62) + r_padding('n', 12) + r_padding('0.00000', 17) + r_padding('0.00000', 17) + \
        r_padding('0.00000', 17) + r_padding('0.00000', 19) + \
        r_padding('0.00000', 19) + r_padding('10000.00000', 19) + '\n'
    line1500 = l_padding('rice_comm', 33) + l_padding('1', 21) + \
        l_padding('1', 27) + '\n'
    line1600 = r_padding('rice', 62) + r_padding('n', 12) + r_padding('0.00000', 17) + r_padding('0.00000', 17) + \
        r_padding('0.00000', 17) + r_padding('0.00000', 19) + \
        r_padding('0.00000', 19) + r_padding('10000.00000', 19) + '\n'
    line1700 = l_padding('frsd_comm', 33) + l_padding('1', 21) + \
        l_padding('1', 27) + '\n'
    line1800 = r_padding('frsd', 62) + r_padding('y', 12) + r_padding('2.00000', 17) + r_padding('50000.00000', 17) + \
        r_padding('0.00000', 17) + r_padding('0.00000', 19) + \
        r_padding('1.00000', 19) + r_padding('10000.00000', 19) + '\n'
    line1900 = l_padding('past_comm', 33) + l_padding('1', 21) + \
        l_padding('1', 27) + '\n'
    line2000 = r_padding('past', 62) + r_padding('y', 12) + r_padding('0.00000', 17) + r_padding('20000.00000', 17) + \
        r_padding('0.00000', 17) + r_padding('0.00000', 19) + \
        r_padding('1.00000', 19) + r_padding('10000.00000', 19) + '\n'
    line2100 = l_padding('rngb_comm', 33) + l_padding('1', 21) + \
        l_padding('1', 27) + '\n'
    line2200 = r_padding('rngb', 62) + r_padding('y', 12) + r_padding('2.00000', 17) + r_padding('20000.00000', 17) + \
        r_padding('0.00000', 17) + r_padding('0.00000', 19) + \
        r_padding('1.00000', 19) + r_padding('10000.00000', 19) + '\n'
    line2300 = l_padding('agrr_comm', 33) + l_padding('1', 21) + \
        l_padding('1', 27) + '\n'
    line2400 = r_padding('agrr', 62) + r_padding('n', 12) + r_padding('0.00000', 17) + r_padding('0.00000', 17) + \
        r_padding('0.00000', 17) + r_padding('0.00000', 19) + \
        r_padding('0.00000', 19) + r_padding('10000.00000', 19) + '\n'
    line2500 = l_padding('fodb_comm', 33) + l_padding('1',
                                                      21) + l_padding('1', 27) + '\n'
    line2600 = r_padding('fodb', 62) + r_padding('n', 12) + r_padding('0.00000', 17) + r_padding('0.00000', 17) + r_padding(
        '0.00000', 17) + r_padding('0.00000', 19) + r_padding('0.00000', 19) + r_padding('10000.00000', 19) + '\n'
    line2700 = l_padding('shrb_comm', 33) + l_padding('1',
                                                      21) + l_padding('1', 27) + '\n'
    line2800 = r_padding('shrb', 62) + r_padding('n', 12) + r_padding('0.00000', 17) + r_padding('0.00000', 17) + r_padding(
        '0.00000', 17) + r_padding('0.00000', 19) + r_padding('0.00000', 19) + r_padding('10000.00000', 19) + '\n'
    line2900 = l_padding('migs_comm', 33) + l_padding('1',
                                                      21) + l_padding('1', 27) + '\n'
    line3000 = r_padding('migs', 62) + r_padding('n', 12) + r_padding('0.00000', 17) + r_padding('0.00000', 17) + r_padding(
        '0.00000', 17) + r_padding('0.00000', 19) + r_padding('0.00000', 19) + r_padding('10000.00000', 19) + '\n'
    line3100 = l_padding('fomi_comm', 33) + l_padding('1',
                                                      21) + l_padding('1', 27) + '\n'
    line3200 = r_padding('fomi', 62) + r_padding('n', 12) + r_padding('0.00000', 17) + r_padding('0.00000', 17) + r_padding(
        '0.00000', 17) + r_padding('0.00000', 19) + r_padding('0.00000', 19) + r_padding('10000.00000', 19) + '\n'
    line3300 = l_padding('wetw_comm', 33) + l_padding('1',
                                                      21) + l_padding('1', 27) + '\n'
    line3400 = r_padding('wetw', 62) + r_padding('y', 12) + r_padding('2.00000', 17) + r_padding('5000.00000', 17) + \
        r_padding('0.00000', 17) + r_padding('0.00000', 19) + \
        r_padding('0.00000', 19) + r_padding('10000.00000', 19) + '\n'
    # line3300 = l_padding('wetf_comm', 33) + l_padding('1',
    #                                                   21) + l_padding('1', 27) + '\n'
    # line3400 = r_padding('wetf', 62) + r_padding('y', 12) + r_padding('2.00000', 17) + r_padding('5000.00000', 17) + \
    #     r_padding('0.00000', 17) + r_padding('0.00000', 19) + \
    #     r_padding('0.00000', 19) + r_padding('10000.00000', 19) + '\n'
    line3500 = l_padding('gras_comm', 33) + l_padding('1',
                                                      21) + l_padding('1', 27) + '\n'
    line3600 = r_padding('gras', 62) + r_padding('n', 12) + r_padding('0.00000', 17) + r_padding('0.00000', 17) + r_padding(
        '0.00000', 17) + r_padding('0.00000', 19) + r_padding('0.00000', 19) + r_padding('10000.00000', 19) + '\n'
    line3700 = l_padding('bsvg_comm', 33) + l_padding('1',
                                                      21) + l_padding('1', 27) + '\n'
    line3800 = r_padding('bsvg', 62) + r_padding('n', 12) + r_padding('0.00000', 17) + r_padding('0.00000', 17) + r_padding(
        '0.00000', 17) + r_padding('0.00000', 19) + r_padding('0.00000', 19) + r_padding('10000.00000', 19) + '\n'
    plnt_file.write(line100), plnt_file.write(line200), plnt_file.write(line300), plnt_file.write(line400), plnt_file.write(line500), plnt_file.write(line600), plnt_file.write(line700), plnt_file.write(line800), plnt_file.write(
        line900), plnt_file.write(line1000), plnt_file.write(line1100), plnt_file.write(line1200), plnt_file.write(line1300), plnt_file.write(line1400), plnt_file.write(line1500), plnt_file.write(line1600), plnt_file.write(line1700), plnt_file.write(line1800), plnt_file.write(line1900), plnt_file.write(line2000), plnt_file.write(line2100), plnt_file.write(line2200), plnt_file.write(line2300), plnt_file.write(line2400), plnt_file.write(line2500), plnt_file.write(line2600), plnt_file.write(line2700), plnt_file.write(line2800), plnt_file.write(line2900), plnt_file.write(line3000), plnt_file.write(line3100), plnt_file.write(line3200), plnt_file.write(line3300), plnt_file.write(line3400), plnt_file.write(line3500), plnt_file.write(line3600), plnt_file.write(line3700), plnt_file.write(line3800)
    plnt_file.close()
    os.remove('useless_data.hru')


# ============================================================================
# Run all models
# ============================================================================
print('\t{} model folder(s) found in {}'.format(len(data_models), MODELS_ROOT))
processed, skipped, failed = [], [], []
for datazone in data_models:
    try:
        process_model(datazone)
        processed.append(datazone)
    except SkipModel as e:
        print('\t> SKIPPED: {}'.format(e))
        skipped.append((datazone, str(e)))
    except Exception as e:
        print('\t> FAILED: {}: {}'.format(type(e).__name__, e))
        failed.append((datazone, '{}: {}'.format(type(e).__name__, e)))
    finally:
        os.chdir(MODELS_ROOT)   # release the model folder

print('\n' + '=' * 70)
print('SUMMARY')
print('=' * 70)
print('Processed ({}):'.format(len(processed)))
for m in processed:
    print('    {}'.format(m))
print('Skipped ({}):'.format(len(skipped)))
for m, why in skipped:
    print('    {:<45} {}'.format(m, why))
if failed:
    print('Failed ({}):'.format(len(failed)))
    for m, why in failed:
        print('    {:<45} {}'.format(m, why))
print('\t >finished')
if failed or skipped or len(processed) == 0:
    raise SystemExit(
        '4_prepare_mgt_files.py failed: processed={}, skipped={}, failed={}'.format(
            len(processed), len(skipped), len(failed)
        )
    )
