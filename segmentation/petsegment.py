import os, sys
import numpy as np


scriptsrc = os.path.realpath(__file__)
scriptpath = os.path.dirname(scriptsrc)
sys.path.append(scriptpath)

from models import kmeans3d, gmm3d, fcm3d, active_contour, region_growing, random_walker
from scipy import ndimage

def union_two(mask1, mask2):
    resmask = np.zeros(mask1.shape)
    for x in range(resmask.shape[0]):
        for y in range(resmask.shape[1]):
            for z in range(resmask.shape[2]):
                if mask1[x, y, z] == 1 and mask2[x, y, z] == 1:
                    resmask[x, y, z] = 1
                elif mask1[x, y, z] == 1 or mask2[x, y, z] == 1:
                    resmask[x, y, z] = 0.5
    return resmask

def create_all_masks(pet_input, x, y, z):
    # K-means
    kn = 2
    kf = 1
    # Gaussian Mixture Model
    gn = 4
    gf = 1
    # Fuzzy C-means
    fn = 2
    ff = 1
    fm = 2
    fl = 0.5
    fnn = 1

    rs = 12

    methods_for_subpet = {"fcm", "gmm", "km", "rw"}
    pet_output = np.zeros(pet_input.shape)

    # Extraction ranges:
    x_idx_range = slice(x - rs, x + rs)
    y_idx_range = slice(y - rs, y + rs)
    z_idx_range = slice(z - rs, z + rs)

    subpet = np.asarray(pet_input[x_idx_range, y_idx_range, z_idx_range])
    from time import perf_counter
    results = []
    start_time = perf_counter()
    fcm = fcm3d(subpet, **{'n': int(fn), 'first': int(ff), 'm': float(fm), 'l': float(fl),'num_nei': int(fnn)})
    end_time = perf_counter()
    #print(end_time - start_time)
    results.append([fcm, "fcm"])
    start_time = perf_counter()
    gmm = gmm3d(subpet, **{'n': int(gn), 'first': int(gf)})
    end_time = perf_counter()
    #print(end_time - start_time)
    results.append([gmm, "gmm"])
    start_time = perf_counter()
    km = kmeans3d(subpet, **{'k': int(kn), 'first': int(kf)})
    end_time = perf_counter()
    #print(end_time - start_time)
    results.append([km, "km"])
    start_time = perf_counter()
    ac = active_contour(pet_input, x, y, z)
    end_time = perf_counter()
    #print(end_time - start_time)
    results.append([ac, "ac"])
    start_time = perf_counter()
    rg = region_growing(pet_input, x, y, z)
    end_time = perf_counter()
    #print(end_time - start_time)
    if rg is None or rg.size == 0: pass
    else: results.append([rg, "rg"])
    start_time = perf_counter()
    rw = random_walker(subpet, rs, rs, rs)
    end_time = perf_counter()
    #print(end_time - start_time)
    results.append([rw, "rw"])

    for r in results:
        if r[1] in methods_for_subpet:
            p = np.zeros(pet_output.shape)
            p[x_idx_range, y_idx_range, z_idx_range] = r[0]  # get_final_seg(segmented_image)
            r[0] = p

    for r in results:
        mask = r[0]
        #print('nr of 1',np.sum(mask > 0))
        #print(mask)
        if mask is None or mask.size == 0:
            print('none mask',r[1])
            continue
        mask = mask.astype(int)
        if mask.max() == 0: continue
        mask = ndimage.binary_fill_holes(mask)
        mask = mask.astype(int)
        # a legnagyobb maskot tartjuk meg, többit nullázzuk
        labeledData = ndimage.label(mask)[0]
        unique,counts = np.unique(labeledData,return_counts=True)
        counts = zip(unique, counts)
        counts = sorted(counts, key=lambda x: x[1], reverse=True)
        largest_label = counts[1][0]
        labeledData[labeledData != largest_label] = 0
        labeledData[labeledData == largest_label] = 1
        #mask = mask.astype(int)
        r[0] = labeledData

    

    cons_results = []
    #maj consensus: majority voting (tumor if half of the methods or more agree)
    segmented_image = np.zeros(results[0][0].shape)
    for r in results:
        segmented_image += r[0]
    for i in range(round(len(results)/2), len(results)+1):
        res = np.zeros(segmented_image.shape)
        res = (segmented_image >= i).astype(int)
        cons_results.append([res, "maj_"+str(len(results))+"_"+str(i)])

    results += cons_results

    return results

    rg = [v[0] for v in results if "rg" == v[1]][0]
    fcm = [v[0] for v in results if "fcm" == v[1]][0]
    ut = union_two(rg, fcm)
    bin_mask = np.zeros(ut.shape)
    bin_mask[ut > 0] = 1
    results.append([ut, "ut", bin_mask])


    for result in results:
        '''if result[1] == "ut":
            result[2] = cut_slices(result[2])
            m = result[0]
            m[result[2] == 0] = 0
            result[0] = m
        else: result[0] = cut_slices(result[0])'''

        if result[1] == "ut":
            result[2] = filter_mask(result[2])
            m = result[0]
            m[result[2] == 0] = 0
            result[0] = m
        else: result[0] = filter_mask(result[0])

    #return results


def create_union_two_mask(pet_input, x, y, z):
    fn = 2
    ff = 1
    fm = 2
    fl = 0.5
    fnn = 1
    rs = 12
    x_idx_range = slice(x - rs, x + rs)
    y_idx_range = slice(y - rs, y + rs)
    z_idx_range = slice(z - rs, z + rs)
    subpet = np.asarray(pet_input[x_idx_range, y_idx_range, z_idx_range])

    fcm = fcm3d(subpet, **{'n': int(fn), 'first': int(ff), 'm': float(fm), 'l': float(fl),
        'num_nei': int(fnn)})

    fcm_whole = np.zeros(pet_input.shape)
    fcm_whole[x_idx_range, y_idx_range, z_idx_range] = fcm  # get_final_seg(segmented_image)

    rg = region_growing(pet_input, x, y, z)
    rg = ndimage.binary_fill_holes(rg)
    rg = rg.astype(int)

    # a legnagyobb maskot tartjuk meg, többit nullázzuk
    labeledData = ndimage.label(fcm_whole)[0]
    unique,counts = np.unique(labeledData,return_counts=True)
    counts = zip(unique, counts)
    counts = sorted(counts, key=lambda x: x[1], reverse=True)
    largest_label = counts[1][0]
    labeledData[labeledData != largest_label] = 0
    labeledData[labeledData == largest_label] = 1
    fcm_whole = labeledData

    labeledData = ndimage.label(rg)[0]
    unique,counts = np.unique(labeledData,return_counts=True)
    counts = zip(unique, counts)
    counts = sorted(counts, key=lambda x: x[1], reverse=True)
    if len(counts) > 1:
        largest_label = counts[1][0]
        labeledData[labeledData != largest_label] = 0
        labeledData[labeledData == largest_label] = 1
        rg = labeledData


    ut = union_two(rg, fcm_whole)
    bin_mask = np.zeros(ut.shape)
    bin_mask[ut > 0] = 1


    #bin_mask = cut_slices(bin_mask)
    bin_mask = filter_mask(bin_mask)
    ut[bin_mask == 0] = 0


    return ut, bin_mask


def filter_mask(mask):
    from scipy.ndimage.morphology import binary_opening, binary_closing
    out = binary_opening(mask, iterations=4)
    out = binary_closing(out, iterations=4)
    bin_mask = np.zeros(out.shape)
    bin_mask[out > 0] = 1
    return bin_mask


def cut_slices(mask):
    min_z = 0
    max_z = 0
    for i in range(mask.shape[2]):
        if 1 in mask[:,:,i]:
            min_z = i
            break

    for i in range(mask.shape[2]-1, 0, -1):
        if 1 in mask[:,:,i]:
            max_z = i
            break

    #c = int(((max_z - min_z)+1)/20)
    mask[:, :, :min_z+1] = 0
    mask[:, :, max_z:] = 0

    return mask


def get_lesion_seedpoints(data, z1, z2, th = 3):
    sub_data = data[:,:,z1:z2]
    sub_data[sub_data <= th] = 0
    sub_data[sub_data > th] = 1

    lesions = np.zeros(data.shape)
    lesions[:,:,z1:z2] = sub_data

    lbl = ndimage.label(lesions)
    num_of_lesions = lbl[1]
    centers = ndimage.center_of_mass(lesions, lbl[0], range(1, num_of_lesions+1))
    centers = list(map(lambda c: [int(c[0]), int(c[1]), int(c[2])], centers))

    return lesions, centers
