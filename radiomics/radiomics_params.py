import os
import csv
import glob
import radiomics
import SimpleITK as sitk
import six
import numpy as np
from scipy.ndimage import label, generate_binary_structure
import datetime
import psycopg2
import nibabel




def crop_to_size(img, target_size):
    current_size = img.GetSize()
    start = [0, 0, 0]  # we crop from the end, not the start
    size = list(target_size)
    if current_size != target_size:
        img = sitk.RegionOfInterest(img, size=size, index=start)
    return img


def get_studydata_tsv(file):
    line = []
    if os.path.exists(file):
        file = open(file)
        lines = file.readlines()
        for l in lines:
            if 'pet' in l or 'fdg' in l:
                line = l.split(',\t')
                break

    study_id = line[0].strip() if line else ''
    study_id = study_id.split('-')[1].replace('I', '.')
    study_date = line[1].strip() if line else ''
    std_descr = line[2].strip() if line else ''
    pat_weight = line[6].strip() if line else ''

    return [study_id, study_date, std_descr, pat_weight]


def get_studydata_csv(file, taj, date):
    with open(file) as f:
        csv_reader = csv.reader(f, delimiter=',')
        for row in csv_reader:
            if taj == row[3] and date == row[2]:
                return [row[0], row[1]]


def split_mask_regions(mask_img):
    cc = sitk.ConnectedComponent(mask_img)
    num_regions = int(sitk.GetArrayFromImage(cc).max())
    print(f"{num_regions} különálló régió található.")

    regions = []
    for i in range(1, num_regions + 1):
        region = sitk.Equal(cc, i)  # bináris maszk az adott régióra
        regions.append(region)

    return regions


def extract_overlapping_region(mask, reference_mask):
    """
    Visszaadja azt az egybefüggő régiót a mask-ból, amelyik
    legalább egy voxelnyi átfedésben van a reference_mask-al.
    """
    from skimage.measure import label

    # 1. Címkézzük a különálló régiókat
    labeled = label(mask)

    # 2. Megnézzük, milyen címkék találhatók a referencia maszk területén
    # A [reference_mask > 0] egy maszkolás, ami csak az átfedő voxeleket adja vissza
    overlapping_labels = set(labeled[reference_mask > 0])

    # A 0 a háttér, azt kivesszük, ha benne lenne
    overlapping_labels.discard(0)

    if not overlapping_labels:
        return np.zeros_like(mask, dtype=bool)

    # 3. Kiválasztjuk az első talált címkét
    # (Ha több régió is átfedne, itt dönthető el, melyik kell – jelenleg az elsőt vesszük)
    target_label = list(overlapping_labels)[0]

    return labeled == target_label


def calculateBinCount(pet, mask):
    #https://www.statology.org/sturges-rule/ 
    #ez itt a sturges szabaly a bin-ek optimalis szamanak kiszamolasara
    #print(len(v))
    #print(np.log2(len(v)))
    #print(np.ceil(np.log2(len(v))))
    v = pet[np.where(mask == 1)]
    bin_count = int(np.ceil(np.log2(len(v))) + 1)
    return bin_count


def save_to_db(data):
    try:
        connection = psycopg2.connect(user = "mirror",
                                      password = "spiegel",
                                      host = '193.6.150.83',
                                      database = "pet_lung")

        cursor = connection.cursor()

        query = "select id from studies where erad_study_id='" + data['erad_study_id'] + "'"
        cursor.execute(query)
        res = cursor.fetchall()

        if res: study_id = res[0][0]
        else:
            creation_time = str(datetime.datetime.now())
            query = "INSERT INTO studies (taj, esetszam, study_date, erad_study_id, pid, study_descr, lesion_count, created_at) " \
                    "VALUES ('" + data['taj'] + "','" + data['esetszam'] + "','" + data['study_date'] + "','" + data['erad_study_id'] + "','" + data['pid'] + "','" + data['study_descr'] + "'," + str(data['lesion_count']) + ",'" + creation_time + "') RETURNING id"

            cursor.execute(query)
            connection.commit()

            study_id = cursor.fetchone()[0]
            
        rad_data = {}
        rad_data['study_id'] = study_id
        rad_data['suvmax_x'] = data['suvmax_x']
        rad_data['suvmax_y'] = data['suvmax_y']
        rad_data['suvmax_z'] = data['suvmax_z']
        rad_data['score'] = "'"+data['score']+"'"
        rad_data['segmentation_method'] = "'"+data['segmentation_method']+"'"
        rad_data['radiomics_param'] = "'"+data['radiomics_param']+"'"
        rad_data['radiomics_param_value'] = data['radiomics_param_value']
        rad_data['created_at'] = "'" + str(datetime.datetime.now()) + "'"

        rad_params = {k: v for k, v in data.items() if 'firstorder' in k}    
        record = rad_data | rad_params
        values = [str(x) for x in record.values()]
        values = ['NULL' if 'nan' == x else x for x in values]
        query = "INSERT INTO firstorder_params (" + ", ".join(record.keys()) + ") VALUES (" + ", ".join(values) + ")"
        cursor.execute(query)
        connection.commit()

        rad_params = {k: v for k, v in data.items() if 'shape' in k}
        record = rad_data | rad_params
        values = [str(x) for x in record.values()]
        values = ['NULL' if 'nan' == x else x for x in values]
        query = "INSERT INTO shape_params (" + ", ".join(record.keys()) + ") VALUES (" + ", ".join(values) + ")"
        cursor.execute(query)
        connection.commit()

        rad_params = {k: v for k, v in data.items() if 'ngtdm' in k}
        record = rad_data | rad_params
        values = [str(x) for x in record.values()]
        values = ['NULL' if 'nan' == x else x for x in values]
        query = "INSERT INTO ngtdm_params (" + ", ".join(record.keys()) + ") VALUES (" + ", ".join(values) + ")"
        cursor.execute(query)
        connection.commit()

        rad_params = {k: v for k, v in data.items() if 'glrlm' in k}
        record = rad_data | rad_params
        values = [str(x) for x in record.values()]
        values = ['NULL' if 'nan' == x else x for x in values]
        query = "INSERT INTO glrlm_params (" + ", ".join(record.keys()) + ") VALUES (" + ", ".join(values) + ")"
        cursor.execute(query)
        connection.commit()

        rad_params = {k: v for k, v in data.items() if 'glszm' in k}
        record = rad_data | rad_params
        values = [str(x) for x in record.values()]
        values = ['NULL' if 'nan' == x else x for x in values]
        query = "INSERT INTO glszm_params (" + ", ".join(record.keys()) + ") VALUES (" + ", ".join(values) + ")"
        cursor.execute(query)
        connection.commit()

        rad_params = {k: v for k, v in data.items() if 'glcm' in k}
        record = rad_data | rad_params
        values = [str(x) for x in record.values()]
        values = ['NULL' if 'nan' == x else x for x in values]
        query = "INSERT INTO glcm_params (" + ", ".join(record.keys()) + ") VALUES (" + ", ".join(values) + ")"
        cursor.execute(query)
        connection.commit()

        rad_params = {k: v for k, v in data.items() if 'gldm' in k}
        record = rad_data | rad_params
        values = [str(x) for x in record.values()]
        values = ['NULL' if 'nan' == x else x for x in values]
        query = "INSERT INTO gldm_params (" + ", ".join(record.keys()) + ") VALUES (" + ", ".join(values) + ")"
        cursor.execute(query)
        connection.commit()

    except (Exception, psycopg2.Error) as error :
        print ("Error while connecting to PostgreSQL", error)
    finally:
        #closing database connection.
            if(connection):
                cursor.close()
                connection.close()
                print("PostgreSQL connection is closed")


def count_radiomics(image, mask, voxel_sizes, binwidth=0, bincnt=0):
    #print("Image type:", image.GetPixelIDTypeAsString())
    #print("Mask type:", mask.GetPixelIDTypeAsString())

    allFeatures = {}

    #voxel_size = image.GetSpacing()
    #dx = voxel_size[0]
    #dy = voxel_size[1]
    #dz = voxel_size[2]
    dx = voxel_sizes[0]
    dy = voxel_sizes[1]
    dz = voxel_sizes[2]

    mask_data = sitk.GetArrayFromImage(mask)
    #print(dx,dy,dz, np.count_nonzero(mask_data))
    vol = dx * dy * dz * float(np.count_nonzero(mask_data))
    allFeatures['firstorder_volume'] = round(vol, 4)

    if binwidth > 0: firstorderFeatures = radiomics.firstorder.RadiomicsFirstOrder(image, mask, binWidth=binwidth)
    else: firstorderFeatures = radiomics.firstorder.RadiomicsFirstOrder(image, mask, binCount=bincnt)   
    firstorderFeatures.enableAllFeatures()
    firstorderFeatures.execute()
    for (key,val) in six.iteritems(firstorderFeatures.featureValues):
        allFeatures['firstorder_' + key] = round(float(val), 4)
    
    if binwidth > 0: glrmFeatures = radiomics.glrlm.RadiomicsGLRLM(image, mask, binWidth=binwidth)
    else: glrmFeatures = radiomics.glrlm.RadiomicsGLRLM(image, mask, binCount=bincnt)   
    glrmFeatures.enableAllFeatures()
    glrmFeatures.execute()
    for (key,val) in six.iteritems(glrmFeatures.featureValues):
        allFeatures['glrlm_' + key] = round(float(val), 4)

    if binwidth > 0: shapeFeatures = radiomics.shape.RadiomicsShape(image, mask, binWidth=binwidth)
    else: shapeFeatures = radiomics.shape.RadiomicsShape(image, mask, binCount=bincnt)
    shapeFeatures.enableAllFeatures()
    c=shapeFeatures.getCompactness1FeatureValue()
    shapeFeatures.execute()
    for (key,val) in six.iteritems(shapeFeatures.featureValues):
        allFeatures['shape_' + key] = round(float(val), 4)
     
    if binwidth > 0: glszmFeatures = radiomics.glszm.RadiomicsGLSZM(image, mask, binWidth=binwidth)  
    else: glszmFeatures = radiomics.glszm.RadiomicsGLSZM(image, mask, binCount=bincnt)  
    glszmFeatures.enableAllFeatures()
    glszmFeatures.execute()
    for (key,val) in six.iteritems(glszmFeatures.featureValues):
        allFeatures['glszm_' + key] = round(float(val), 4)

    if binwidth > 0: glcmFeatures = radiomics.glcm.RadiomicsGLCM(image, mask, binWidth=binwidth)
    else: glcmFeatures = radiomics.glcm.RadiomicsGLCM(image, mask, binCount=bincnt)     
    glcmFeatures.enableAllFeatures()
    glcmFeatures.execute()
    for (key,val) in six.iteritems(glcmFeatures.featureValues):
        allFeatures['glcm_' + key] = round(float(val), 4)

    if binwidth > 0: gldmFeatures = radiomics.gldm.RadiomicsGLDM(image, mask, binWidth=binwidth)  
    else: gldmFeatures = radiomics.gldm.RadiomicsGLDM(image, mask, binCount=bincnt)     
    gldmFeatures.enableAllFeatures()
    gldmFeatures.execute()
    for (key,val) in six.iteritems(gldmFeatures.featureValues):
        allFeatures['gldm_' + key] = round(float(val), 4)

    if binwidth > 0: ngtdmFeatures = radiomics.ngtdm.RadiomicsNGTDM(image, mask, binWidth=binwidth)  
    else: ngtdmFeatures = radiomics.ngtdm.RadiomicsNGTDM(image, mask, binCount=bincnt)    
    ngtdmFeatures.enableAllFeatures()
    ngtdmFeatures.execute()
    for (key,val) in six.iteritems(ngtdmFeatures.featureValues):
        allFeatures['ngtdm_' + key] = round(float(val), 4)

    #print(allFeatures)
    return allFeatures

import json
def main(path, radiomics_mode, radiomics_value, method):
    radiomics_value = float(radiomics_value)
    studies = glob.glob(path+'/*')
    features_all_study = []
    for study in studies:

        '''dirname=study.split('/')[-1]
        tsvdata = get_studydata_tsv(study+'/sesions.tsv')
        study_id='ses-'+tsvdata[0]
        print('/mnt/raid6_dmis0/proj1/rawdata/'+dirname+'/'+study_id+'/PET/*ctac*.json')
        source=glob.glob('/mnt/raid6_dmis0/proj1/rawdata/'+dirname+'/'+study_id+'/PET/*ctac*.json')
        if not source: 
            print('no json')
            continue

        import shutil
        print(source[0], study)
        shutil.copy2(source[0], study)'''
        #print(study_id)
        #continue

        #taj = study[study.find('sub-')+4:]
        #taj = study[study.find('_ID_')+4:study.find('_ID_')+4+9]
        taj=study.split('sub-')[-1]

        print(study)
        petfile = glob.glob(study + '/ctac_pet_axi_cut.nii')
        if not petfile:
            print('!!!!!NO PET',study)
            continue
        image = sitk.ReadImage(study + '/ctac_pet_axi_cut.nii')

        maskfile = glob.glob(study+'/'+method+'_mask_axi_cut.nii')
        #if not maskfile: maskfile = glob.glob(study+'/NNUNET_532_f4*.nii')
        if not maskfile:
            print('nincs mask file',study)
            continue
        maskfile = maskfile[0]

        ref_mask_file = glob.glob(study+'/manual_mask_axi_cut.nii')
        #if not maskfile: maskfile = glob.glob(study+'/NNUNET_532_f4*.nii')
        if not ref_mask_file:
            print('nincs ref mask file',study)
            continue
        ref_mask_file = ref_mask_file[0]

        nnunet_model = maskfile.split('/')[-1].split('_')[:3]
        nnunet_model = '_'.join(nnunet_model)  

        mask = sitk.ReadImage(maskfile)
        ref_mask = sitk.ReadImage(ref_mask_file)

        #image = sitk.Cast(image, sitk.sitkUInt8)
        #mask = sitk.Cast(mask, sitk.sitkUInt8)
        #####
        '''tsvdata = get_studydata_tsv(study+'/sesions.tsv')
        weight = float(tsvdata[3])*1000
        json_file=glob.glob(study+'/*.json')[0]
        with open(json_file, 'r') as f:
            data = json.load(f)
        if "RadionuclideTotalDose" in data:
            dose_bq = data["RadionuclideTotalDose"]
        else:
            print('nincs RadionuclideTotalDose',study)
            continue
        val = weight/dose_bq
        print(weight,dose_bq,val)'''
        #####

        image_data = sitk.GetArrayFromImage(image)
        mask_data = sitk.GetArrayFromImage(mask)
        ref_mask_data = sitk.GetArrayFromImage(ref_mask)

        #image_data*=val
        #image_data = np.round(image_data, 4)

        print("PET SUV range:", np.min(image_data), "to", np.max(image_data))
        #continue

        if mask_data.shape[2] != image_data.shape[2]:
            print('ELTéRő Z MéRET',study)
            size1 = image.GetSize()
            size2 = mask.GetSize()
            # --- Find minimum size along each dimension ---
            min_size = tuple(min(s1, s2) for s1, s2 in zip(size1, size2))
            image = crop_to_size(image, min_size)
            mask = crop_to_size(mask, min_size)
            image_data = sitk.GetArrayFromImage(image)
            #image_data*=val
            #image_data = np.round(image_data, 4)
            mask_data = sitk.GetArrayFromImage(mask)


        structure26 = generate_binary_structure(3, 3)
        labeled, num_features = label(mask_data, structure=structure26)

        if radiomics_mode == 'bincount' and radiomics_value == 0:
            radiomics_value = calculateBinCount(image_data, mask_data)
        
        if num_features > 1:
            print('MORE MASKS',study, num_features)
            #mask_img_list = split_mask_regions(mask)
            #mask_img_list = [mask]
            m = extract_overlapping_region(mask_data, ref_mask_data)
            m = m.astype(np.uint8)
            m = sitk.GetImageFromArray(m)
            mask_img_list = [m]
        elif num_features == 0:
            print('üres mask', study)
            continue
        else: mask_img_list = [mask]
        
        result = []
        for mask in mask_img_list:
            mask_data = sitk.GetArrayFromImage(mask)
            masked_pet = np.where(mask_data > 0, image_data, -np.inf)
            max_coord = np.unravel_index(np.argmax(masked_pet), masked_pet.shape)
            img=nibabel.load(maskfile)
            voxel_sizes = img.header.get_zooms()
            #print(voxel_sizes)
            if radiomics_mode == 'bincount':
                sitkimage=sitk.GetImageFromArray(image_data)
                features = count_radiomics(sitkimage, mask, voxel_sizes, bincnt=radiomics_value)
            elif radiomics_mode == 'binwidth':
                sitkimage=sitk.GetImageFromArray(image_data)
                features = count_radiomics(sitkimage, mask, voxel_sizes, binwidth=radiomics_value)
            result.append([round(float(v), 4) for v in features.values()])

            #tsvdata = get_studydata_tsv(study+'/sesions.tsv')
            #csvdata = get_studydata_csv('/mnt/raid6_data/user/dszabo/petlesion/pet_classification_0010_esetszam_pid_date_taj.csv', taj, tsvdata[1])
            stddata = {}
            stddata['taj'] = taj
            #stddata['esetszam'] = csvdata[0]
            #stddata['study_date'] = tsvdata[1]
            #stddata['erad_study_id'] = tsvdata[0]
            #stddata['pid'] = csvdata[1]
            #stddata['study_descr'] = tsvdata[2]
            stddata['lesion_count'] = num_features
            #stddata['suvmax_x'] = mask_data.shape[2]-max_coord[2]
            #stddata['suvmax_y'] = max_coord[1]
            #stddata['suvmax_z'] = max_coord[0]
            #stddata['score'] = 'unscored'
            #stddata['segmentation_method'] = '2_modality_model' if nnunet_model == 'NNUNET_532_f4' else '3_modality_model'
            stddata['segmentation_method'] = method
            stddata['radiomics_param'] = radiomics_mode
            stddata['radiomics_param_value'] = radiomics_value
            stddata.update(features)
            features_all_study.append(stddata)
            #save_to_db(stddata)

        
        out = study + "/radiomics_" + nnunet_model + '_' + radiomics_mode + '_' + str(radiomics_value) + ".csv"
        outFile = open(out, 'w+')
        with outFile:
            writer = csv.writer(outFile, lineterminator='\n')
            writer.writerow(features.keys())

        for r in result:             
            outFile = open(out, 'a')
            with outFile:
                writer = csv.writer(outFile, lineterminator='\n')
                writer.writerow(r)

        #break
    #return
    #print('ALL STUDY',features_all_study)
    out='/mnt/raid6_dmis0/proj/petlesion/etc/radiomics_regi43.csv'

    outFile = open(out, 'a')
    with outFile:
        writer = csv.writer(outFile, lineterminator='\n')
        writer.writerow(stddata.keys())

    for features in features_all_study:             
        outFile = open(out, 'a')
        with outFile:
            writer = csv.writer(outFile, lineterminator='\n')
            lst=list(features.values())
            cleaned = [round(float(x), 4) if isinstance(x, np.ndarray) else x for x in lst]
            writer.writerow(cleaned)

if __name__ == "__main__":
    import sys
    if len(sys.argv) == 5:
        main(sys.argv[1], sys.argv[2], sys.argv[3], sys.argv[4])
    else: main(sys.argv[1], sys.argv[2], 0, sys.argv[4])
