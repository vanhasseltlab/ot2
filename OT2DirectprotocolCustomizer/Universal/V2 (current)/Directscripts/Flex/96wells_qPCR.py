#IMPORTS---------
import csv
import os
import numpy as np
from math import pi
from opentrons import protocol_api, types

#ADDITIONAL FUNCTIONS--------
def ReadCSV_input(file_name):
    content_list = np.empty(10)
    with open(file_name, 'r') as file:
        cmdCSV = csv.reader(file, delimiter=',')
        for cmdRow in cmdCSV:
            content_list = np.vstack([content_list, cmdRow])

    #Find starting point of amount list and command list
    indices = []
    for a in range(len(content_list)):
        if(">" in content_list[a][0]):
            indices.append(a)

    #separate command input info
    solution_list = []
    for a in content_list[indices[0]+1:indices[1]]:
        solution_list.append(a[0:3])

    command_list = content_list[indices[1]+1:indices[2]]

    deck_map = []
    for a in content_list[indices[2]+1:len(content_list)]:
        deck_map.append(a[0:2])

    return(solution_list, command_list, deck_map)

def translate_labwareLibrary(string_identifier, brand, filteredtip):
    if("384" in string_identifier):
        #labware_name = "greiner_384_wellplate_115ul"
        labware_name = "corning_384_wellplate_112ul_flat"
        return labware_name

    elif("48" in string_identifier):
        if(brand == 'Sarstedt'):
            labware_name = "sarstedt_48_wellplate_1270ul"
            return labware_name
        else:
            labware_name = "greinerbioone677102_48_wellplate_1000ul"
            return labware_name
            #labware_name = "corning_48_wellplate_1.6ml_flat"

    elif("96" in string_identifier):
        if("dilution" in string_identifier or "deep" in string_identifier):
            #labware_name = "custom_96_deep_well_2000ul"
            labware_name = "nest_96_wellplate_2ml_deep"
            return labware_name
        else:
            #labware_name = "nest_96_wellplate_100ul_pcr_full_skirt"
            labware_name = "appliedbiosystems_96_wellplate_100ul"
            return labware_name

    elif("Tiprack" in string_identifier or "p5" in string_identifier or "p1" in string_identifier):
        if("1000" in string_identifier) and (filteredtip != 'both' and filteredtip != 'p1000'):
            labware_name = "opentrons_flex_96_tiprack_1000ul"
            return labware_name
        elif("1000" in string_identifier) and (filteredtip == 'both' or filteredtip == 'p1000'):
            labware_name = "opentrons_flex_96_filtertiprack_1000ul"
            return labware_name
        elif ("50" in string_identifier) and (filteredtip == 'both' or filteredtip == 'p50'):
            labware_name = "opentrons_flex_96_filtertiprack_50ul"
            return labware_name
        else:
            labware_name = "opentrons_flex_96_tiprack_50ul"
            return labware_name

    elif("solvent" in string_identifier):
        labware_name = "opentrons_6_tuberack_falcon_50ml_conical"
        return labware_name

    elif("alcon" in string_identifier):
        if("15" in string_identifier):
            labware_name = "opentrons_15_tuberack_falcon_15ml_conical"
            return labware_name
        else:
            labware_name = "opentrons_6_tuberack_falcon_50ml_conical"
            return labware_name
    else:
        labware_name = "opentrons_24_tuberack_eppendorf_1.5ml_safelock_snapcap"

    return labware_name

def get_LabwareCaller(deck_num):
    caller_id = "labware_"+str(int(deck_num))
    return caller_id

def cal_transferSpeed(min_trans_amt):
    if(min_trans_amt < 300):
        trans_speed = min(min_trans_amt / 2, 50) # upper limit of 50 ul/s
    else:
        trans_speed = min(min_trans_amt / 1.5, 150) # upper limit of 250 ul/s for higher volume transfers
    return(trans_speed)

def get_vol(amt_list, deck_name, slot_name):
    for item in amt_list:
        if str(item[0]) == str(deck_name) and item[1] == slot_name:
            return float(item[2])
    return 0

def mix_no_air(pipette, reps, volume, location):
    # mix without push-out: Flex pushes extra air out after the last dispense of a mix
    # (p50: 2 uL, p1000 with 1000 uL tip: 20 uL). Under the liquid that is a bubble.
    for _ in range(reps):
        pipette.aspirate(volume, location)
        pipette.dispense(volume, location, push_out=0)

def blow_out_target(protocol, pipette, labware, well_name):
    # blow-out depends on target: tubes gently high in the tube, plates as before
    lw_name = str(labware)
    well = labware.wells_by_name()[well_name]
    if "Tube Rack" in lw_name:
        protocol.delay(seconds=1)              # let viscous liquid drain from the tip first
        pipette.flow_rate.blow_out = 75
        pipette.blow_out(well.top(-2))         # 2 mm below the rim, far above the liquid
    elif "384" in lw_name:
        pipette.flow_rate.blow_out = 100
        pipette.blow_out()
    else:
        pipette.flow_rate.blow_out = 250
        pipette.blow_out()

def cal_aspH(ware_name, transfer_v, deck_name, slot_name, amt_list):

     # A | Get array index
    locationID = []
    for item in amt_list:
        locationID.append(str(item[0])+"_"+item[1])

    # B | Get initial source volume
    location_index = locationID.index((str(deck_name)+"_"+slot_name))
    remaining_v = float(amt_list[location_index][2])

    # C | Calculate source volume after transfer
    rem_v = remaining_v - transfer_v

    # D | Calculate required tip height
    # IF deep well plate : assume tubular
    if("eep" in ware_name):
        h_tip = rem_v / pi / ((7.82/2)**2) - 5 # 5 mm stab
        h_tip = max(h_tip, 2) # min. 2 mm hover

    # IF other tubes: assume tubular with conical end
    #get dimensions
    else:
        if("50" in ware_name):
            h_bot = 15.88 #mm
            r = 28.14/2 #mm
            minH = 2 #mm
            stab = 7 #mm
        elif("15" in ware_name):
            h_bot = 23.36 #mm
            r = 15.62/2 #mm
            minH = 5 #mm
            stab = 5 #mm
        elif("1.5" in ware_name):
            #Eppendorf: fixed 3 mm above the bottom (2 mm was too close to the cone wall -> air)
            return 3
            r = 8.7/2 #mm
            minH = 2
            stab = 5 #mm

        #calculate required height
        Vmax_bot = pi*r**2*h_bot/3 #volume of bottom cone

        if(rem_v > Vmax_bot):
            if(rem_v > (Vmax_bot + 50) and ("1.5" in ware_name)):
                h_tip = 1.5 # hard-code location for eppendorfs
            else:
                h_tip = h_bot + (rem_v - Vmax_bot)/(pi*r**2)
        else:
            if("1.5" in ware_name):
                h_tip = 2 # hard-code location for eppendorfs
            else:
                h_tip = ((3*rem_v*h_bot**2)/(pi*r**2))**(1/3)

        #add stab distance; place minimum height into place
        h_tip = max(h_tip-stab, minH)

    return(h_tip)

def cal_dspH(ware_name, transfer_v, deck_name, slot_name, amt_list):
     # A | Get array index
    locationID = []
    for item in amt_list:
        locationID.append(str(item[0])+"_"+item[1])

    # B | Get initial source volume
    try:
        location_index = locationID.index((str(deck_name)+"_"+slot_name))
        remaining_v = float(amt_list[location_index][2])
    except:
        #if location not yet in the list
        remaining_v = 0

    # C | Calculate target volume after transfer
    rem_v = remaining_v + transfer_v

    # D | Calculate required tip height
    # IF deep well plate : assume tubular
    if("eep" in ware_name):
        h_tip = rem_v / pi / ((7.82/2)**2) + 2 # 2 mm hover
        h_tip = max(h_tip, 3)

    # IF 96 or 384-well plate
    elif("96" in ware_name):
        h_tip = 10 # fixed hover at 10 mm

    elif("384" in ware_name):
        h_tip = 6 # fixed hover at 6 mm

    elif("48" in ware_name):
        h_tip = 8 # fixed hover at 8 mm

    # IF other tubes: assume tubular with conical end
    # get dimensions
    else:
        if("50" in ware_name):
            h_bot = 15.88 #mm
            r = 28.14/2 #mm
            minH = 10 #mm
            hover = 7 #mm
        elif("15" in ware_name):
            h_bot = 23.36 #mm
            r = 15.62/2 #mm
            minH = 10 #mm
            hover = 5 #mm
        elif("1.5" in ware_name):
            #Tube Dimensions - Eppendorf
            h_bot = 37.8-20 #mm
            r = 8.7/2 #mm
            minH = 10
            hover = 3 #mm

        #calculate required height
        Vmax_bot = pi*r**2*h_bot/3 #volume of bottom cone

        if(rem_v>Vmax_bot):
            h_tip = h_bot + (rem_v - Vmax_bot)/(pi*r**2)
        else:
            h_tip = ((3*rem_v*h_bot**2)/(pi*r**2))**(1/3)

        #add stab distance; place minimum height into place
        h_tip = max(h_tip+hover, minH)

    return(h_tip)

def update_amtList(amt_list, deck_name, slot_name, trans_amt, current_operation):
    # A | Get array index
    locationID = []
    for item in amt_list:
        locationID.append(str(item[0])+"_"+item[1])

    # B | Modify target
    if current_operation == "dispense":
        # update for dispense
        try:
            #if location ID already available in the amount list
            location_index = locationID.index((str(deck_name)+"_"+slot_name))
            amt_list[location_index][2] = float(amt_list[location_index][2]) + trans_amt
        except:
            #if slot is newly filled
            amt_list.append([str(deck_name), slot_name, trans_amt])
    else:
        # update for aspirate
        location_index = locationID.index((str(deck_name)+"_"+slot_name))
        amt_list[location_index][2] = float(amt_list[location_index][2]) - trans_amt

    return amt_list


def add_parameters(parameters):
    parameters.add_int(
        variable_name = "stip_p50",
        display_name = "Starting tip P50",
        description = "Starting location of the first p50 tip",
        default=1,
        minimum=1,
        maximum=96)
    parameters.add_int(
        variable_name = "stip_p1000",
        display_name = "Starting tip P1000",
        description = "Starting location of the first p1000 tip",
        default=1,
        minimum=1,
        maximum=96
        )


############# MAIN #############
def run(protocol: protocol_api.ProtocolContext):
    #global cmdList, deckMap, amtList
    try:
        if(pc =="Jorn" or pc =="jorn"):
            sim = "1"
            os.chdir("C://Users//jornb//Documents//GitHub//ot2//Execution code for OT2//Incubator//Test User inputs" )
        elif(pc == "Sebastian" or pc== "sebastian"):
            sim = "1"
            os.chdir("C:\\Users\\Sebastian\\Desktop\\MSc Leiden 2nd Year\\##LabAst Works\\ot2\\DownstreamProcessors")
        else:
            sim = "0"
            os.chdir(os.path.expanduser("~") + '//Desktop//User input (for direct)')
    except:
        sim = "0"
        os.chdir('/var/lib/jupyter/notebooks/UserInputs')

    amtList, cmdList, deckMap = ReadCSV_input(fileName)
    ############ LOAD LABWARES ############
    tipLocs_50 = []
    tipLocs_1000 = []
    labwareCaller = {}
    for i in range(12):
        #perform only if name not null
        if(deckMap[i][1]!="" and deckMap[i][1]!="trash" and deckMap[i][1]!= "{empty}"):
            #find labware name
            current_labware_name = translate_labwareLibrary(deckMap[i][1], brand, filteredtip)
            caller_id = 'labware_' + str(i+1)
            labwareCaller[caller_id] = protocol.load_labware(current_labware_name, i+1)
            if("tiprack" in current_labware_name):
                if("1000" in current_labware_name):
                    tipLocs_1000.append(labwareCaller[caller_id])
                else:
                    tipLocs_50.append(labwareCaller[caller_id])


    #load pipettes
        #P50 single-channel
    right_pipette = protocol.load_instrument('flex_1channel_50', 'right', tip_racks=tipLocs_50)
        #p1000 single-channel
    left_pipette = protocol.load_instrument('flex_1channel_1000', 'left', tip_racks=tipLocs_1000)

        #combine
    pipette_caller = {"p1000" : left_pipette, "p50" : right_pipette}
    trash = protocol.load_trash_bin(location = 'A3')

    ############### INITIATE TIP COUNTER ############
    if sim == "1":
        tip_counter = [0, 0] # p50, p1000
    else:
        p50tipcounter = protocol.params.stip_p50 - 1
        p1000tipcounter = protocol.params.stip_p1000 - 1
        tip_counter = [p50tipcounter, p1000tipcounter] # p50, p1000

    current_tip = 0

    ############### EXECUTE ###############
    #parse address and amount
    from_deck = [current_line[0] for current_line in cmdList]
    from_slot = [current_line[1] for current_line in cmdList]
    to_deck = [current_line[2] for current_line in cmdList]
    to_slot = [current_line[3] for current_line in cmdList]
    transfer_amount = [current_line[4] for current_line in cmdList]
    mix = [current_line[5] for current_line in cmdList]
    tip_n = [current_line[6] for current_line in cmdList]
    comment = [current_line[9] for current_line in cmdList]
    #pipette = [current_line[8] for current_line in cmdList]

    #starting tip location
    if sim != "1":
        right_pipette.starting_tip = tipLocs_50[0].wells()[p50tipcounter]
        left_pipette.starting_tip = tipLocs_1000[0].wells()[p1000tipcounter]

    #perform operation per-aspirate group
    aspirate_groups = [int(current_line[7]) for current_line in cmdList]
    aspirate_groups2 = []
    for x in aspirate_groups:
        if x not in aspirate_groups2:
            aspirate_groups2.append(x)

    for i in range(len(aspirate_groups2)):
        print("----- Iteration" + str(i+1) + "-----")
        #get current aspirate groupb
        asp_group = aspirate_groups2[i]
        if i != len(aspirate_groups2)-1:
            nex_asp_group = aspirate_groups2[i+1]

        # A | get address
        current_set = [i for i, j in enumerate(aspirate_groups) if int(j) == asp_group]

        # mix-id per aspirate group: 0 = no mix, 1 = p50 mixes itself, 2 = p1000 mixes tube first
        mixid = str(mix[current_set[0]]).strip()

        next_set = [i for i, j in enumerate(aspirate_groups) if j == nex_asp_group]

        c_source_deck = from_deck[current_set[0]]
        c_source_slot = from_slot[current_set[0]]

        c_target_deck = [to_deck[i] for i in current_set]
        c_target_slot = [to_slot[i] for i in current_set]

        #old pipet selection based on a column
        #c_pipette = pipette_caller[pipette[current_set[0]]]
        c_amt = [transfer_amount[i] for i in current_set]



        # B | separate liquid transfer operations
        if(len(c_target_slot)==1):
            if(len(str(c_target_slot[0]).split(", "))==1):
                operation = 1 #single dispence
            else:
                operation = 2 #One to many
                coper_target_slot = str(c_target_slot[0]).split(", ")
                c_amt = [c_amt[0] for a in coper_target_slot]

        else:
            operation = 3 #same as 2 but if multiple asp groups are different lines


        #pipet selection based on volume - 04122024
        if (sum([float(a) for a in c_amt]) > 50):
            c_pipette = pipette_caller['p1000']
        else:
            c_pipette = pipette_caller['p50']


        c_mix = float(mix[current_set[0]])

        if(c_pipette is pipette_caller['p50'] and mixid != '0'):
            c_mix = min(float(c_amt[0])/1.25, 50)
            print("mixid: " + mixid)
        elif(c_pipette is pipette_caller['p1000'] and mixid != '0'):
            c_mix = min(float(c_amt[0])/3, 800)
        else:
            c_mix = 0

        c_tip_n = tip_n[current_set[0]]
        tip_next = tip_n[next_set[0]]

        # C | tip pick up/no decision
        if(int(c_tip_n) != int(current_tip)):
            #check tip availability
            if(c_pipette is pipette_caller['p50']):
                if(tip_counter[0] >= 96):
                    protocol.pause('Change P50 tip rack!')
                    c_pipette.reset_tipracks()
                    tip_counter[0] = 0
                tip_counter[0] = tip_counter[0] + 1

            else:
                if(tip_counter[1] >= 96):
                    protocol.pause('Change P1000 tip rack!')
                    c_pipette.reset_tipracks()
                    tip_counter[1] = 0
                tip_counter[1] = tip_counter[1] + 1

            c_pipette.pick_up_tip()
            current_tip = int(c_tip_n)


        # D | Main Transfer operation
        if(operation==1):
            #    setup multiple transfers when needed
            transferV = float(c_amt[0])
            if("right mount" in str(c_pipette)):
                max_trans = 50
            else:
                max_trans = 1000

            while(transferV>0):
                if(transferV < max_trans):
                    # case 1: volume well within max. amount
                    current_transfer = transferV
                    transferV = 0
                elif(transferV < 2*max_trans):
                    # case 2: volume exceed max. amount; but below 2x max. amount
                    current_transfer = transferV / 2
                    transferV = transferV/2
                else:
                    # case 3: volume exceeded twice max. amount
                    current_transfer = max_trans
                    transferV = transferV - max_trans

                # calculate tip aspirate/dispense height
                current_aspH = cal_aspH(str(labwareCaller[get_LabwareCaller(c_source_deck)]),
                                        current_transfer, c_source_deck, c_source_slot, amtList)
                current_dspH = cal_dspH(str(labwareCaller[get_LabwareCaller(c_target_deck[0])]),
                                        current_transfer, c_target_deck[0], c_target_slot[0], amtList)

                # adjust aspirate/dispense speed
                current_aspSpeed = cal_transferSpeed(current_transfer)
                c_pipette.flow_rate.aspirate=current_aspSpeed

                # adjust dispense speed for 384 well plate
                if("384" not in str(labwareCaller[get_LabwareCaller(c_target_deck[0])])):
                    c_pipette.flow_rate.dispense=max(current_aspSpeed/2, 50) # max. 75 dispense speed for common labwares
                else:
                    c_pipette.flow_rate.dispense=max(current_aspSpeed/2, 25) #half speed for 384 well-plate; min. of 25

                # perform liquid transfer
                src_loc = labwareCaller[get_LabwareCaller(c_source_deck)].wells_by_name()[c_source_slot].bottom(current_aspH)
                dst_loc = labwareCaller[get_LabwareCaller(c_target_deck[0])].wells_by_name()[c_target_slot[0]].bottom(current_dspH)
                if(c_mix > 0):
                    mix_no_air(c_pipette, 3, c_mix, src_loc)     # replaces mix_before (that one pushes air out at the end)
                c_pipette.transfer(current_transfer, src_loc, dst_loc, new_tip='never')

	        	# touch tip only if target is a deep-well plate
                if(touch_tips == 'Yes' and "1000" not in str(c_pipette) and current_transfer < 10):
                    if("384" not in str(labwareCaller[get_LabwareCaller(c_target_deck[0])])):
                        c_pipette.touch_tip(labwareCaller[get_LabwareCaller(c_target_deck[0])].wells_by_name()[c_target_slot[0]], radius=0.9, speed = 13)
                    else:
                        c_pipette.touch_tip(labwareCaller[get_LabwareCaller(c_target_deck[0])].wells_by_name()[c_target_slot[0]],
                                            radius=0.45, speed=13)

                blow_out_target(protocol, c_pipette, labwareCaller[get_LabwareCaller(c_target_deck[0])], c_target_slot[0])
                # update amount list
                amtList = update_amtList(amtList, c_source_deck, c_source_slot, current_transfer, "aspirate")
                amtList = update_amtList(amtList, c_target_deck[0], c_target_slot[0], current_transfer, "dispense")

        else:
            # Operation 2 and 3 : one to many; manual
            #adjusting for removal of automatic dispensing option
            if(operation == 2):
                c_target_slot = str(c_target_slot[0]).split(", ")
                if(len(c_amt)==1):
                    c_amt = [c_amt[0] for a in c_target_slot]
                    c_target_deck = [c_target_deck[0] for a in c_target_slot]
            
            src = labwareCaller[get_LabwareCaller(c_source_deck)].wells_by_name()[c_source_slot]
            total_v = sum([float(a) for a in c_amt])
            
            # extra volume: aspirate a bit more, return it to the source afterwards
            if(c_pipette is pipette_caller['p50']):
                excess = min(5, 50 - total_v)          # never more than the tip can hold
            else:
                excess = min(20, 1000 - total_v)
            src_vol = get_vol(amtList, c_source_deck, c_source_slot)
            if(src_vol - total_v - excess < 50 or excess < 1):
                excess = 0                             # never pull a tube (nearly) empty -> no air
            asp_v = total_v + excess
            
            # calculate tip aspirate height
            current_aspH = cal_aspH(str(labwareCaller[get_LabwareCaller(c_source_deck)]), 
                                    asp_v, c_source_deck, c_source_slot, amtList)
            
            # adjust aspirate speed
            c_pipette.flow_rate.aspirate=cal_transferSpeed(asp_v)
            
            # aspirate
            if(mixid == '1'):
                mix_no_air(c_pipette, 4, total_v, src.bottom(current_aspH))
                c_pipette.aspirate(asp_v, src.bottom(current_aspH))
            elif mixid == '2':
                tube_vol = get_vol(amtList, c_source_deck, c_source_slot)   # volume BEFORE aspiration
                mix_vol = min(0.5 * tube_vol, 200)                          # never more than half the tube
                if mix_vol < 20:
                    mix_vol = 20                                            # guard: mix(..., 0) would use the full tip volume
                mixer = pipette_caller['p1000']
                mixer.flow_rate.aspirate = 50
                mixer.flow_rate.dispense = 50
                if(tip_counter[1] >= 96):
                    protocol.pause('Change P1000 tip rack!')
                    mixer.reset_tipracks()
                    tip_counter[1] = 0
                mixer.pick_up_tip()
                tip_counter[1] += 1
                mix_no_air(mixer, 5, mix_vol, src.bottom(4))   # 4 mm: away from the cone wall, still well below the surface
                protocol.delay(seconds=1)
                mixer.move_to(src.top(-2), speed=20)      # pull out slowly, no blow-out
                mixer.drop_tip()
                protocol.delay(seconds=3)                 # let the liquid settle before the p50 goes in
                c_pipette.aspirate(asp_v, src.bottom(current_aspH))
            else:
                c_pipette.aspirate(asp_v, src.bottom(current_aspH))
                print("Nope no mix")
            
            # update source amount list (excess comes back, so only the dispensed volume leaves)
            amtList = update_amtList(amtList, c_source_deck, c_source_slot, total_v, 'aspirate')
            
           
            # dispense
            for j in range(len(c_target_deck)):
                #adjust dispense speed
                # adjust dispense speed for 384 well plate
                if("384" not in str(labwareCaller[get_LabwareCaller(c_target_deck[0])])):
                    c_pipette.flow_rate.dispense=max(cal_transferSpeed(float(c_amt[j])), 25) # lower limit of 25 for common labwares
                else:
                    c_pipette.flow_rate.dispense=max(cal_transferSpeed(float(c_amt[j]))/2, 25) # half-speed; min dispense speed of 25 for 384-well plate
              
                #dispense
                current_dspH = cal_dspH(str(labwareCaller[get_LabwareCaller(int(c_target_deck[j]))]), 
                                        float(c_amt[j]), c_target_deck[j], c_target_slot[j], amtList)
                # transfer amount
                c_pipette.dispense(float(c_amt[j]),
                                   labwareCaller[get_LabwareCaller(int(c_target_deck[j]))].wells_by_name()[c_target_slot[j]].bottom(current_dspH))
                
                # touch tip
                if(touch_tips == 'Yes'):
                    if(j < (len(c_target_deck)-1)):
                        if("384" not in str(labwareCaller[get_LabwareCaller(c_target_deck[-1])]) and "96" not in str(labwareCaller[get_LabwareCaller(c_target_deck[-1])])):
                            print("nope")
                        elif("96" in str(labwareCaller[get_LabwareCaller(c_target_deck[-1])]) and "384" not in str(labwareCaller[get_LabwareCaller(c_target_deck[-1])])):
                            c_pipette.touch_tip(labwareCaller[get_LabwareCaller(c_target_deck[-1])].wells_by_name()[c_target_slot[j]], radius=0.9, speed = 13, v_offset=-5)
                        else:
                            c_pipette.touch_tip(labwareCaller[get_LabwareCaller(c_target_deck[-1])].wells_by_name()[c_target_slot[j]], radius=0.45, speed=13)
                          
                #   update target amount list
                amtList = update_amtList(amtList, c_target_deck[j], c_target_slot[j], float(c_amt[j]), 'dispense')
            
            
            if(touch_tips == 'Yes'):
                #touch tip
                if("384" not in str(labwareCaller[get_LabwareCaller(c_target_deck[-1])]) and "96" not in str(labwareCaller[get_LabwareCaller(c_target_deck[-1])])):
                    print("nope")
                elif("96" in str(labwareCaller[get_LabwareCaller(c_target_deck[-1])]) and "384" not in str(labwareCaller[get_LabwareCaller(c_target_deck[-1])])):
                    c_pipette.touch_tip(labwareCaller[get_LabwareCaller(c_target_deck[-1])].wells_by_name()[c_target_slot[-1]], radius=0.9, speed = 13, v_offset=-5)
                else:
                    c_pipette.touch_tip(labwareCaller[get_LabwareCaller(c_target_deck[-1])].wells_by_name()[c_target_slot[-1]],
                                            radius=0.5, speed=13)
            
            #what to do with the rest in the tip
            if(excess > 0):
                if("sample" in str(comment[current_set[0]]).lower()):
                    # sample tip has been in the plate -> do not return to the sample tube
                    c_pipette.flow_rate.blow_out = 250
                    c_pipette.blow_out(trash)
                    amtList = update_amtList(amtList, c_source_deck, c_source_slot, excess, 'aspirate')
                else:
                    # return the excess into the liquid of the source tube, then gentle blow-out high in the tube
                    c_pipette.flow_rate.dispense = 25
                    c_pipette.dispense(location=src.bottom(current_aspH), push_out=0)   # no air into the tube
                    blow_out_target(protocol, c_pipette, labwareCaller[get_LabwareCaller(c_source_deck)], c_source_slot)
            else:
                #   no excess: blow out at last target (old behaviour)
                blow_out_target(protocol, c_pipette, labwareCaller[get_LabwareCaller(c_target_deck[-1])], c_target_slot[-1])
            
        if(int(tip_next) != int(current_tip) or (i == len(aspirate_groups2)-1)):
            c_pipette.drop_tip()