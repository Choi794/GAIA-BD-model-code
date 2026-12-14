import os

input_file = 'E:/Purdue/Biodiversity paper/Posible datasets/ALL_GBIF_Occurrences/occurrence.txt'
output_dir = 'E:/Purdue/Biodiversity paper/Posible datasets/ALL_GBIF_Occurrences/split'

os.makedirs(output_dir, exist_ok=True)

n_file = 1
output_file = f'{output_dir}/{n_file}.txt'
cnt = 0
chunk = 10000000

with open(input_file, 'r', encoding='utf-8') as open_file:
    for line in open_file:
        new_file = open(output_file, 'a', encoding='utf-8')
        new_file.write(line)
        cnt += 1
        if cnt % chunk == 0:
            new_file.close()
            n_file += 1
            output_file = f'{output_dir}/{n_file}.txt'
            cnt = 0

print('end')
