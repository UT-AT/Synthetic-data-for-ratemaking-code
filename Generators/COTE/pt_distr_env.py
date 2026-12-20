# =============================================================================
# File    : pt_distr_env.py
# Group   : 02 Generators | COTE_MC_WGAN_GP | HPC helper
# Purpose : Sets the PyTorch distributed-training environment variables
#           (MASTER_ADDR, MASTER_PORT, WORLD_SIZE, RANK, LOCAL_RANK) from the
#           Slurm job variables. Not used by the trainer scripts for the paper.
# =============================================================================

import os
import hostlist


# Reads the Slurm variables and exposes the distributed-training settings.
class DistributedEnviron():
    def __init__(self):
        self._setup_distr_env()
        self.master_addr = os.environ['MASTER_ADDR']
        self.master_port = os.environ['MASTER_PORT']
        self.world_size = int(os.environ['WORLD_SIZE'])
        self.rank = int(os.environ['RANK'])
        self.local_rank = int(os.environ['LOCAL_RANK'])

    def _setup_distr_env(self):
        hostnames = hostlist.expand_hostlist(os.environ['SLURM_JOB_NODELIST'])
        os.environ['MASTER_ADDR'] = hostnames[0]
        os.environ['MASTER_PORT'] = '39591'
        os.environ['WORLD_SIZE'] = os.environ['SLURM_NTASKS']
        os.environ['RANK'] = os.environ['SLURM_PROCID']
        os.environ['LOCAL_RANK'] = os.environ['SLURM_LOCALID']


if __name__ == '__main__':
    distr_env = DistributedEnviron()
    print('master addr :', distr_env.master_addr)
    print('master port :', distr_env.master_port)
    print('world size  :', distr_env.world_size)
    print('rank        :', distr_env.rank)
    print('local rank  :', distr_env.local_rank)