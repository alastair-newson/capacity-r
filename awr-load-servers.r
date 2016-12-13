# Set vodafone host details / database server

# Assumption until told is HP DL servers - use num_cpus as a host key and spec result as a convenient model key 

hostlist$server[hostlist$num_cpus==64]<-as.character(serverCapacities$server_name[serverCapacities$server_name=="X4470-2260"])
hostlist$model_id[hostlist$num_cpus==64]<-as.character(serverCapacities$model[serverCapacities$server_name=="X4470-2260"])

hostlist$server[hostlist$num_cpus==80]<-as.character(serverCapacities$server_name[serverCapacities$server_name=="X4470M2-2400"])
hostlist$model_id[hostlist$num_cpus==80]<-as.character(serverCapacities$model[serverCapacities$server_name=="X4470M2-2400"])

hostlist$model_id[hostlist$num_cpus==72]<-"X5-2"
hostlist$server[hostlist$num_cpus==72]<-"X5-2"

hostlist
