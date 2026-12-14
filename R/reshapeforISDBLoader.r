#' @export
reshapeForLoader = function(wd='C:/Users/cooka/OneDrive - DFO-MPO/tmp/ILTS/',
                            Trip = 'L29092026',
                            set_dir = 'ILTS_2026_Data_Backup_Leg_2/Access_backup/',
                            morp_dir = 'ILTS_2026_Data_Backup_Leg_2/Morphologies_and_LFs/',
                            out_dir = 'ISDB_Raw/2026_Trips/',
                            template_trip = 'L30092026.xlsx') {

  require(openxlsx)
  setwd(wd)
                      jnk = file.path(out_dir,'tmp_x.xlsx')
                      if(file.exists(jnk)) file.remove(jnk)
                      file.copy(from = file.path(out_dir,template_trip),to = jnk)
                      wb = loadWorkbook(jnk)
                      
                      #trip
                          print('Manual intervention on TRIP Sheet is necessary; please update TRIP ,Board_Date and Landing Date')
                          
                      #GEAR
                          gr = read.xlsx(wb, sheet = "GEAR")
                          gr$Trip = Trip
                          writeData(wb, "GEAR", gr,startRow = 2,colNames=FALSE)
                          
                      #GEAR FEATURES
                          gr = read.xlsx(wb, sheet = "GEAR FEATURES")
                          gr$Trip = Trip
                          writeData(wb, "GEAR FEATURES", gr,startRow = 2,colNames=FALSE)
                      
                      # Catch
                          gr = read.xlsx(wb, sheet = "CATCH")
                          ca = read_xlsx(file.path(set_dir,'CATCH_final.xlsx'),sheet='CATCH')
                          ca = subset(ca,TRIP == Trip)
                          ca$ID = ca$measured <- NULL
                          names(ca)[1:ncol(ca)] = names(gr)
                          writeData(wb, "CATCH", ca,startRow = 2,colNames=FALSE)
                          
                          
                          caa = aggregate(Est_Discard_Wt/1000~Trip+Set_No,data=ca,FUN=sum)
                          names(caa) = c('Trip','Set_No','Est_Catch')
                          
                      #FISHSET
                          gr = read.xlsx(wb, sheet = "FISHSET")
                          fs = read.xlsx(file.path(set_dir,'FISHSET_final.xlsx'))
                          fs = subset(fs,TRIP == Trip)
                          fs$ID = NULL
                          names(fs) = names(gr)
                          idx = match(paste(fs$Trip,fs$Set_No,sep="_"),paste(caa$Trip,caa$Set_No,sep="_"))
                          fs$Est_Catch = caa$Est_Catch[idx]
                          writeData(wb, "FISHSET", fs,startRow = 2,colNames=FALSE)
                          
                      #FISHSET PROFILE
                          gr = read.xlsx(wb, sheet = "FISHSET PROFILE")
                          fs = read.xlsx(file.path(set_dir,'SETPROFILE_final.xlsx'))
                          fs$ID <- NULL
                          writeData(wb, "FISHSET PROFILE", fs,startRow = 2,colNames=FALSE)
                      
                      #FISHLENGTH
                          gr = read.xlsx(wb, sheet = "FISHLENGTH")
                          fs = read.xlsx(file.path(morp_dir,paste0(Trip,'.xlsx')),sheet='FISHLENGTH')
                          fs = subset(fs,Trip == Trip)
                          writeData(wb, "FISHLENGTH", fs,startRow = 2,colNames=FALSE)
                      
                      #FISH
                          gr = read.xlsx(wb, sheet = "FISH")
                          fs = read.xlsx(file.path(morp_dir,paste0(Trip,'.xlsx')),sheet='morph entry')
                          fs = subset(fs,Trip == Trip)
                          gr0 <- data.frame(matrix(NA, nrow = nrow(fs), ncol = ncol(gr)))
                          names(gr0) <- names(gr)
                          gr0$Set_No = fs$set
                          gr0$Trip = Trip
                          gr0$SpeciesCd_Id = 2550
                          gr0$Fish_No = fs$fishno
                          gr0$SexCd_Id = fs$sex
                          gr0$Fish_Length = fs$cl
                          gr0$Otolith_Collected = 'N'
                          gr0$`Line.type.[15.]` = 15
                          writeData(wb, "FISH", gr0,startRow = 2,colNames=FALSE)
                      
                      #MORPHS
                          gr = read.xlsx(wb, sheet = "MORPHS")
                          fs = read.xlsx(file.path(morp_dir,paste0(Trip,'.xlsx')),sheet='morph entry')
                          fs = subset(fs,Trip == Trip)
                          out = list()
                          for(i in 1:nrow(fs)){
                            y = fs[i,]
                            k = names(y)
                            ki = grep('Mrph',k)
                            ki1 = ki+1
                            da = data.frame(set = rep(y$set,times=length(ki)),fishno = rep(y$fishno,times=length(ki)),MrphCd_ID=as.numeric(y[ki]),MrphVCd_Id=as.numeric(y[ki1]))
                            da = subset(da,!is.na(MrphCd_ID))
                            out[[i]] = da
                            }
                           data=do.call(rbind,out)
                           gr0 <- data.frame(matrix(NA, nrow = nrow(data), ncol = ncol(gr)))
                           names(gr0) <- names(gr)
                           gr0$Set_No = data$set
                           gr0$Trip = Trip
                           gr0$SpeciesCd_Id = 2550
                           gr0$Fish_No = data$fishno
                           gr0$`Line.type.[18.]` = 18
                           gr0$MrphCd_Id = data$MrphCd_ID
                           gr0$MrphVCd_Id = data$MrphVCd_Id
                           writeData(wb, "MORPHS", gr0,startRow = 2,colNames=FALSE)
                    saveWorkbook(wb,jnk , overwrite = TRUE)
                    file.copy(from = jnk,to = file.path(out_dir,paste0(Trip,'.xlsx')))
                    print(paste(file.path(out_dir,paste0(Trip,'.xlsx')),'was created', Sys.Date()))
                    
}