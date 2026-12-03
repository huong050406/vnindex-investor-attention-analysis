# DE TAI: PHAN UNG BAT DOI XUNG CUA SU CHU Y TRUC TUYEN
# TRUOC BIEN DONG VN-INDEX: VAI TRO CUA CUONG DO BIEN DONG 2022-2026
# PHUONG PHAP: OLS, KIEM DINH BAT DOI XUNG, HAC NEWEY-WEST
# LUU Y: LIEN HE CUNG TUAN, KHONG SUY LUAN NHAN QUA

# PHAN 01: CHUAN BI
thu_muc <- "Ket_qua_final"
# Khong ghi de ket qua cua lan chay truoc
if (dir.exists(thu_muc) && length(list.files(thu_muc))>0) thu_muc <- paste0(thu_muc,"_",format(Sys.time(),"%Y%m%d_%H%M%S"))
dir.create(thu_muc,showWarnings=FALSE)
# Thu vien
library(ggplot2)
library(lmtest)
library(sandwich)
library(car)
library(tseries)
# Kiem tra du lieu nguon
tep_proxy <- c(CK="GT_chung_khoan_raw.csv",CP="GT_co_phieu_raw.csv",TT="GT_thi_truong_raw.csv",HN="GT_chung_khoan_hom_nay_raw.csv",VNI="GT_VNIndex_raw.csv")
thieu <- tep_proxy[!file.exists(tep_proxy)]
if (length(thieu)>0) stop(paste("Thieu file Google Trends:",paste(thieu,collapse=", ")))

# Tu dong tai gia VN-Index tu VNDIRECT, khong can file gia co san
if (!file.exists("VNINDEX_daily_raw.csv") && !requireNamespace("jsonlite",quietly=TRUE)) stop('Chay install.packages("jsonlite") truoc khi chay lai code.')
tu <- as.numeric(as.POSIXct("2022-01-01 00:00:00",tz="Asia/Ho_Chi_Minh"))
den <- as.numeric(as.POSIXct("2026-11-01 00:00:00",tz="Asia/Ho_Chi_Minh"))
nguon_gia <- paste0("https://dchart-api.vndirect.com.vn/dchart/history?resolution=D&symbol=VNINDEX&from=",format(tu,scientific=FALSE,trim=TRUE),"&to=",format(den,scientific=FALSE,trim=TRUE))
options(timeout=max(120,getOption("timeout")))
cat("Dang tai du lieu gia VN-Index tu VNDIRECT...\n")

# Tai gia tu VNDIRECT, dung CSV backup neu API loi
raw_vni <- tryCatch(jsonlite::fromJSON(nguon_gia),error=function(e) NULL)

if (is.null(raw_vni) || !is.list(raw_vni) || !identical(raw_vni$s,"ok") || !all(c("t","c","v") %in% names(raw_vni))) {
  file_backup <- "VNINDEX_daily_raw.csv"
  if (!file.exists(file_backup)) stop("API loi va khong co file backup VNINDEX_daily_raw.csv")
  vni_backup <- read.csv(file_backup)
  stopifnot(all(c("Date","Close","Volume") %in% names(vni_backup)))
  vni_backup$Date <- as.Date(vni_backup$Date)
  raw_vni <- list(s="ok",t=as.numeric(as.POSIXct(vni_backup$Date,tz="Asia/Ho_Chi_Minh")),c=vni_backup$Close,v=vni_backup$Volume)
  nguon_gia <- "File luu san VNINDEX_daily_raw.csv"
}
if (!is.list(raw_vni) || !all(c("t","c","v") %in% names(raw_vni)) || !identical(raw_vni$s,"ok")) stop("VNDIRECT khong tra ve du lieu gia hop le. Kiem tra mang/API.")
stopifnot(length(raw_vni$t)==length(raw_vni$c),length(raw_vni$t)==length(raw_vni$v),length(raw_vni$t)>1)
vni_daily <- data.frame(Date=as.Date(as.POSIXct(raw_vni$t,origin="1970-01-01",tz="Asia/Ho_Chi_Minh"),tz="Asia/Ho_Chi_Minh"),Close=as.numeric(raw_vni$c),Volume=as.numeric(raw_vni$v))
vni_daily <- vni_daily[order(vni_daily$Date), ]
vni_daily <- subset(vni_daily,Date>=as.Date("2022-01-01") & Date<=as.Date("2026-10-31"))
stopifnot(!anyNA(vni_daily[,c("Date","Close")]),!anyDuplicated(vni_daily$Date),all(vni_daily$Close>0))
if (nrow(vni_daily)!=1201 || min(vni_daily$Date)!=as.Date("2022-01-04") || max(vni_daily$Date)!=as.Date("2026-10-30")) stop("Du lieu tai ve khac pham vi 1201 phien goc. Can doi chieu truoc khi hoi quy.")
write.csv(vni_daily,file.path(thu_muc,"VNINDEX_daily_raw.csv"),row.names=FALSE)
print(head(vni_daily))
print(range(vni_daily$Date))

# PHAN 02: NHAP VA KIEM TRA DU LIEU
# Nhap Google Trends, tu khoa chung khoan
ck <- read.csv("GT_chung_khoan_raw.csv",skip=1)
names(ck) <- c("Tuan","GT")
ck$Tuan <- as.Date(ck$Tuan)
ck <- ck[order(ck$Tuan), ]

# Kiem tra va gioi han lich Google Trends
stopifnot(!anyNA(ck),!anyDuplicated(ck$Tuan),all(ck$GT>=0 & ck$GT<=100))
ck <- subset(ck,Tuan>=as.Date("2021-12-26") & Tuan<=as.Date("2026-10-25"))
stopifnot(nrow(ck)==253,all(diff(ck$Tuan)==7))
print(head(ck))
print(range(ck$Tuan))

# PHAN 03: TAO BIEN GOOGLE TRENDS
# AGT = GT tuan nay tru GT trung binh 4 tuan truoc
ck$AGT <- NA_real_
for (i in 5:nrow(ck)) {
  ck$AGT[i] <- ck$GT[i]-mean(ck$GT[(i-4):(i-1)])
}
# Kiem tra bien AGT
print(summary(ck[,c("GT","AGT")]))
print(sum(is.na(ck$AGT)))

# PHAN 04: TAO BIEN THI TRUONG
# Gan ngay giao dich vao tuan Chu nhat - Thu bay
vni_daily$Tuan <- vni_daily$Date-as.POSIXlt(vni_daily$Date)$wday
# Tinh loi suat log ngay (%) de phuc vu VOL kiem tra do ben
n <- nrow(vni_daily)
vni_daily$R_daily <- c(NA,100*log(vni_daily$Close[2:n]/vni_daily$Close[1:(n-1)]))
vni_daily$R2 <- vni_daily$R_daily^2
vol_tuan <- aggregate(R2 ~ Tuan,data=vni_daily,FUN=sum)
vol_tuan$VOL <- sqrt(vol_tuan$R2)
vol_tuan$R2 <- NULL
# Lay Close cuoi tuan va so phien
gia_tuan <- vni_daily[!duplicated(vni_daily$Tuan,fromLast=TRUE),c("Tuan","Close")]
gia_tuan <- gia_tuan[order(gia_tuan$Tuan), ]
so_phien <- aggregate(Date ~ Tuan,data=vni_daily,FUN=length)
names(so_phien)[2] <- "So_phien"
# Tinh loi suat tuan (don vi: diem phan tram)
n <- nrow(gia_tuan)
gia_tuan$R_VNI <- c(NA,100*log(gia_tuan$Close[2:n]/gia_tuan$Close[1:(n-1)]))
khoang_cach_gia <- c(NA,as.numeric(diff(gia_tuan$Tuan)))
gia_tuan$R_VNI[is.na(khoang_cach_gia) | khoang_cach_gia!=7] <- NA
# Ghep du lieu VN-Index theo tuan
vni_week <- merge(gia_tuan,vol_tuan,by="Tuan",all.x=TRUE)
vni_week <- merge(vni_week,so_phien,by="Tuan",all.x=TRUE)
vni_week <- vni_week[order(vni_week$Tuan), ]
vni_week$VOL[1] <- NA

# PHAN 05: TAO MAU NGHIEN CUU BAT DOI XUNG
# Ghep tren lich Google Trends, giu ca tuan khong giao dich
data_week <- merge(ck,vni_week,by="Tuan",all.x=TRUE)
data_week <- data_week[order(data_week$Tuan), ]
# Tach bien dong tang va giam theo do lon loi suat
data_week$UP <- pmax(data_week$R_VNI,0)
data_week$DOWN <- pmax(-data_week$R_VNI,0)

# Tao AGT tre 1 tuan tren lich day du TRUOC khi loc mau
n <- nrow(data_week)
data_week$AGT_lag1 <- c(NA,data_week$AGT[1:(n-1)])
khoang_cach <- c(NA,as.numeric(diff(data_week$Tuan)))
data_week$AGT_lag1[is.na(khoang_cach) | khoang_cach!=7] <- NA
# Loc theo bien bat doi xung, khong theo VOL hay Y_next
bien_chinh <- c("AGT","R_VNI","UP","DOWN","AGT_lag1")
data_bd <- data_week[complete.cases(data_week[,bien_chinh]), ]
data_bd <- data_bd[order(data_bd$Tuan), ]
rownames(data_bd) <- NULL
# Kiem tra mau cuoi
print(nrow(data_bd))
print(range(data_bd$Tuan))
print(colSums(is.na(data_bd[,bien_chinh])))
print(table(ifelse(data_bd$R_VNI<0,"Giam","Tang hoac dung gia")))
stopifnot(!anyDuplicated(data_bd$Tuan),nrow(data_bd)==242)

# PHAN 06: THONG KE MO TA VA TUONG QUAN
# Thong ke mo ta
bien <- c("GT", "AGT", "R_VNI", "UP", "DOWN", "AGT_lag1", "VOL")
stopifnot(!anyNA(data_bd$VOL))
thongke <- data.frame(Bien=bien,N=sapply(data_bd[bien],length),Trung_binh=sapply(data_bd[bien],mean),Do_lech_chuan=sapply(data_bd[bien],sd),Min=sapply(data_bd[bien],                                                                                                                                               min),Trung_vi=sapply(data_bd[bien],median),Max=sapply(data_bd[bien],max))
rownames(thongke) <- NULL
thongke[,3:7] <- round(thongke[,3:7],3)
print(thongke)

# Tuong quan
ma_tran <- cor(data_bd[,c("AGT","R_VNI","UP","DOWN","AGT_lag1")])
print(round(ma_tran,3))

# Thong ke theo trang thai tang/giam
data_bd$Trang_thai <- ifelse(data_bd$R_VNI<0,"Giam","Tang hoac dung gia")
bang_trang_thai <- aggregate(cbind(AGT,GT) ~ Trang_thai,data=data_bd,FUN=mean)
bang_trang_thai$So_tuan <- as.numeric(table(factor(data_bd$Trang_thai,levels=bang_trang_thai$Trang_thai)))
print(bang_trang_thai)
# Thong ke theo nam
data_bd$Nam <- as.integer(format(data_bd$Tuan,"%Y"))
bang_nam <- aggregate(cbind(AGT,R_VNI) ~ Nam,data=data_bd,FUN=mean)
print(bang_nam)

# THIET LAP DINH DANG BIEU DO DUNG CHUNG
# Giam = do tram, tang = xanh lam, bien dong lon = mau dam
mau <- c("Giam"="#B44945","Tang hoac dung gia"="#286D92")
mau_chu <- "#203447"
theme_bao_cao <- theme_minimal(base_size=12,base_family="sans") + theme(plot.title=element_text(face="bold",size=15,colour=mau_chu),
                                                                        plot.subtitle=element_text(size=10,colour="#566674"),axis.title=element_text(size=11),panel.grid.minor=element_blank(),panel.grid.major.x=element_blank(),

                                                                                                                                            legend.position="bottom",legend.title=element_blank(),plot.caption=element_text(size=9,colour="#667580",hjust=0),plot.margin=margin(12,14,10,12))
nguon <- "Nguồn: Tính toán từ Google Trends và dữ liệu VN-Index."
luu_hinh <- function(p,ten,w=9,h=4.8) {
  print(p)
  ggsave(file.path(thu_muc,ten),p,width=w,height=h,dpi=300,bg="white")
}

# BIEU DO MO TA: SAU PHAN 06
# GT tren lich day du, khong noi qua tuan thieu
p1 <- ggplot(ck,aes(Tuan,GT))+geom_line(colour="#286D92",linewidth=.65)+scale_x_date(date_breaks="1 year",date_labels="%Y")+
  labs(title="Mức độ quan tâm đến chứng khoán",subtitle="Google Trends · Việt Nam · Dữ liệu tuần",x=NULL,y="Chỉ số GT (0–100)",caption=nguon)+theme_bao_cao
luu_hinh(p1,"Hinh_BDX_1_GT.png")

# AGT tren lich day du
p2 <- ggplot(subset(ck,!is.na(AGT)),aes(Tuan,AGT))+geom_col(fill="#286D92",width=5)+geom_hline(yintercept=0,colour=mau_chu,linewidth=.35)+
  scale_x_date(date_breaks="1 year",date_labels="%Y")+labs(title="Sự chú ý bất thường theo tuần",subtitle="So với trung bình bốn tuần trước",x=NULL,y="AGT (điểm)",
                                                           caption=nguon)+theme_bao_cao
luu_hinh(p2,"Hinh_BDX_2_AGT.png")

# Loi suat va nguong bien dong lon
p3 <- ggplot(data_bd,aes(Tuan,R_VNI,fill=Trang_thai))+geom_col(width=5)+geom_hline(yintercept=0,colour=mau_chu,linewidth=.3)+geom_hline(yintercept=c(-3,3),
                                                                                                                                        linetype="dashed",colour="#687985")+scale_fill_manual(values=mau,labels=c("Giảm","Tăng"))+scale_x_date(date_breaks="1 year",date_labels="%Y")+
  labs(title="Lợi suất VN-Index theo tuần",subtitle="Đường đứt: ngưỡng biến động lớn ±3%",x=NULL,y="Lợi suất log (%)",caption=nguon)+theme_bao_cao
luu_hinh(p3,"Hinh_BDX_3_R_VNI.png")

# Phu luc: boxplot hai nhom va duong hoi quy mo ta (chua kiem soat AGT tre)
p4 <- ggplot(data_bd,aes(Trang_thai,AGT,fill=Trang_thai))+geom_hline(yintercept=0,linetype="dashed",colour="grey55")+geom_boxplot(width=.5,alpha=.75)+
  scale_fill_manual(values=mau)+scale_x_discrete(labels=c("Giảm","Tăng"))+labs(title="Phân bố AGT theo chiều lợi suất",x=NULL,y="AGT (điểm)",caption=nguon)+
  theme_bao_cao+theme(legend.position="none")
luu_hinh(p4,"Hinh_BDX_4_Boxplot_AGT.png",7,4.5)
p5 <- ggplot(data_bd,aes(abs(R_VNI),AGT,colour=Trang_thai))+geom_point(alpha=.35,size=1.5)+geom_smooth(method="lm",formula=y~x,se=FALSE,linewidth=.9)+
  scale_colour_manual(values=mau,labels=c("Giảm","Tăng"))+labs(title="AGT và độ lớn lợi suất",
                                                               subtitle="Hồi quy mô tả riêng theo chiều tăng/giảm, chưa kiểm soát AGT trễ",x="Độ lớn lợi suất log (%)",y="AGT (điểm)",caption=nguon)+theme_bao_cao
luu_hinh(p5,"Hinh_BDX_5_Bat_doi_xung.png")

# PHAN 07: UOC LUONG VA SO SANH MO HINH
# Mo hinh co so: loi suat co dau
model_bd0 <- lm(AGT ~ R_VNI + AGT_lag1,data=data_bd)
# Mo hinh chinh: phan ung bat doi xung
model_bd <- lm(AGT ~ UP + DOWN + AGT_lag1,data=data_bd)
print(summary(model_bd0))
print(summary(model_bd))
# So sanh tren cung mau
mo_hinh <- list(Tuyen_tinh=model_bd0,Bat_doi_xung=model_bd)
bang_mohinh <- data.frame(Mo_hinh=names(mo_hinh),N=sapply(mo_hinh,nobs),R2=sapply(mo_hinh,function(x) summary(x)$r.squared),R2_dieu_chinh=sapply(mo_hinh,
                                                                                                                                                 function(x) summary(x)$adj.r.squared),AIC=sapply(mo_hinh,AIC),BIC=sapply(mo_hinh,BIC))
rownames(bang_mohinh) <- NULL
print(bang_mohinh)
print(anova(model_bd0,model_bd))

# PHAN 08: KIEM DINH BAT DOI XUNG VA CHAN DOAN
# HAC Newey-West cho mo hinh chinh
V <- NeweyWest(model_bd,lag=4,prewhite=FALSE)
hac_bd <- coeftest(model_bd,vcov.=V)
print(hac_bd)

# KIEM DINH CHINH: DOWN > UP (phan ung tuan giam manh hon tang cung do lon)
b <- coef(model_bd)
chenh_lech <- unname(b["DOWN"]-b["UP"])
SE_chenh <- sqrt(V["DOWN","DOWN"]+V["UP","UP"]-2*V["DOWN","UP"])
t_chenh <- chenh_lech/SE_chenh
p_mot_phia <- pt(t_chenh,df=df.residual(model_bd),lower.tail=FALSE)
p_hai_phia <- 2*pt(-abs(t_chenh),df=df.residual(model_bd))
bang_bat_doi_xung <- data.frame(Chenh_lech_DOWN_UP=chenh_lech,SE_HAC=SE_chenh,t_value=t_chenh,P_mot_phia=p_mot_phia,P_hai_phia=p_hai_phia)
print(bang_bat_doi_xung)

# KIEM DINH KHAC: phan ung co doi xung theo R_VNI hay khong?
# Mo hinh tuyen tinh yeu cau he so DOWN = - he so UP
# H0: beta_DOWN + beta_UP = 0; khac voi kiem dinh DOWN - UP
tong_he_so <- unname(b["DOWN"]+b["UP"])
SE_tong <- sqrt(V["DOWN","DOWN"]+V["UP","UP"]+2*V["DOWN","UP"])
t_tong <- tong_he_so/SE_tong
p_tong <- 2*pt(-abs(t_tong),df=df.residual(model_bd))
bang_kiem_dinh_tuyen_tinh <- data.frame(Tong_he_so=tong_he_so,SE_HAC=SE_tong,t_value=t_tong,P_hai_phia=p_tong)
print(bang_kiem_dinh_tuyen_tinh)

# Kiem tra phuong sai thay doi va tu tuong quan
print(bptest(model_bd))
print(bgtest(model_bd,order=2))

# Kiem tra da cong tuyen
VIF_UP <- 1/(1-summary(lm(UP ~ DOWN + AGT_lag1,data=data_bd))$r.squared)
VIF_DOWN <- 1/(1-summary(lm(DOWN ~ UP + AGT_lag1,data=data_bd))$r.squared)
VIF_AGT_lag1 <- 1/(1-summary(lm(AGT_lag1 ~ UP + DOWN,data=data_bd))$r.squared)
bang_VIF <- data.frame(Bien=c("UP","DOWN","AGT_lag1"),VIF=c(VIF_UP,VIF_DOWN,VIF_AGT_lag1))
print(bang_VIF)

# BIEU DO KET QUA VA CHAN DOAN M2: SAU PHAN 08
# Duong phan ung mo hinh co so
r <- seq(min(data_bd$R_VNI),max(data_bd$R_VNI),length.out=301)
data_hinh <- data.frame(R_VNI=sort(unique(c(r,0))))
data_hinh$UP <- pmax(data_hinh$R_VNI,0)
data_hinh$DOWN <- pmax(-data_hinh$R_VNI,0)
data_hinh$AGT_lag1 <- 0
data_hinh$AGT_uoc_luong <- predict(model_bd,newdata=data_hinh)
p_bdx <- ggplot(data_hinh,aes(R_VNI,AGT_uoc_luong))+geom_hline(yintercept=0,colour="grey70")+geom_vline(xintercept=0,linetype="dashed",colour="grey55")+
  geom_line(colour="#286D92",linewidth=1)+labs(title="Phản ứng bất đối xứng trên toàn mẫu",subtitle="Mô hình M2 · AGT tuần trước = 0",x="Lợi suất log VN-Index (%)",
                                               y="AGT ước lượng (điểm)",caption=nguon)+theme_bao_cao
luu_hinh(p_bdx,"Hinh_BDX_Phan_ung_mo_hinh.png")

# Phu luc: chan doan OLS mo hinh M2
png(file.path(thu_muc,"Chan_doan_Bat_doi_xung.png"),width=2700,height=2000,res=300,bg="white")
par(mfrow=c(2,2),mar=c(4,4,2,1),col="#286D92")
plot(model_bd)
dev.off()

# PHAN 09: KIEM TRA DO BEN (KHONG THAY DOI MO HINH CHINH)
# Loai 1% tuan co |R_VNI| cao nhat de kiem tra do nhay
nguong_R <- quantile(abs(data_bd$R_VNI),0.99)
data_nhay <- subset(data_bd,abs(R_VNI)<=nguong_R)
model_nhay <- lm(AGT ~ UP + DOWN + AGT_lag1,data=data_nhay)
V_nhay <- NeweyWest(model_nhay,lag=4,prewhite=FALSE)
print(nrow(data_nhay))
print(coeftest(model_nhay,vcov.=V_nhay))
b_nhay <- coef(model_nhay)
t_nhay <- (b_nhay["DOWN"]-b_nhay["UP"])/sqrt(V_nhay["DOWN","DOWN"]+V_nhay["UP","UP"]-2*V_nhay["DOWN","UP"])
print(data.frame(Chenh_lech=unname(b_nhay["DOWN"]-b_nhay["UP"]),P_mot_phia=unname(pt(t_nhay,df=df.residual(model_nhay),lower.tail=FALSE))))

# Kiem soat muc bien dong thuc hien cung tuan
# VOL cung tuan co the lien quan chat voi UP DOWN
data_vol <- data_bd[complete.cases(data_bd[,c("VOL","So_phien")]), ]
model_vol <- lm(AGT ~ UP + DOWN + AGT_lag1 + VOL,data=data_vol)
V_vol <- NeweyWest(model_vol,lag=4,prewhite=FALSE)
print(nrow(data_vol))
print(coeftest(model_vol,vcov.=V_vol))
b_vol <- coef(model_vol)
t_vol <- (b_vol["DOWN"]-b_vol["UP"])/sqrt(V_vol["DOWN","DOWN"]+V_vol["UP","UP"]-2*V_vol["DOWN","UP"])
print(data.frame(Chenh_lech=unname(b_vol["DOWN"]-b_vol["UP"]),P_mot_phia=unname(pt(t_vol,df=df.residual(model_vol),lower.tail=FALSE))))

# PHAN 10: HO SO KET QUA VA KIEM TRA BO SUNG
# Bang he so HAC
bang_HAC <- data.frame(Bien=rownames(hac_bd),He_so=hac_bd[,1],SE_HAC=hac_bd[,2],t_value=hac_bd[,3],P_value_HAC=hac_bd[,4])
rownames(bang_HAC) <- NULL
print(bang_HAC)
# Gia tri AGT uoc luong trong mau
data_bd$AGT_uoc_luong <- predict(model_bd,newdata=data_bd)
data_bd$Phan_du <- residuals(model_bd)

# Kiem tra lich tuan
print(table(as.numeric(diff(ck$Tuan))))
print(table(as.numeric(diff(data_bd$Tuan))))
# Kiem tra cac tuan bi loai khoi mau
print(data_week[!complete.cases(data_week[,bien_chinh]), c("Tuan","GT","AGT","R_VNI","AGT_lag1")])
# Kiem tra cac tuan co loi suat cuc doan
print(nguong_R)
print(subset(data_bd,abs(R_VNI)>nguong_R, select=c(Tuan,GT,AGT,R_VNI,UP,DOWN)))
# Kiem tra quan sat anh huong manh
data_bd$Cook <- cooks.distance(model_bd)
print(head(data_bd[order(-data_bd$Cook), c("Tuan","AGT","R_VNI","Cook")],10))

# Khoang tin cay HAC
print(coefci(model_bd,vcov.=V,level=0.95))
# Kiem tra phan phoi do lon loi suat
print(summary(abs(data_bd$R_VNI)))
print(quantile(abs(data_bd$R_VNI), c(0.5,0.75,0.9,0.95,0.99)))
# Kiem tra so tuan bien dong lon
print(table(data_bd$Trang_thai, abs(data_bd$R_VNI)>=3))
# Kiem dinh Wald tong the voi HAC
wald_tong_the <- linearHypothesis( model_bd, c("UP=0","DOWN=0","AGT_lag1=0"), vcov.=V,test="F" )
print(wald_tong_the)

# Khoang tin cay cua chenh lech DOWN - UP
CI_duoi <- chenh_lech-qt(0.975,df.residual(model_bd))*SE_chenh
CI_tren <- chenh_lech+qt(0.975,df.residual(model_bd))*SE_chenh
print(data.frame( Chenh_lech=chenh_lech, CI_duoi=CI_duoi, CI_tren=CI_tren ))
# Kiem tra do nhay HAC
bang_lag <- data.frame()
for (k in c(2,4,8)) {
  V_k <- NeweyWest(model_bd,lag=k,prewhite=FALSE)
  SE_k <- sqrt(V_k["DOWN","DOWN"]+ V_k["UP","UP"]-2*V_k["DOWN","UP"])
  t_k <- chenh_lech/SE_k
  p_k <- pt(t_k,df=df.residual(model_bd), lower.tail=FALSE)
  bang_lag <- rbind(bang_lag,data.frame( Lag=k,Chenh_lech=chenh_lech, SE_HAC=SE_k,t_value=t_k,P_mot_phia=p_k ))
}
print(bang_lag)

# Kiem tra HAC theo lich tuan thuc te
score <- estfun(model_bd)
lich <- seq(min(data_bd$Tuan), max(data_bd$Tuan),by="7 days")
score_full <- matrix(0,nrow=length(lich), ncol=ncol(score))
score_full[match(data_bd$Tuan,lich), ] <- score
S <- crossprod(score_full)
for (k in 1:4) {
  C <- crossprod( score_full[(k+1):nrow(score_full), ,drop=FALSE], score_full[1:(nrow(score_full)-k), ,drop=FALSE] )
  S <- S+(1-k/5)*(C+t(C))
}
X <- model.matrix(model_bd)
B <- solve(crossprod(X))
V_lich <- B %*% S %*% B
dimnames(V_lich) <- dimnames(V)
print(coeftest(model_bd,vcov.=V_lich))
SE_lich <- sqrt(V_lich["DOWN","DOWN"]+ V_lich["UP","UP"]- 2*V_lich["DOWN","UP"])
t_lich <- chenh_lech/SE_lich
print(data.frame( Chenh_lech=chenh_lech, SE_HAC=SE_lich, t_value=t_lich, P_mot_phia=pt(t_lich,df=df.residual(model_bd), lower.tail=FALSE) ))

# Anh huong cua tung tuan len chenh lech DOWN - UP
n <- nrow(data_bd)
chenh_bo_tuan <- numeric(n)
for (i in 1:n) {
  model_i <- lm(AGT ~ UP + DOWN + AGT_lag1, data=data_bd[-i, ])
  b_i <- coef(model_i)
  chenh_bo_tuan[i] <- b_i["DOWN"]-b_i["UP"]
}
bang_anh_huong <- data.frame( Tuan=data_bd$Tuan, AGT=data_bd$AGT, R_VNI=data_bd$R_VNI, Cook=data_bd$Cook, Chenh_lech_sau_khi_bo=chenh_bo_tuan,
                              Thay_doi=chenh_bo_tuan-chenh_lech )
print(head(bang_anh_huong[ order(-abs(bang_anh_huong$Thay_doi)), ],10))
print(range(chenh_bo_tuan))

# Kiem dinh tinh dung AGT
print(adf.test(na.omit(ck$AGT)))

# Kiem dinh ADF cho loi suat tren doan tuan lien tuc
seg <- subset(data_bd,Tuan < as.Date("2025-01-26"))
stopifnot(all(diff(seg$Tuan)==7))
print(nrow(seg)); print(adf.test(seg$R_VNI))

# PHAN 11: MO HINH MO RONG THEO CUONG DO BIEN DONG
# Tao bien Shock va cac bien tuong tac
data_bd$Shock <- ifelse(abs(data_bd$R_VNI)>=3,1,0)
data_bd$UP_Shock <- data_bd$UP*data_bd$Shock
data_bd$DOWN_Shock <- data_bd$DOWN*data_bd$Shock
print(head(data_bd[,c("Tuan","R_VNI","UP","DOWN", "Shock","UP_Shock","DOWN_Shock")]))
print(table(data_bd$Trang_thai,data_bd$Shock))

# Thong ke theo cuong do va chieu bien dong
data_bd$Nhom <- ifelse( data_bd$Shock==1, ifelse(data_bd$R_VNI<0,"Giam manh","Tang manh"), ifelse(data_bd$R_VNI<0,"Giam binh thuong","Tang binh thuong") )
print(table(data_bd$Nhom))
print(aggregate(cbind(AGT,GT,R_VNI) ~ Nhom, data=data_bd,FUN=mean))
print(aggregate(AGT ~ Nhom, data=data_bd,FUN=sd))

# Mo hinh mo rong voi bien tuong tac Shock
model_shock <- lm( AGT ~ UP + DOWN + Shock + UP_Shock + DOWN_Shock + AGT_lag1, data=data_bd )
print(summary(model_shock))
# Sai so chuan HAC Newey-West
V_shock <- NeweyWest(model_shock,lag=4,prewhite=FALSE)
hac_shock <- coeftest(model_shock,vcov.=V_shock)
print(hac_shock)
print(coefci(model_shock,vcov.=V_shock))

# Bat doi xung trong tuan binh thuong
b_shock <- coef(model_shock)
delta_0 <- unname(b_shock["DOWN"]-b_shock["UP"])
SE_0 <- sqrt( V_shock["DOWN","DOWN"]+ V_shock["UP","UP"]- 2*V_shock["DOWN","UP"] )
t_0 <- delta_0/SE_0
p_0 <- pt(t_0,df=df.residual(model_shock), lower.tail=FALSE)
print(data.frame( Chenh_lech=delta_0, SE_HAC=SE_0, t_value=t_0, P_mot_phia=p_0 ))

# Bat doi xung trong tuan bien dong lon
delta_1 <- unname( b_shock["DOWN"]+b_shock["DOWN_Shock"]- b_shock["UP"]-b_shock["UP_Shock"] )
L <- c(0,-1,1,0,-1,1,0)
names(L) <- names(b_shock)
SE_1 <- sqrt(as.numeric(t(L)%*%V_shock%*%L))
t_1 <- delta_1/SE_1
p_1 <- pt(t_1,df=df.residual(model_shock), lower.tail=FALSE)
print(data.frame( Chenh_lech=delta_1, SE_HAC=SE_1, t_value=t_1, P_mot_phia=p_1 ))

# Kiem dinh Shock lam tang bat doi xung
delta_shock <- unname( b_shock["DOWN_Shock"]-b_shock["UP_Shock"] )
SE_shock <- sqrt( V_shock["DOWN_Shock","DOWN_Shock"]+ V_shock["UP_Shock","UP_Shock"]- 2*V_shock["DOWN_Shock","UP_Shock"] )
t_shock <- delta_shock/SE_shock
p_shock_1 <- pt(t_shock, df=df.residual(model_shock), lower.tail=FALSE)
p_shock_2 <- 2*pt(-abs(t_shock), df=df.residual(model_shock))
print(data.frame( Chenh_lech=delta_shock, SE_HAC=SE_shock, t_value=t_shock, P_mot_phia=p_shock_1, P_hai_phia=p_shock_2 ))

# Bang tong hop kiem dinh bat doi xung
bang_shock <- data.frame( Kiem_dinh=c("Tuan binh thuong", "Tuan bien dong lon", "Chenh lech giua hai trang thai"), Chenh_lech=c(delta_0,delta_1,delta_shock),
                          SE_HAC=c(SE_0,SE_1,SE_shock), t_value=c(t_0,t_1,t_shock), P_mot_phia=c(p_0,p_1,p_shock_1) )
bang_shock$P_hai_phia <- 2*pt( -abs(bang_shock$t_value), df=df.residual(model_shock) )
bang_shock$CI_duoi <- bang_shock$Chenh_lech-
  qt(0.975,df.residual(model_shock))*bang_shock$SE_HAC
bang_shock$CI_tren <- bang_shock$Chenh_lech+
  qt(0.975,df.residual(model_shock))*bang_shock$SE_HAC
print(bang_shock)
# So sanh ba mo hinh tren cung mau
mo_hinh_mo_rong <- list( Tuyen_tinh=model_bd0, Bat_doi_xung=model_bd, Shock=model_shock )
bang_so_sanh <- data.frame( Mo_hinh=names(mo_hinh_mo_rong), N=sapply(mo_hinh_mo_rong,nobs), R2=sapply(mo_hinh_mo_rong, function(x) summary(x)$r.squared),
                            R2_dieu_chinh=sapply(mo_hinh_mo_rong, function(x) summary(x)$adj.r.squared), AIC=sapply(mo_hinh_mo_rong,AIC), BIC=sapply(mo_hinh_mo_rong,BIC) )
rownames(bang_so_sanh) <- NULL
print(bang_so_sanh)

# Kiem dinh dong thoi cac bien mo rong
print(linearHypothesis( model_shock, c("Shock=0","UP_Shock=0","DOWN_Shock=0"), vcov.=V_shock,test="F" ))
# Kiem dinh chan doan mo hinh Shock
print(bptest(model_shock))
print(bgtest(model_shock,order=2))
print(vif(model_shock))
# Kiem tra do ben mo hinh Shock khi loai tuan cuc doan
data_shock_nhay <- subset(data_bd,abs(R_VNI)<=nguong_R)
model_shock_nhay <- lm( AGT ~ UP + DOWN + Shock + UP_Shock + DOWN_Shock + AGT_lag1, data=data_shock_nhay )
V_shock_nhay <- NeweyWest( model_shock_nhay,lag=4,prewhite=FALSE )
print(table(data_shock_nhay$Nhom))
print(coeftest(model_shock_nhay,vcov.=V_shock_nhay))
b_sn <- coef(model_shock_nhay)
delta_sn <- unname( b_sn["DOWN_Shock"]-b_sn["UP_Shock"] )
SE_sn <- sqrt( V_shock_nhay["DOWN_Shock","DOWN_Shock"]+ V_shock_nhay["UP_Shock","UP_Shock"]- 2*V_shock_nhay["DOWN_Shock","UP_Shock"] )
t_sn <- delta_sn/SE_sn
print(data.frame( N=nobs(model_shock_nhay), Chenh_lech=delta_sn, SE_HAC=SE_sn, P_mot_phia=pt(t_sn,df=df.residual(model_shock_nhay), lower.tail=FALSE),
                  P_hai_phia=2*pt(-abs(t_sn), df=df.residual(model_shock_nhay)) ))

# Kiem tra do nhay HAC mo hinh Shock
bang_lag_shock <- data.frame()
for (k in c(2,4,8)) {
  V_k <- NeweyWest(model_shock,lag=k,prewhite=FALSE)
  SE_k <- sqrt( V_k["DOWN_Shock","DOWN_Shock"]+ V_k["UP_Shock","UP_Shock"]- 2*V_k["DOWN_Shock","UP_Shock"] )
  t_k <- delta_shock/SE_k
  bang_lag_shock <- rbind(bang_lag_shock,data.frame( Lag=k, Chenh_lech=delta_shock, SE_HAC=SE_k, P_hai_phia=2*pt(-abs(t_k), df=df.residual(model_shock)) ))
}
print(bang_lag_shock)

# HAC theo lich tuan cho mo hinh Shock
score_s <- estfun(model_shock)
lich_s <- seq(min(data_bd$Tuan), max(data_bd$Tuan),by="7 days")
score_full_s <- matrix(0,nrow=length(lich_s), ncol=ncol(score_s))
score_full_s[match(data_bd$Tuan,lich_s), ] <- score_s
S_s <- crossprod(score_full_s)
for (k in 1:4) {
  C_s <- crossprod( score_full_s[(k+1):nrow(score_full_s), ,drop=FALSE], score_full_s[1:(nrow(score_full_s)-k), ,drop=FALSE] )
  S_s <- S_s+(1-k/5)*(C_s+t(C_s))
}
X_s <- model.matrix(model_shock)
B_s <- solve(crossprod(X_s))
V_shock_lich <- B_s %*% S_s %*% B_s
dimnames(V_shock_lich) <- dimnames(V_shock)
print(coeftest(model_shock,vcov.=V_shock_lich))
SE_s_lich <- sqrt( V_shock_lich["DOWN_Shock","DOWN_Shock"]+ V_shock_lich["UP_Shock","UP_Shock"]- 2*V_shock_lich["DOWN_Shock","UP_Shock"] )
t_s_lich <- delta_shock/SE_s_lich
print(data.frame( Chenh_lech=delta_shock, SE_HAC=SE_s_lich, P_hai_phia=2*pt(-abs(t_s_lich), df=df.residual(model_shock)) ))

# Kiem tra do nhay voi nguong phan vi 75%
data_shock_q75 <- data_bd
nguong_q75 <- quantile(abs(data_bd$R_VNI),0.75)
data_shock_q75$Shock <- ifelse( abs(data_shock_q75$R_VNI)>=nguong_q75,1,0 )
data_shock_q75$UP_Shock <-
  data_shock_q75$UP*data_shock_q75$Shock
data_shock_q75$DOWN_Shock <-
  data_shock_q75$DOWN*data_shock_q75$Shock
print(nguong_q75)
print(table(data_shock_q75$Trang_thai,data_shock_q75$Shock))
model_shock_q75 <- lm( AGT ~ UP + DOWN + Shock + UP_Shock + DOWN_Shock + AGT_lag1, data=data_shock_q75 )
V_q75 <- NeweyWest( model_shock_q75,lag=4,prewhite=FALSE )
print(coeftest(model_shock_q75,vcov.=V_q75))
print(linearHypothesis( model_shock_q75, "DOWN_Shock - UP_Shock = 0", vcov.=V_q75,test="F" ))

# BIEU DO MO TA 4 TRANG THAI, KET QUA VA CHAN DOAN M3: SAU PHAN 11
# Boxplot bon trang thai, hien thi co mau va trung binh
nhom_lv <- c("Giam binh thuong","Giam manh","Tang binh thuong","Tang manh")
nhom_n <- as.integer(table(factor(data_bd$Nhom,levels=nhom_lv)))
nhom_nhan <- paste0(c("Giảm thường","Giảm mạnh","Tăng thường","Tăng mạnh"),"\n(n = ",nhom_n,")")
p_shock <- ggplot(data_bd,aes(factor(Nhom,levels=nhom_lv),AGT,fill=Nhom))+geom_hline(yintercept=0,linetype="dashed",colour="grey55")+geom_boxplot(width=.52,
                                                                                                                                                  outlier.shape=NA,alpha=.85)+geom_jitter(alpha=.22,size=1.2,colour=mau_chu,position=position_jitter(width=.12,height=0,seed=42))+stat_summary(fun=mean,geom="point",
                                                                                                                                                                                                                                                                                               shape=23,fill="white",size=2.8)+scale_x_discrete(labels=nhom_nhan)+scale_fill_manual(values=setNames(c("#E4A5A1","#B44945","#A7C9DA","#286D92"),nhom_lv))+
  labs(title="Phân bố AGT theo trạng thái thị trường",subtitle="Hình thoi trắng: trung bình; đường trong hộp: trung vị",x=NULL,y="AGT (điểm)",caption=nguon)+
  theme_bao_cao+theme(legend.position="none")
luu_hinh(p_shock,"Hinh_BDX_Shock_Boxplot.png")

# Duong phan ung M3: tach cac doan tai nguong, khong noi qua diem gian doan
# Chi ve trong khoang loi suat quan sat cua tung nhom.
duong <- data.frame()
for (nhom in nhom_lv) {
  dd <- subset(data_bd,Nhom==nhom)
  g <- data.frame(R_VNI=seq(min(dd$R_VNI),max(dd$R_VNI),length.out=100),Shock=dd$Shock[1],AGT_lag1=0,Nhom=nhom)
  g$UP <- pmax(g$R_VNI,0)
  g$DOWN <- pmax(-g$R_VNI,0)
  g$UP_Shock <- g$UP*g$Shock
  g$DOWN_Shock <- g$DOWN*g$Shock
  g$AGT_uoc_luong <- predict(model_shock,newdata=g)
  Xg <- model.matrix(delete.response(terms(model_shock)),g)
  se_g <- sqrt(pmax(0,rowSums((Xg %*% V_shock)*Xg)))
  g$Duoi <- g$AGT_uoc_luong-qt(.975,df.residual(model_shock))*se_g
  g$Tren <- g$AGT_uoc_luong+qt(.975,df.residual(model_shock))*se_g
  g$Chieu <- ifelse(g$R_VNI<0,"Giảm","Tăng")
  duong <- rbind(duong,g)
}
p_phan_ung <- ggplot(duong,aes(R_VNI,AGT_uoc_luong,group=Nhom,colour=Chieu,fill=Chieu))+geom_hline(yintercept=0,colour="grey70")+geom_vline(xintercept=c(-3,3),
                                                                                                                                            linetype="dashed",colour="grey55")+geom_ribbon(aes(ymin=Duoi,ymax=Tren),alpha=.15,colour=NA)+geom_line(linewidth=1)+scale_colour_manual(values=c("Giảm"="#B44945",
                                                                                                                                                                                                                                                                                             "Tăng"="#286D92"))+scale_fill_manual(values=c("Giảm"="#B44945","Tăng"="#286D92"))+labs(title="Phản ứng ước lượng theo cường độ biến động",
                                                                                                                                                                                                                                                                                                                                                                                    subtitle="Mô hình M3 · AGT tuần trước = 0 · Dải tin cậy HAC 95%",x="Lợi suất log VN-Index (%)",y="AGT ước lượng (điểm)",caption=nguon)+theme_bao_cao
luu_hinh(p_phan_ung,"Hinh_BDX_Shock_Phan_ung.png")

# Khoang tin cay ba kiem dinh M3
h <- bang_shock
h$Ten <- factor(h$Kiem_dinh,levels=rev(h$Kiem_dinh),labels=rev(c("Tuần bình thường","Tuần biến động lớn","Chênh lệch hai trạng thái")))
p_ci <- ggplot(h,aes(Chenh_lech,Ten))+geom_vline(xintercept=0,linetype="dashed",colour="grey55")+geom_segment(aes(x=CI_duoi,xend=CI_tren,yend=Ten),colour="#286D92",
                                                                                                              linewidth=.9)+geom_point(colour="#286D92",size=3)+labs(title="Bất đối xứng theo cường độ biến động",subtitle="Ước lượng và khoảng tin cậy HAC 95%",
                                                                                                                                                                     x="Điểm AGT / điểm phần trăm lợi suất",y=NULL,caption=nguon)+theme_bao_cao
luu_hinh(p_ci,"Hinh_BDX_Shock_CI.png",8,3.7)

# Phu luc: AGT quan sat va uoc luong trong mau M3
fit <- data_bd
fit$Uoc_luong <- fitted(model_shock)
fit$Doan <- cumsum(c(TRUE,as.numeric(diff(fit$Tuan))!=7))
p6 <- ggplot(fit,aes(Tuan,group=Doan))+geom_line(aes(y=AGT,colour="Quan sát"),linewidth=.45)+geom_line(aes(y=Uoc_luong,colour="Ước lượng M3"),linewidth=.65)+
  scale_colour_manual(values=c("Quan sát"="#9BAAB4","Ước lượng M3"="#286D92"))+scale_x_date(date_breaks="1 year",date_labels="%Y")+
  labs(title="AGT quan sát và ước lượng trong mẫu",subtitle="Không phải dự báo ngoài mẫu",x=NULL,y="AGT (điểm)",caption=nguon)+theme_bao_cao
luu_hinh(p6,"Hinh_BDX_6_Thuc_te_Uoc_luong.png")

# Phu luc: chan doan OLS mo hinh M3
png(file.path(thu_muc,"Chan_doan_Shock.png"),width=2700,height=2000,res=300,bg="white")
par(mfrow=c(2,2),mar=c(4,4,2,1),col="#286D92")
plot(model_shock)
dev.off()

# PHAN 12: KIEM TRA DO BEN THEO PROXY THAY THE
# Danh sach tep (tep goc chung khoan, khong ghi de)
chat_luong <- data.frame()
bang_proxy <- data.frame()
he_so_proxy <- data.frame()
data_proxy <- data_bd[,c('Tuan','R_VNI','UP','DOWN','Shock','UP_Shock','DOWN_Shock')]

# Kiem tra, tao AGT tren lich day du, ghep cung mau, hoi quy HAC
for (ten in names(tep_proxy)) {
  g <- read.csv(tep_proxy[[ten]],skip=1,stringsAsFactors=FALSE)
  stopifnot(ncol(g)==2)
  names(g) <- c('Tuan','GT')
  g$Tuan <- as.Date(g$Tuan)
  g$GT <- as.numeric(as.character(g$GT))
  g <- g[order(g$Tuan), ]
  stopifnot(!anyNA(g), !anyDuplicated(g$Tuan), all(diff(g$Tuan)==7), all(g$GT>=0 & g$GT<=100), identical(g$Tuan,ck$Tuan))
  chat_luong <- rbind(chat_luong,data.frame(Proxy=ten,N=nrow(g), So_0=sum(g$GT==0),Ty_le_0=mean(g$GT==0),Min=min(g$GT),Max=max(g$GT),SD=sd(g$GT)))
  g$AGT <- NA_real_
  for (i in 5:nrow(g)) g$AGT[i] <- g$GT[i]-mean(g$GT[(i-4):(i-1)])
  g$AGT_lag1 <- c(NA,head(g$AGT,-1))
  d <- merge(data_proxy[,c('Tuan','R_VNI','UP','DOWN','Shock','UP_Shock','DOWN_Shock')], g[,c('Tuan','AGT','AGT_lag1')],by='Tuan',all.x=TRUE)
  stopifnot(identical(d$Tuan,data_bd$Tuan), all(complete.cases(d)))
  data_proxy[[paste0('AGT_',ten)]] <- d$AGT
  data_proxy[[paste0('AGT_lag1_',ten)]] <- d$AGT_lag1
  m <- lm(AGT ~ UP + DOWN + Shock + UP_Shock + DOWN_Shock + AGT_lag1,data=d)
  v <- NeweyWest(m,lag=4,prewhite=FALSE)
  h <- coeftest(m,vcov.=v)
  he_so_proxy <- rbind(he_so_proxy,data.frame(Proxy=ten,Bien=rownames(h),He_so=h[,1],SE=h[,2],P=h[,4],row.names=NULL))
  # Chuan hoa theo SD AGT cua cung mau; giu nguyen p-value
  L <- rbind(Binh_thuong=c(0,-1,1,0,0,0,0), Bien_dong_lon=c(0,-1,1,0,-1,1,0), Chenh_lech=c(0,0,0,0,-1,1,0))
  colnames(L) <- names(coef(m))
  e <- as.vector(L %*% coef(m)); se <- sqrt(diag(L %*% v %*% t(L)))
  q <- qt(.975,df.residual(m)); s <- sd(d$AGT)
  bang_proxy <- rbind(bang_proxy,data.frame(Proxy=ten,Kiem_dinh=rownames(L),N=nobs(m), He_so=e,SE=se,P_hai_phia=2*pt(-abs(e/se),df.residual(m)), CI_duoi=e-q*se,
                                            CI_tren=e+q*se,SD_AGT=s, He_so_chuan=e/s,CI_duoi_chuan=(e-q*se)/s,CI_tren_chuan=(e+q*se)/s,row.names=NULL))
}
print(chat_luong); print(bang_proxy)

# PHAN 13: BANG TONG HOP PHUC VU BAO CAO
bang_bon_nhom <- aggregate(cbind(AGT,GT,R_VNI) ~ Nhom,data=data_bd,FUN=mean)
bang_bon_nhom$SD_AGT <- aggregate(AGT ~ Nhom,data=data_bd,FUN=sd)$AGT
bang_bon_nhom$N <- as.integer(table(factor(data_bd$Nhom,levels=bang_bon_nhom$Nhom)))
bang_VIF_shock <- data.frame(Bien=names(vif(model_shock)),VIF=as.numeric(vif(model_shock)))

# HAC cho ca ba mo hinh, cung quy uoc sai so chuan
bang_he_so_3 <- data.frame()
for (ten in names(mo_hinh_mo_rong)) {
  m <- mo_hinh_mo_rong[[ten]]
  h <- coeftest(m,vcov.=NeweyWest(m,lag=4,prewhite=FALSE))
  bang_he_so_3 <- rbind(bang_he_so_3,data.frame(Mo_hinh=ten,Bien=rownames(h),He_so=h[,1],SE_HAC=h[,2],P_hai_phia=h[,4],row.names=NULL))
}
bang_chan_doan_3 <- data.frame(Mo_hinh=names(mo_hinh_mo_rong),BP=sapply(mo_hinh_mo_rong,function(m) bptest(m)$p.value),BG=sapply(mo_hinh_mo_rong,
                                                                                                                                 function(m) bgtest(m,order=2)$p.value))
bang_do_ben_shock <- data.frame(Kiem_tra=c("Chinh","Loai cuc doan","HAC lag 2","HAC lag 8","HAC lich tuan","Q75"),N=c(nobs(model_shock),nobs(model_shock_nhay),
                                                                                                                      rep(nobs(model_shock),4)),He_so=c(delta_shock,delta_sn,delta_shock,delta_shock,delta_shock,unname(coef(model_shock_q75)["DOWN_Shock"]-coef(model_shock_q75)["UP_Shock"])))
bang_do_ben_shock$P_hai_phia <- c(p_shock_2,2*pt(-abs(t_sn),df.residual(model_shock_nhay)),bang_lag_shock$P_hai_phia[1],bang_lag_shock$P_hai_phia[3],
                                  2*pt(-abs(t_s_lich),df.residual(model_shock)),linearHypothesis(model_shock_q75,"DOWN_Shock - UP_Shock = 0",vcov.=V_q75,test="F")[2,"Pr(>F)"])
print(bang_bon_nhom)
print(bang_he_so_3)
print(bang_do_ben_shock)

# KIEM TRA DO BEN VOI CUA SO AGT 8 TUAN
data_agt8 <- data_week
data_agt8$AGT8 <- NA_real_
# Tinh AGT8 tren lich tuan day du
for (i in 9:nrow(data_agt8)) {
  data_agt8$AGT8[i] <- data_agt8$GT[i]-mean(data_agt8$GT[(i-8):(i-1)])
}
data_agt8$AGT8_lag1 <- c(NA,head(data_agt8$AGT8,-1))
# Tao cac bien tuong tac
data_agt8$Shock <- ifelse(abs(data_agt8$R_VNI)>=3,1,0)
data_agt8$UP_Shock <- data_agt8$UP*data_agt8$Shock
data_agt8$DOWN_Shock <- data_agt8$DOWN*data_agt8$Shock

# Loc mau chung cho AGT4 va AGT8
bien_agt8 <- c("AGT","AGT_lag1","AGT8","AGT8_lag1","UP","DOWN","Shock","UP_Shock","DOWN_Shock")
data_agt8 <- data_agt8[complete.cases(data_agt8[,bien_agt8]), ]
print(nrow(data_agt8))
print(range(data_agt8$Tuan))
# Uoc luong M2 va M3 tren cung mau
model_m2_4 <- lm(AGT ~ UP + DOWN + AGT_lag1,data=data_agt8)
model_m2_8 <- lm(AGT8 ~ UP + DOWN + AGT8_lag1,data=data_agt8)
model_m3_4 <- lm(AGT ~ UP + DOWN + Shock + UP_Shock + DOWN_Shock + AGT_lag1,data=data_agt8)
model_m3_8 <- lm(AGT8 ~ UP + DOWN + Shock + UP_Shock + DOWN_Shock + AGT8_lag1,data=data_agt8)
# Tong hop cac to hop he so va kiem dinh HAC
kiem_dinh_agt <- function(m,L,ten,kiem_dinh,k=4) {
  V <- NeweyWest(m,lag=k,prewhite=FALSE)
  h <- unname(sum(L*coef(m)))
  se <- sqrt(as.numeric(t(L)%*%V%*%L))
  t <- h/se
  q <- qt(0.975,df.residual(m))
  data.frame(Mo_hinh=ten,Kiem_dinh=kiem_dinh,N=nobs(m),Lag=k,He_so=h,SE_HAC=se,t_value=t,P_hai_phia=2*pt(-abs(t),df.residual(m)),CI_duoi=h-q*se,CI_tren=h+q*se)
}

# Vector trong so cua cac kiem dinh
L_m2 <- c(0,-1,1,0)
L_m3_0 <- c(0,-1,1,0,0,0,0)
L_m3_1 <- c(0,-1,1,0,-1,1,0)
L_m3_c <- c(0,0,0,0,-1,1,0)
# Kiem dinh tren cung mau nghien cuu
bang_agt8 <- rbind(
  kiem_dinh_agt(model_m2_4,L_m2,"M2_AGT4","DOWN-UP"),
  kiem_dinh_agt(model_m2_8,L_m2,"M2_AGT8","DOWN-UP"),
  kiem_dinh_agt(model_m3_4,L_m3_0,"M3_AGT4","Binh thuong"),
  kiem_dinh_agt(model_m3_8,L_m3_0,"M3_AGT8","Binh thuong"),
  kiem_dinh_agt(model_m3_4,L_m3_1,"M3_AGT4","Bien dong lon"),
  kiem_dinh_agt(model_m3_8,L_m3_1,"M3_AGT8","Bien dong lon"),
  kiem_dinh_agt(model_m3_4,L_m3_c,"M3_AGT4","Chenh lech hai vung"),
  kiem_dinh_agt(model_m3_8,L_m3_c,"M3_AGT8","Chenh lech hai vung")
)
print(bang_agt8)

# Kiem tra do nhay HAC cua AGT8
bang_agt8_lag <- data.frame()
for (k in c(2,4,8)) {
  bang_agt8_lag <- rbind(bang_agt8_lag,
                         kiem_dinh_agt(model_m2_8,L_m2,"M2_AGT8","DOWN-UP",k),
                         kiem_dinh_agt(model_m3_8,L_m3_c,"M3_AGT8","Chenh lech hai vung",k))
}
print(bang_agt8_lag)
# HIEU CHINH HOLM CHO CAC PROXY THAY THE
bang_holm <- subset(bang_proxy,Kiem_dinh=="Chenh_lech" & Proxy!="CK")
bang_holm$P_Holm <- p.adjust(bang_holm$P_hai_phia,method="holm")
print(bang_holm[,c("Proxy","He_so","P_hai_phia","P_Holm")])

# BIEU DO KIEM TRA DO BEN THEO PROXY: SAU PHAN 13
# Proxy thay the
hinh_proxy <- subset(bang_proxy,Kiem_dinh=="Chenh_lech")
hinh_proxy$Ten <- factor(hinh_proxy$Proxy,levels=c("VNI","HN","TT","CP","CK"),labels=c("VN-Index (tham khảo)","Chứng khoán hôm nay","Thị trường chứng khoán",
                                                                                       "Cổ phiếu","Chứng khoán (chính)"))
p_proxy <- ggplot(hinh_proxy,aes(He_so_chuan,Ten))+geom_vline(xintercept=0,linetype="dashed",colour="grey55")+geom_segment(aes(x=CI_duoi_chuan,xend=CI_tren_chuan,
                                                                                                                               yend=Ten),colour="#286D92",linewidth=.9)+geom_point(colour="#286D92",size=3)+labs(title="Độ bền theo thước đo sự chú ý",
                                                                                                                                                                                                                 subtitle="Chênh lệch độ dốc giữa hai vùng · HAC 95%",x="Độ lệch chuẩn AGT / điểm phần trăm lợi suất",y=NULL,caption=nguon)+theme_bao_cao
luu_hinh(p_proxy,"Hinh_BDX_Proxy.png",8,4.3)

# PHAN 14: XUAT FILE VA KIEM TRA TAI LAP
write.csv(data_week,file.path(thu_muc, "DATA_BDX_week_all.csv"),row.names=FALSE)
write.csv(data_bd,file.path(thu_muc, "DATA_BDX_nghien_cuu.csv"),row.names=FALSE)
write.csv(thongke,file.path(thu_muc, "Bang_BDX_thong_ke.csv"),row.names=FALSE)
write.csv(ma_tran,file.path(thu_muc, "Bang_BDX_tuong_quan.csv"))
write.csv(bang_trang_thai,file.path(thu_muc, "Bang_BDX_trang_thai.csv"),row.names=FALSE)
write.csv(bang_nam,file.path(thu_muc, "Bang_BDX_theo_nam.csv"),row.names=FALSE)
write.csv(data_bd,file.path(thu_muc, "DATA_BDX_ket_qua.csv"),row.names=FALSE)
write.csv(bang_mohinh,file.path(thu_muc, "Bang_BDX_so_sanh_mo_hinh.csv"),row.names=FALSE)
write.csv(bang_HAC,file.path(thu_muc, "Bang_BDX_he_so_HAC.csv"),row.names=FALSE)
write.csv(bang_bat_doi_xung,file.path(thu_muc, "Bang_BDX_kiem_dinh_DOWN_UP.csv"),row.names=FALSE)
write.csv(bang_kiem_dinh_tuyen_tinh,file.path(thu_muc, "Bang_BDX_kiem_dinh_tuyen_tinh.csv"),row.names=FALSE)
write.csv(bang_VIF,file.path(thu_muc, "Bang_BDX_VIF.csv"),row.names=FALSE)
write.csv(data.frame(Kiem_dinh=c("Breusch-Pagan","Breusch-Godfrey bac 2"),P_value=c(bptest(model_bd)$p.value,bgtest(model_bd,order=2)$p.value)),file.path(thu_muc,
                                                                                                                                                          "Bang_BDX_chan_doan.csv"),row.names=FALSE)
write.csv(chat_luong,file.path(thu_muc, "Bang_BDX_chat_luong_proxy.csv"),row.names=FALSE)
write.csv(bang_proxy,file.path(thu_muc, "Bang_BDX_kiem_dinh_proxy.csv"),row.names=FALSE)
write.csv(he_so_proxy,file.path(thu_muc, "Bang_BDX_he_so_proxy.csv"),row.names=FALSE)
write.csv(data_proxy,file.path(thu_muc, "DATA_BDX_proxy.csv"),row.names=FALSE)
write.csv(bang_bon_nhom,file.path(thu_muc,"Bang_BDX_bon_trang_thai.csv"),row.names=FALSE)
write.csv(bang_VIF_shock,file.path(thu_muc,"Bang_BDX_VIF_Shock.csv"),row.names=FALSE)
write.csv(bang_he_so_3,file.path(thu_muc,"Bang_BDX_he_so_3_mo_hinh.csv"),row.names=FALSE)
write.csv(bang_chan_doan_3,file.path(thu_muc,"Bang_BDX_chan_doan_3_mo_hinh.csv"),row.names=FALSE)
write.csv(bang_do_ben_shock,file.path(thu_muc,"Bang_BDX_do_ben_Shock.csv"),row.names=FALSE)
write.csv(bang_shock,file.path(thu_muc,"Bang_BDX_kiem_dinh_Shock.csv"),row.names=FALSE)
write.csv(bang_so_sanh,file.path(thu_muc,"Bang_BDX_so_sanh_3_mo_hinh.csv"),row.names=FALSE)
write.csv(bang_anh_huong,file.path(thu_muc,"Bang_BDX_anh_huong.csv"),row.names=FALSE)
write.csv(bang_lag,file.path(thu_muc,"Bang_BDX_lag_HAC.csv"),row.names=FALSE)
write.csv(bang_lag_shock,file.path(thu_muc,"Bang_BDX_lag_HAC_Shock.csv"),row.names=FALSE)
write.csv(bang_agt8,file.path(thu_muc,"Bang_BDX_do_ben_AGT8.csv"),row.names=FALSE)
write.csv(bang_agt8_lag,file.path(thu_muc,"Bang_BDX_do_ben_AGT8_lag.csv"),row.names=FALSE)
write.csv(bang_holm,file.path(thu_muc,"Bang_BDX_Holm.csv"),row.names=FALSE)
# Doi chieu proxy CK voi mo hinh M3 tren cung mau
stopifnot(isTRUE(all.equal(bang_proxy$He_so[bang_proxy$Proxy=="CK" & bang_proxy$Kiem_dinh=="Chenh_lech"],delta_shock,tolerance=1e-9)))
print(bang_so_sanh)
print(bang_shock)
print(subset(bang_proxy,Kiem_dinh=="Chenh_lech"))
writeLines(c(paste("Nguon gia:",nguon_gia),"Du lieu ngay goc: VNDIRECT"),file.path(thu_muc,"Nguon_du_lieu.txt"))
print(sessionInfo())
cat("Hoan thanh. Ket qua nam trong:",normalizePath(thu_muc),"\n")
