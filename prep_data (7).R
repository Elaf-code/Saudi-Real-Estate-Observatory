# ==============================================================================
# prep_data.R (v8)
# ==============================================================================

options(scipen = 999)

library(dplyr)
library(readr)
library(stringr)
library(ranger)

# ------------------------------------------------------------------------------
# 1. دوال التوحيد والتنظيف
# ------------------------------------------------------------------------------

normalize_city_ar <- function(x) {
  x_clean <- str_squish(as.character(x))
  dplyr::case_when(
    is.na(x_clean) | x_clean == "" ~ NA_character_,
    str_detect(x_clean, regex("^(riyadh|الرياض)$", ignore_case = TRUE)) ~ "الرياض",
    str_detect(x_clean, regex("^(jeddah|جدة|جده)$", ignore_case = TRUE)) ~ "جدة",
    str_detect(x_clean, regex("^(dammam|الدمام)$", ignore_case = TRUE)) ~ "الدمام",
    str_detect(x_clean, regex("^(al khobar|khobar|الخبر)$", ignore_case = TRUE)) ~ "الخبر",
    str_detect(x_clean, regex("^(makkah|مكة|مكة المكرمة)$", ignore_case = TRUE)) ~ "مكة المكرمة",
    str_detect(x_clean, regex("^(madinah|medina|المدينة|المدينة المنورة)$", ignore_case = TRUE)) ~ "المدينة المنورة",
    str_detect(x_clean, regex("^(abha|ابها|أبها)$", ignore_case = TRUE)) ~ "أبها",
    str_detect(x_clean, regex("^(taif|الطائف)$", ignore_case = TRUE)) ~ "الطائف",
    str_detect(x_clean, regex("^(khamis mushait|خميس مشيط)$", ignore_case = TRUE)) ~ "خميس مشيط",
    str_detect(x_clean, regex("^(jizan|jazan|جازان|جيزان)$", ignore_case = TRUE)) ~ "جازان",
    str_detect(x_clean, regex("^(abu arish|ابو عريش|أبو عريش)$", ignore_case = TRUE)) ~ "أبو عريش",
    str_detect(x_clean, regex("^(dhahran|الظهران)$", ignore_case = TRUE)) ~ "الظهران",
    str_detect(x_clean, regex("^(jubail|الجبيل)$", ignore_case = TRUE)) ~ "الجبيل",
    str_detect(x_clean, regex("^(buraidah|بريدة)$", ignore_case = TRUE)) ~ "بريدة",
    str_detect(x_clean, regex("^(unaizah|عنيزة)$", ignore_case = TRUE)) ~ "عنيزة",
    str_detect(x_clean, regex("^(tabuk|تبوك)$", ignore_case = TRUE)) ~ "تبوك",
    str_detect(x_clean, regex("^(hail|حائل)$", ignore_case = TRUE)) ~ "حائل",
    str_detect(x_clean, regex("^(najran|نجران)$", ignore_case = TRUE)) ~ "نجران",
    str_detect(x_clean, regex("^(al baha|الباحة)$", ignore_case = TRUE)) ~ "الباحة",
    str_detect(x_clean, regex("^(hofuf|الهفوف)$", ignore_case = TRUE)) ~ "الهفوف",
    str_detect(x_clean, regex("^(diriyah|الدرعية)$", ignore_case = TRUE)) ~ "الدرعية",
    str_detect(x_clean, regex("^(zulfi|الزلفي)$", ignore_case = TRUE)) ~ "الزلفي",
    str_detect(x_clean, regex("^(majmaah|المجمعة)$", ignore_case = TRUE)) ~ "المجمعة",
    str_detect(x_clean, regex("^(hafr al batin|حفر الباطن)$", ignore_case = TRUE)) ~ "حفر الباطن",
    str_detect(x_clean, regex("^(kharj|الخرج)$", ignore_case = TRUE)) ~ "الخرج",
    TRUE ~ x_clean
  )
}

# توحيد أسماء الأحياء وترجمتها: لإضافة حي أضف "الاسم العربي"="English Name" بدون كلمة حي
DIST_AR_EN <- c(
  # الرياض
  "الملقا"="Al Malqa","النرجس"="Al Narjis","العارض"="Al Arid","الياسمين"="Al Yasmin","الصحافة"="Al Sahafa",
  "العقيق"="Al Aqiq","حطين"="Hittin","الندى"="Al Nada","الربيع"="Al Rabi","القيروان"="Al Qairawan",
  "النخيل"="Al Nakhil","العليا"="Al Olaya","السليمانية"="Al Sulimaniyah","الورود"="Al Wurud","الملز"="Al Malaz",
  "المروج"="Al Muruj","المرسلات"="Al Mursalat","النزهة"="Al Nuzha","المصيف"="Al Masif","التعاون"="Al Taawun",
  "الازدهار"="Al Izdihar","الغدير"="Al Ghadeer","النفل"="Al Nafal","الوادي"="Al Wadi","الرائد"="Al Raed",
  "الرحمانية"="Al Rahmaniyah","المحمدية"="Al Muhammadiyah","المعذر"="Al Maathar","المعذر الشمالي"="Al Maathar North",
  "أم الحمام"="Umm Al Hamam","قرطبة"="Qurtubah","اليرموك"="Al Yarmouk","المونسية"="Al Munsiyah","الرمال"="Al Rimal",
  "إشبيلية"="Ishbiliyah","الحمراء"="Al Hamra","الروضة"="Al Rawdah","القدس"="Al Quds","النهضة"="Al Nahda",
  "غرناطة"="Ghirnatah","الشهداء"="Al Shuhada","الخليج"="Al Khaleej","الملك فيصل"="King Faisal","الملك فهد"="King Fahd",
  "الملك عبدالله"="King Abdullah","الملك عبدالعزيز"="King Abdulaziz","الأندلس"="Al Andalus","النظيم"="Al Nadhim",
  "الجنادرية"="Al Janadriyah","الجزيرة"="Al Jazirah","الجرادية"="Al Jaradiyah","السلي"="Al Sulay","الفيحاء"="Al Fayha",
  "النسيم"="Al Naseem","النسيم الشرقي"="Al Naseem East","النسيم الغربي"="Al Naseem West","الريان"="Al Rayyan",
  "الروابي"="Al Rawabi","السعادة"="Al Saadah","المنار"="Al Manar","الربوة"="Al Rabwah","الشفا"="Al Shifa",
  "بدر"="Badr","المنصورية"="Al Mansouriyah","العزيزية"="Al Aziziyah","الدار البيضاء"="Al Dar Al Baida",
  "المروة"="Al Marwah","الحزم"="Al Hazm","أحد"="Uhud","عكاظ"="Okaz","شبرا"="Shubra","السويدي"="Al Suwaidi",
  "السويدي الغربي"="Al Suwaidi West","ظهرة لبن"="Dhahrat Laban","لبن"="Laban","طويق"="Tuwaiq","نمار"="Namar",
  "ضاحية نمار"="Dahiyat Namar","ظهرة نمار"="Dhahrat Namar","ظهيرة نامر"="Dhahrat Namar","العريجاء"="Al Uraija",
  "العريجاء الغربية"="Al Uraija West","العريجاء الوسطى"="Al Uraija Central","البديعة"="Al Badiah",
  "ظهرة البديعة"="Dhahrat Al Badiah","سلطانة"="Sultanah","عليشة"="Olaisha","الناصرية"="Al Nasiriyah",
  "المهدية"="Al Mahdiyah","عرقة"="Irqah","الخزامى"="Al Khuzama","بنبان"="Banban","المعيزلة"="Al Muayzilah",
  "منفوحة"="Manfuhah","البطحاء"="Al Batha","الديرة"="Al Dirah","المربع"="Al Murabba","الفوطة"="Al Futah",
  "الوزارات"="Al Wizarat","الضباط"="Al Dhubbat","الزهور"="Al Zuhur","السلام"="Al Salam","المناخ"="Al Manakh",
  "الدريهمية"="Al Duraihimiyah","الزهرة"="Al Zahrah","المعلمين الغربي"="Al Muallimin West","البيان"="Al Bayan",
  "الفلاح"="Al Falah","الواحة"="Al Waha","صلاح الدين"="Salah Al Din","الفاروق"="Al Farouq","النموذجية"="Al Namudhajiyah",
  "المشرق"="Al Mashriq","الراجحي"="Al Rajhi",
  # جدة
  "السلامة"="Al Salamah","الشاطئ"="Al Shati","الزهراء"="Al Zahra","الصفا"="Al Safa","البوادي"="Al Bawadi",
  "البغدادية"="Al Baghdadiyah","أبحر"="Obhur","أبحر الشمالية"="Obhur North","أبحر الجنوبية"="Obhur South",
  "الفيصلية"="Al Faisaliyah","الخالدية"="Al Khalidiyah","السامر"="Al Samer","الأجواد"="Al Ajwad","المنتزه"="Al Muntazah",
  "الحمدانية"="Al Hamdaniyah","الصالحية"="Al Salhiyah","الماجد"="Al Majid","الكوثر"="Al Kawthar","الياقوت"="Al Yaqout",
  "اللؤلؤ"="Al Lulu","الفنار"="Al Fanar","طيبة"="Taibah","الرحاب"="Al Rehab","النعيم"="Al Naeem",
  "الثغر"="Al Thaghr","الوزيرية"="Al Waziriyah","البلد"="Al Balad","الأمير فواز"="Prince Fawaz","المرجان"="Al Murjan",
  "البساتين"="Al Basateen","الشرفية"="Al Sharafiyah","الرويس"="Al Ruwais","مشرفة"="Mishrifah","الجامعة"="Al Jamiah",
  "الواجهة البحرية"="Waterfront","الأمير عبدالمجيد"="Prince Abdulmajeed","السنابل"="Al Sanabil","أم السلم"="Umm Al Salam",
  # الدمام والخبر والظهران
  "الفردوس"="Al Firdaws","أحد الجديد"="Uhud Al Jadid","الشعلة"="Al Shulah","الأنوار"="Al Anwar","الأمانة"="Al Amanah",
  "النور"="Al Noor","الطبيشي"="Al Tubayshi","الجلوية"="Al Jalawiyah","العدامة"="Al Adamah","المزروعية"="Al Mazruiyah",
  "الراكة"="Al Rakah","الراكة الشمالية"="Al Rakah North","الراكة الجنوبية"="Al Rakah South","العقربية"="Al Aqrabiyah",
  "الثقبة"="Al Thuqbah","اليرموك الشرقي"="Al Yarmouk East","الحزام الذهبي"="Golden Belt","الحزام الأخضر"="Green Belt",
  "التحلية"="Al Tahliyah","الجسر"="Al Jisr","العليا الخبر"="Al Olaya","قرطبة الخبر"="Qurtubah",
  "الدوحة"="Al Dawhah","الدانة"="Al Dana",
  # مكة والمدينة ومدن أخرى
  "العوالي"="Al Awali","الشوقية"="Al Shawqiyah","بطحاء قريش"="Batha Quraish","العزيزية الشمالية"="Al Aziziyah North",
  "قباء"="Quba","العريض"="Al Uraydh","الخالدية الشمالية"="Al Khalidiyah North",
  # أحياء إضافية من ملفات البيانات
  "أبرق الرغامة"="Abraq Al Raghamah",
  "أبها الجديدة"="New Abha",
  "أبو سبعة"="Abu Sabah",
  "أبو موسى الأشعري"="Abu Musa Al Ashari",
  "أجا"="Aja",
  "أرامكو السعودية"="Saudi Aramco",
  "الأمل"="Al Amal",
  "الأثير"="Al Atheer",
  "الأجاويد"="Al Ajaweed",
  "الأساملة"="Al Asamilah",
  "الإسكان"="Al Iskan",
  "الأشرفية"="Al Ashrafiyah",
  "الأصالة"="Al Asalah",
  "الأمن"="Al Amn",
  "الأمواج"="Al Amwaj",
  "الأمير فواز الجنوبي"="Prince Fawaz South",
  "الأمير فواز الشمالي"="Prince Fawaz North",
  "البحر"="Al Bahr",
  "البحيرة"="Al Buhayrah",
  "البركة"="Al Barakah",
  "البرية"="Al Bariyah",
  "البريكة"="Al Buraikah",
  "البستان"="Al Bustan",
  "البشائر"="Al Bashaer",
  "البشر"="Al Bishr",
  "البصر"="Al Basar",
  "البغدادية الشرقية"="Al Baghdadiyah East",
  "البلقاء"="Al Balqa",
  "البندرية"="Al Bandariyah",
  "البيضاء"="Al Baida",
  "الجال"="Al Jal",
  "الجامعيين"="Al Jamiayin",
  "الجصة"="Al Jassah",
  "الجوهرة"="Al Jawharah",
  "الحائر"="Al Hair",
  "الحمر"="Al Humr",
  "الحمراء وأم الجود"="Al Hamra and Umm Al Joud",
  "الخبر الشمالية"="Al Khobar North",
  "الخبيبية"="Al Khubaybiyah",
  "الخزان"="Al Khazzan",
  "الخور"="Al Khor",
  "الدرعية الجديدة"="New Diriyah",
  "الدفاع"="Al Difa",
  "الدوحة الجنوبية"="Al Dawhah South",
  "الديرة القديمة"="Old Dirah",
  "الرابية"="Al Rabiyah",
  "الراشدية"="Al Rashidiyah",
  "الرجاء"="Al Raja",
  "الرحبة"="Al Rahbah",
  "الرفيعة"="Al Rafiah",
  "الركوبة"="Al Rakubah",
  "الرمانة"="Al Rummanah",
  "الروغاني"="Al Rughani",
  "الرياض"="Al Riyadh",
  "الزاهر"="Al Zahir",
  "الزبارة"="Al Zubarah",
  "الزرقاء"="Al Zarqa",
  "الزمرد"="Al Zumurrud",
  "الساحل"="Al Sahil",
  "السد"="Al Sadd",
  "السفارات"="Diplomatic Quarter",
  "السفن"="Al Sufun",
  "السكب"="Al Sakb",
  "السكة الحديدية"="Railway District",
  "السويس"="Al Suways",
  "السويس 1"="Al Suways 1",
  "السويس 2"="Al Suways 2",
  "السويفلة"="Al Suwayflah",
  "السيح"="Al Saih",
  "السيف"="Al Saif",
  "الشاطئ الشرقي"="Al Shati East",
  "الشاطئ الغربي"="Al Shati West",
  "الشراع"="Al Shiraa",
  "الشرق"="Al Sharq",
  "الشفق"="Al Shafaq",
  "الشقة"="Al Shiqqah",
  "الشماس"="Al Shammas",
  "الشميسي"="Al Shumaisi",
  "الصباخ"="Al Sabakh",
  "الصدفة"="Al Sadafah",
  "الصواري"="Al Sawari",
  "الضباب"="Al Dabab",
  "الطريف الجديدة"="New Turaif",
  "الظفير"="Al Dhafir",
  "العكيشية"="Al Ukayshiyah",
  "العمرة الجديدة"="Al Umrah Al Jadidah",
  "العمرة"="Al Umrah",
  "العود"="Al Oud",
  "الغزالة"="Al Ghazalah",
  "الغنامية"="Al Ghannamiyah",
  "الفاخرية"="Al Fakhriyah",
  "الفرسان"="Al Fursan",
  "الفرنسية الشرقية"="East French District",
  "الفروسية"="Al Furusiyah",
  "الفهد"="Al Fahd",
  "القادسية"="Al Qadisiyah",
  "القاع البارد"="Al Qa Al Barid",
  "القبلتين"="Al Qiblatayn",
  "القرى"="Al Qura",
  "القريقر"="Al Quraiqir",
  "القرينة"="Al Qurainah",
  "القشلة"="Al Qishlah",
  "القصور"="Al Qusur",
  "القصيعة"="Al Qusayah",
  "القويع"="Al Quwaya",
  "الكعكية"="Al Kaakiyah",
  "الكورنيش"="Corniche",
  "الليث"="Al Lith",
  "المؤتمرات"="Al Mutamarat",
  "المدينة الرياضية"="Sports City",
  "المدينة الصناعية الثانية"="Second Industrial City",
  "المدينة الصناعية الجديدة"="New Industrial City",
  "المروج ب"="Al Muruj B",
  "المطار"="Airport District",
  "المطار القديم"="Old Airport",
  "المغرزات"="Al Mughrazat",
  "الملك"="Al Malik",
  "الملك خالد"="King Khalid",
  "المنتزه الشرقي"="Al Muntazah East",
  "المنصورة"="Al Mansourah",
  "المنطقة الصناعية"="Industrial Area",
  "المنطقة الصناعية الثانية"="Second Industrial Area",
  "المنهل"="Al Manhal",
  "المهدج"="Al Mahdaj",
  "الموطأ"="Al Muwatta",
  "النازية"="Al Naziyah",
  "النايفية"="Al Nayfiyah",
  "النصار"="Al Nassar",
  "النقرة"="Al Naqrah",
  "النوارية"="Al Nuwariyah",
  "النورس"="Al Nawras",
  "الهدا"="Al Hada",
  "الهدراء"="Al Hadra",
  "الهدى"="Al Huda",
  "الهلالية"="Al Hilaliyah",
  "الهياثم"="Al Hayathim",
  "واسط"="Wasit",
  "الوسام"="Al Wisam",
  "الوسيطاء"="Al Wusayta",
  "الوشام"="Al Wisham",
  "الوشحاء"="Al Washha",
  "الوفاء"="Al Wafa",
  "الوقف"="Al Waqf",
  "الوهلان"="Al Wahlan",
  "اليحيى"="Al Yahya",
  "اليمامة"="Al Yamamah",
  "أم الحمام الشرقي"="Umm Al Hamam East",
  "أم الحمام الغربي"="Umm Al Hamam West",
  "أم حبلين"="Umm Hablain",
  "أم سليم"="Umm Saleem",
  "بحرة"="Bahrah",
  "بريمان"="Briman",
  "بني بياضة"="Bani Bayadah",
  "بني مالك"="Bani Malik",
  "أبو سحبل"="Abu Sahbal",
  "ثول"="Thuwal",
  "جامعة الأميرة نورة"="Princess Nourah University",
  "جامعة الدمام"="Dammam University",
  "جبرة"="Jabrah",
  "جرير"="Jarir",
  "جلمودة"="Jalmudah",
  "جنوب منسوبي التعليم"="Education Staff South",
  "جواثا"="Jawatha",
  "الشرفة"="Al Shurfah",
  "دارين"="Darin",
  "ديراب"="Dirab",
  "ذلالة"="Dhalalah",
  "رماح"="Rumah",
  "سدرة"="Sidrah",
  "سكن المدينة العسكرية"="Military City Housing",
  "شخيب"="Shakhib",
  "شوران"="Shawran",
  "ضاحية الملك فهد"="King Fahd Suburb",
  "عبدالله فؤاد"="Abdullah Fuad",
  "عريض"="Uraydh",
  "عريعرة"="Urairah",
  "عين الذيب"="Ain Al Dhib",
  "غبيرة"="Ghubairah",
  "غرب النابية"="West Al Nabiyah",
  "قصر الخليج"="Qasr Al Khaleej",
  "قلعة مخيط"="Qalat Mukhayt",
  "قنبورة"="Qanburah",
  "مختارة"="Mukhtarah",
  "مخطط الدخل المحدود"="Limited Income Plan",
  "مخطط الراجحي"="Al Rajhi Plan",
  "مخطط الرواف"="Al Rawaf Plan",
  "مخطط المحمدية"="Al Muhammadiyah Plan",
  "مخطط الموسى"="Al Mousa Plan",
  "مخطط علي الخرس وأحمد الشهاب"="Al Kharas and Al Shihab Plan",
  "مدينة العمال"="Workers City",
  "مذينب"="Mudhaynib",
  "مريخ"="Muraikh",
  "مشعل"="Mishal",
  "مطار الملك خالد الدولي"="King Khalid International Airport",
  "مكة"="Makkah District",
  "مليحة"="Mulaihah",
  "منفوحة الجديدة"="New Manfuhah",
  "نبلاء"="Nubala",
  "هجر"="Hajar",
  "ورقان"="Waraqan",
  "أبو كبير"="Abu Kabir",
  "أجياد"="Ajyad",
  "العدل"="Al Adl",
  "البحيرات"="Al Buhayrat",
  "الدويخلة"="Al Duwaykhlah",
  "الفلق"="Al Falaq",
  "الغراء"="Al Ghara",
  "الهجرة"="Al Hijra",
  "الجموات"="Al Jamawat",
  "الخضراء"="Al Khadra",
  "الخنساء"="Al Khansa",
  "الخبر"="Al Khobar",
  "المعابدة"="Al Maabdah",
  "المبعوث"="Al Mabuth",
  "المسفلة"="Al Misfalah",
  "المحمدية 1"="Al Muhammadiyah 1",
  "المحمدية 2"="Al Muhammadiyah 2",
  "القافلة"="Al Qafilah",
  "القشاشية الجديدة"="Al Qashasiyah Al Jadid",
  "الرانوناء"="Al Ranuona",
  "الأمير محمد بن سعود"="Prince Mohammed Bin Saud",
  "الراية"="Al Rayah",
  "الرحاب 1"="Al Rehab 1",
  "الرحاب 3"="Al Rehab 3",
  "الرصيفة"="Al Rusayfah",
  "الصفوة"="Al Safwa",
  "الشامية الجديدة"="Al Shamiyah Al Jadid",
  "الشرائع"="Al Sharaie",
  "الشبيكة"="Al Shubaykah",
  "التنعيم"="Al Taneem",
  "التقوى"="Al Taqwa",
  "العتيبية"="Al Utaybiyah",
  "العسيلة"="Al Usaylah",
  "عين الخيف"="Ayn Al Khayf",
  "دار السلام"="Dar Al Salam",
  "حارة الباب الجديد"="Harat Al Bab Al Jadid",
  "جبل النور"="Jabal Al Nour",
  "كتانة"="Katanah",
  "موسى فيو"="Mousa View",
  "معاد"="Muad",
  "صندوس"="Sandus",
  "طوى"="Tuwa",
  "أم الجود"="Umm Al Joud",
  "وادي جليل"="Wadi Jalil",
  "الواجهة الغربية"="West Beach"
)

# أسماء إنجليزية (أو تهجئات أخرى) تظهر في البيانات وما لها مقابل مباشر
DIST_EN_ALIASES <- c(
  "al nakheel"="النخيل","al zahraa"="الزهراء","al yasmeen"="الياسمين","ahad"="أحد","okaz"="عكاظ","ataz"="عكاظ",
  "al aisha"="عليشة","al nadeem"="النظيم","laf ruq"="الفاروق","al janadriya"="الجنادرية","al badr"="بدر",
  "al raid"="الرائد","al sultanah"="سلطانة","sultana"="سلطانة","al shubra"="شبرا","al munsiyah"="المونسية",
  "al qurtubah"="قرطبة","al mu'ayzilah"="المعيزلة","al naseem al gharbi"="النسيم الغربي",
  "al uraija al gharbiyah"="العريجاء الغربية","al suwaidi al gharbi"="السويدي الغربي",
  "dhahiyat namar"="ضاحية نمار","al mu'allimin al gharbi"="المعلمين الغربي","al hizam al dhahabi"="الحزام الذهبي",
  "al rakkah"="الراكة","al faysaliyah"="الفيصلية","taybah"="طيبة",
  "الصوارى"="الصواري",
  "الحمرا"="الحمراء",
  "الشفاء"="الشفا",
  "اشبيليا"="إشبيلية",
  "الصفاء"="الصفا",
  "الواسط"="واسط",
  "الوسيطى"="الوسيطاء",
  "بو سحبل"="أبو سحبل",
  "حي الشرفة"="الشرفة",
  "الحمراء و ام الجود"="الحمراء وأم الجود",
  "الفرنيسية الشرقية"="الفرنسية الشرقية",
  "abhur south"="أبحر الجنوبية",
  "airport district"="المطار",
  "al hamra & umm al joud"="الحمراء وأم الجود",
  "al mousa plan"="مخطط الموسى",
  "al rabie"="الربيع",
  "al rabwa"="الربوة",
  "al sawari"="الصواري",
  "al shuolah"="الشعلة",
  "al uraydh"="العريض",
  "al zuhoor"="الزهور",
  "batha quraysh"="بطحاء قريش",
  "mushrifah"="مشرفة",
  "shawran"="شوران"
)

strip_hay <- function(x) stringr::str_squish(sub("^\\s*(حي\\s+)+", "", x))

# مفتاح مقارنة يتجاهل اختلاف الهمزات والتاء المربوطة والتشكيل وحالة الأحرف
dist_key <- function(x) {
  k <- tolower(strip_hay(x))
  k <- gsub("[ً-ْـ]", "", k)
  k <- chartr("أإآى", "اااي", k)
  # الزهراء والزهرة حيّان مختلفان، لذلك لا نوحّد الهمزة الأخيرة
  k <- sub("ه$", "ة", k)
  k <- gsub("[-_]", " ", k)
  stringr::str_squish(sub("^al[ ]+", "", k))
}

# تحويل حرفي تقريبي لأي حي غير موجود في القاموس
romanize_ar <- function(x) {
  one <- function(s) {
    words <- strsplit(s, " +")[[1]]
    out <- vapply(words, function(w) {
      pre <- ""
      if (startsWith(w, "ال") && nchar(w) > 2) { pre <- "Al "; w <- substring(w, 3) }
      w <- sub("ية$", "iyah", w)
      w <- sub("ة$", "ah", w)
      w <- chartr("أإآابتجحخدرزسصضطظعفقكلمنهويىئؤء", "aaaabtjhkdrzssdtzafqklmnhwyaeo'", w)
      w <- gsub("ث", "th", w); w <- gsub("ذ", "dh", w); w <- gsub("ش", "sh", w); w <- gsub("غ", "gh", w)
      paste0(pre, toupper(substring(w, 1, 1)), substring(w, 2))
    }, character(1))
    paste(out, collapse = " ")
  }
  vapply(x, one, character(1), USE.NAMES = FALSE)
}

translate_districts <- function(district) {
  raw <- strip_hay(as.character(district))
  key <- dist_key(raw)
  ar_keys <- dist_key(names(DIST_AR_EN))

  # 1) الاسم مكتوب بالإنجليزي: نحوله للعربي أولاً
  alias <- unname(setNames(DIST_EN_ALIASES, dist_key(names(DIST_EN_ALIASES)))[key])
  from_en <- names(DIST_AR_EN)[match(key, dist_key(unname(DIST_AR_EN)))]
  ar <- ifelse(!is.na(alias), alias, ifelse(!is.na(from_en), from_en, raw))

  # 2) توحيد الإملاء العربي ثم الترجمة
  i <- match(dist_key(ar), ar_keys)
  ar <- ifelse(!is.na(i), names(DIST_AR_EN)[i], ar)
  en <- unname(DIST_AR_EN)[i]

  latin <- !grepl("[ء-ي]", ar)
  missing <- is.na(en)
  if (any(missing & latin)) en[missing & latin] <- tools::toTitleCase(ar[missing & latin])
  en[missing & !latin] <- romanize_ar(ar[missing & !latin])

  unknown <- is.na(district) | raw %in% c("", "غير محدد", "Unspecified")
  list(
    ar = ifelse(unknown, "غير محدد", paste("حي", ar)),
    en = ifelse(unknown, "Unspecified", en),
    unmapped = sort(unique(raw[missing & !unknown]))
  )
}

map_district_pair <- function(x) {
  t <- translate_districts(str_squish(as.character(x)))
  list(ar = t$ar, en = t$en)
}

infer_property_type_aqar <- function(details_vec) {
  txt <- str_squish(as.character(details_vec))
  head_txt <- str_sub(txt, 1, 160)
  dplyr::case_when(
    str_detect(head_txt, "استراح") ~ "استراحة",
    str_detect(head_txt, "عمارة|عماره") ~ "عمارة",
    str_detect(head_txt, "شقة|شقق") ~ "شقة",
    str_detect(head_txt, "فيلا|فلل|دبلكس") ~ "فيلا",
    str_detect(head_txt, "دور|أدوار") ~ "دور",
    str_detect(txt, "استراح") ~ "استراحة",
    str_detect(txt, "عمارة|عماره") ~ "عمارة",
    str_detect(txt, "شقة|شقق") ~ "شقة",
    str_detect(txt, "فيلا|فلل|دبلكس") ~ "فيلا",
    str_detect(txt, "دور|أدوار") ~ "دور",
    TRUE ~ "أخرى"
  )
}

# ------------------------------------------------------------------------------
# 2. قراءة المصادر الثلاثة وتوحيدها
# ------------------------------------------------------------------------------

raw_listings <- read_csv("saudi-real-estate-listings.csv", show_col_types = FALSE)
raw_apts     <- read_csv("saudi-apartments.csv", show_col_types = FALSE)
raw_aqar     <- read_csv("SA_Aqar.csv", show_col_types = FALSE)

n_raw_total <- nrow(raw_listings) + nrow(raw_apts) + nrow(raw_aqar)

pick_col <- function(df, candidates) {
  hit <- intersect(candidates, names(df))
  if (length(hit) == 0) stop(paste("لم يتم العثور على أي من الأعمدة:", paste(candidates, collapse = ", ")))
  df[[hit[1]]]
}

l_dist_pair <- map_district_pair(pick_col(raw_listings, c("الحي")))
df_listings_std <- tibble(
  listing_type = "بيع",
  city = normalize_city_ar(pick_col(raw_listings, c("المدينة"))),
  district = l_dist_pair$ar,
  district_en = l_dist_pair$en,
  property_type = dplyr::case_when(
    str_detect(as.character(pick_col(raw_listings, c("نوع_العقار", "نوع العقار"))), "فيلا|فلل") ~ "فيلا",
    str_detect(as.character(pick_col(raw_listings, c("نوع_العقار", "نوع العقار"))), "شقة|شقق") ~ "شقة",
    TRUE ~ "أخرى"
  ),
  price = suppressWarnings(as.numeric(pick_col(raw_listings, c("السعر_ريال", "السعر")))),
  area = suppressWarnings(as.numeric(pick_col(raw_listings, c("المساحة_م2", "المساحة")))),
  bedrooms = suppressWarnings(as.numeric(pick_col(raw_listings, c("غرف_النوم", "غرف النوم")))),
  bathrooms = suppressWarnings(as.numeric(pick_col(raw_listings, c("دورات_المياه", "دورات المياه")))),
  lat = suppressWarnings(as.numeric(pick_col(raw_listings, c("خط_العرض", "خط العرض")))),
  lon = suppressWarnings(as.numeric(pick_col(raw_listings, c("خط_الطول", "خط الطول")))),
  source = "قوائم العقارات (بيع)"
)

a_dist_pair <- map_district_pair(raw_apts[["District"]])
df_apts_std <- tibble(
  listing_type = "بيع",
  city = normalize_city_ar(raw_apts[["City"]]),
  district = a_dist_pair$ar,
  district_en = a_dist_pair$en,
  property_type = "شقة",
  price = suppressWarnings(as.numeric(raw_apts[["Price"]])),
  area = suppressWarnings(as.numeric(raw_apts[["Area"]])),
  bedrooms = suppressWarnings(as.numeric(raw_apts[["BedRoom"]])),
  bathrooms = suppressWarnings(as.numeric(raw_apts[["Bathroom"]])),
  lat = suppressWarnings(as.numeric(raw_apts[["latitude"]])),
  lon = suppressWarnings(as.numeric(raw_apts[["longitude"]])),
  source = "الشقق (بيع)"
)

q_dist_pair <- map_district_pair(raw_aqar[["district"]])
df_aqar_std <- tibble(
  listing_type = "إيجار",
  city = normalize_city_ar(raw_aqar[["city"]]),
  district = q_dist_pair$ar,
  district_en = q_dist_pair$en,
  property_type = infer_property_type_aqar(raw_aqar[["details"]]),
  price = suppressWarnings(as.numeric(raw_aqar[["price"]])),
  area = suppressWarnings(as.numeric(raw_aqar[["size"]])),
  bedrooms = suppressWarnings(as.numeric(raw_aqar[["bedrooms"]])),
  bathrooms = suppressWarnings(as.numeric(raw_aqar[["bathrooms"]])),
  lat = NA_real_,
  lon = NA_real_,
  source = "SA_Aqar (إيجار)",
  age = raw_aqar$property_age, living = raw_aqar$livingrooms,
  furnished = raw_aqar$furnished, ac = raw_aqar$ac, elevator = raw_aqar$elevator,
  pool = raw_aqar$pool, duplex = raw_aqar$duplex, kitchen = raw_aqar$kitchen,
  garage = raw_aqar$garage, maid = raw_aqar$maid_room, driver = raw_aqar$driver_room,
  basement = raw_aqar$basement
)

df_combined <- bind_rows(df_listings_std, df_apts_std, df_aqar_std) %>%
  mutate(
    district_key = str_squish(str_to_lower(str_remove_all(district, "^(حي\\s+|al[-\\s]+)"))),
    completeness_score = (!is.na(lat) & !is.na(lon)) * 2 + (!is.na(bathrooms)) * 1 + (!is.na(bedrooms)) * 1
  ) %>%
  arrange(desc(completeness_score))

df_dedup <- df_combined %>%
  distinct(listing_type, city, district_key, property_type, price, area, bedrooms, .keep_all = TRUE)

n_duplicates_removed <- nrow(df_combined) - nrow(df_dedup)

valid_sa_coords <- function(lat_v, lon_v) {
  !is.na(lat_v) & !is.na(lon_v) &
    lat_v >= 16.0 & lat_v <= 32.5 &
    lon_v >= 34.0 & lon_v <= 56.0
}

df_clean <- df_dedup %>%
  filter(
    !is.na(listing_type),
    !is.na(city),
    !is.na(price), !is.na(area),
    area > 0,
    (
      (listing_type == "إيجار" & price >= 5000 & price <= 600000 & area >= 25 & area <= 3000) |
      (listing_type == "بيع"   & price >= 50000 & price <= 25000000 & area >= 30 & area <= 5000)
    )
  ) %>%
  mutate(
    bedrooms = dplyr::if_else(is.na(bedrooms) | bedrooms < 0 | bedrooms > 25, NA_real_, bedrooms),
    bathrooms = dplyr::if_else(is.na(bathrooms) | bathrooms < 0 | bathrooms > 25, NA_real_, bathrooms),
    price_per_sqm = price / area,
    swapped_coords = !is.na(lat) & !is.na(lon) &
      lat >= 34.0 & lat <= 56.0 &
      lon >= 16.0 & lon <= 32.5,
    lat_fixed = dplyr::if_else(swapped_coords, lon, lat),
    lon_fixed = dplyr::if_else(swapped_coords, lat, lon),
    has_valid_coords = valid_sa_coords(lat_fixed, lon_fixed),
    lat_plot = dplyr::if_else(has_valid_coords, lat_fixed, NA_real_),
    lon_plot = dplyr::if_else(has_valid_coords, lon_fixed, NA_real_)
  ) %>%
  select(-completeness_score, -swapped_coords, -lat_fixed, -lon_fixed)

n_outliers_removed <- nrow(df_dedup) - nrow(df_clean)
n_swapped_fixed <- sum(
  !is.na(df_dedup$lat) & !is.na(df_dedup$lon) &
    df_dedup$lat >= 34.0 & df_dedup$lat <= 56.0 &
    df_dedup$lon >= 16.0 & df_dedup$lon <= 32.5,
  na.rm = TRUE
)

# ------------------------------------------------------------------------------
# 3. نماذج التقدير: غابة عشوائية كمية تتوقع سعر المتر
#    أهم تحسين: "ترميز الحي" (مقدار غلاء الحي مقارنة بمدينته) يُحسب داخل كل طية
#    من بيانات التدريب فقط، حتى تبقى الدقة المعلنة صادقة
# ------------------------------------------------------------------------------

EXTRA_FEATURES <- c("age", "living", "furnished", "ac", "elevator", "pool",
                    "duplex", "kitchen", "garage", "maid", "driver", "basement")

fit_encoder <- function(tr) {
  global <- mean(tr$y)
  ct <- tr %>% group_by(city, property_type) %>% summarise(cm = median(y), .groups = "drop")
  dt <- tr %>%
    left_join(ct, by = c("city", "property_type")) %>%
    group_by(city, district) %>%
    summarise(dn = n(), dr = mean(y - cm), .groups = "drop")
  list(global = global, ct = ct, dt = dt)
}

apply_encoder <- function(df, enc) {
  df %>%
    left_join(enc$ct, by = c("city", "property_type")) %>%
    left_join(enc$dt, by = c("city", "district")) %>%
    mutate(cm = coalesce(cm, enc$global),
           dn = coalesce(dn, 0L),
           dte = cm + coalesce(dr, 0) * dn / (dn + 8))
}

train_price_model <- function(df_sub, centroids, extra = character(0), seed = 42) {
  set.seed(seed)
  d <- df_sub %>%
    left_join(centroids, by = c("city", "district")) %>%
    mutate(dlat = coalesce(dlat, 0), dlon = coalesce(dlon, 0),
           y = log(price / area), log_area = log(area))

  defaults <- d %>% group_by(property_type) %>%
    summarise(across(all_of(c("bedrooms", "bathrooms", extra)), ~ median(.x, na.rm = TRUE)), .groups = "drop")
  for (v in c("bedrooms", "bathrooms", extra)) {
    fill <- defaults[[v]][match(d$property_type, defaults$property_type)]
    d[[v]] <- coalesce(as.numeric(d[[v]]), fill, median(d[[v]], na.rm = TRUE), 0)
  }

  city_levels <- sort(unique(d$city))
  prop_levels <- sort(unique(d$property_type))
  d$c_grp <- factor(d$city, levels = city_levels)
  d$p_grp <- factor(d$property_type, levels = prop_levels)
  features <- c("log_area", "bedrooms", "bathrooms", "c_grp", "p_grp", "dte", "dn", "dlat", "dlon", extra)
  form <- reformulate(features, "y")

  fold <- sample(rep(1:5, length.out = nrow(d)))
  oof <- matrix(NA_real_, nrow(d), 3)
  base_oof <- numeric(nrow(d))
  for (i in 1:5) {
    enc <- fit_encoder(d[fold != i, ])
    tr <- apply_encoder(d[fold != i, ], enc)
    va <- apply_encoder(d[fold == i, ], enc)
    fit <- ranger(form, data = tr, num.trees = 500, min.node.size = 4, quantreg = TRUE, seed = seed + i)
    oof[fold == i, ] <- predict(fit, data = va, type = "quantiles", quantiles = c(0.25, 0.5, 0.75))$predictions
    base_oof[fold == i] <- va$dte   # خط المقارنة: متوسط الحي فقط بدون نموذج
  }

  score <- function(log_ppsm) {
    pred <- exp(log_ppsm) * d$area
    ape <- abs(d$price - pred) / d$price
    lp <- log(d$price)
    list(r2 = round(1 - sum((lp - log(pred))^2) / sum((lp - mean(lp))^2), 3),
         mdape = round(median(ape) * 100, 1),
         within20 = round(mean(ape <= 0.2) * 100),
         medae = round(median(abs(d$price - pred))))
  }
  metrics <- c(score(oof[, 2]),
               list(n = nrow(d),
                    coverage = round(mean(d$y >= oof[, 1] & d$y <= oof[, 3]) * 100),
                    baseline = score(base_oof)))

  enc <- fit_encoder(d)
  full <- apply_encoder(d, enc)
  model <- ranger(form, data = full, num.trees = 500, min.node.size = 4, quantreg = TRUE,
                  importance = "permutation", seed = seed)

  imp <- pmax(model$variable.importance, 0)
  group <- case_when(names(imp) %in% c("dte", "dn", "dlat", "dlon", "c_grp") ~ "location",
                     names(imp) == "log_area" ~ "area",
                     names(imp) == "p_grp" ~ "type",
                     names(imp) %in% c("bedrooms", "bathrooms") ~ "rooms",
                     TRUE ~ "features")
  importance <- tibble(group = group, value = as.numeric(imp)) %>%
    group_by(group) %>% summarise(value = sum(value), .groups = "drop") %>%
    mutate(share = round(value / sum(value) * 100)) %>% arrange(desc(share))

  list(model = model, encoder = enc, defaults = defaults, extra = extra, metrics = metrics,
       importance = importance, city_levels = city_levels, prop_levels = prop_levels,
       area_range = as.numeric(quantile(d$area, c(0.01, 0.99))))
}

# مركز كل حي من إحداثيات عروض البيع (مع استبعاد الإحداثيات البعيدة عن المدينة)
geo <- df_clean %>% filter(has_valid_coords) %>%
  group_by(city) %>% mutate(clat = median(lat_plot), clon = median(lon_plot)) %>% ungroup() %>%
  mutate(far = abs(lat_plot - clat) > 0.7 | abs(lon_plot - clon) > 0.7)
df_clean$has_valid_coords[df_clean$has_valid_coords] <- !geo$far
centroids <- geo %>% filter(!far, district != "غير محدد") %>%
  group_by(city, district) %>%
  summarise(dlat = median(lat_plot), dlon = median(lon_plot), .groups = "drop")

models <- list(
  sale = train_price_model(df_clean %>% filter(listing_type == "بيع"), centroids, seed = 101),
  rent = train_price_model(df_clean %>% filter(listing_type == "إيجار"), centroids, extra = EXTRA_FEATURES, seed = 202)
)

aqar_bundle <- list(
  version = 8,
  data = df_clean,
  centroids = centroids,
  models = models,
  meta = list(n_raw_total = n_raw_total, n_duplicates_removed = n_duplicates_removed,
              n_outliers_removed = n_outliers_removed, n_final_rows = nrow(df_clean))
)

saveRDS(aqar_bundle, file = "aqar_bundle.rds", compress = "xz")
message("تم بنجاح إنشاء aqar_bundle.rds (", nrow(df_clean), " عقار نظيف).")
for (nm in names(models)) {
  m <- models[[nm]]$metrics
  message(nm, ": R2=", m$r2, " | MdAPE=", m$mdape, "% | coverage=", m$coverage,
          "% | baseline MdAPE=", m$baseline$mdape, "%")
}
