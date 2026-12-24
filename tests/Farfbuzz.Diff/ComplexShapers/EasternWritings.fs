module Farfbuzz.Diff.ComplexShapers.EasternWritings

open System
open Farfbuzz
open Farfbuzz.Diff.ComplexShapers.UnitProofDiff

/// <summary>A writing the shaper of which works syllable by syllable, or that has no shaping but its lookups, and what its lines are drawn from.</summary>
type EasternWriting =
    { Writing: Writing
      Words: uint32 array array  // words of its texts, none for a writing without one
      Letters: uint32 array
      Marks: uint32 array }

/// <summary>The characters of a script that are assigned to it alone.</summary>
/// <param name="script">The script.</param>
/// <returns>The characters.</returns>
let private charactersOf script =
    [| 0x80u .. 0x1FFFFu |] |> Array.filter (fun codepoint -> Unicode.script codepoint = script)

/// <summary>What the random lines of a script are drawn from: its letters, its marks, any character of it, spaces, joiners and ignorables, digits, punctuation, a little
/// Latin and the dotted circle.</summary>
/// <param name="letters">The letters.</param>
/// <param name="marks">The marks.</param>
/// <returns>The pools.</returns>
let private poolsOf (letters: uint32 array) (marks: uint32 array) =
    let each (codepoints: uint32 array) = codepoints |> Array.map (fun codepoint -> int codepoint, int codepoint) |> Array.toList
    [ 30, each letters
      20, each (match marks with | [||] -> letters | _ -> marks)
      6, [ 0x20, 0x20 ]
      4, [ 0x200B, 0x200D; 0x034F, 0x034F; 0x00AD, 0x00AD; 0x2060, 0x2060 ]
      2, [ 0x30, 0x39; 0x0966, 0x096F ]
      2, [ 0x28, 0x2F; 0x5B, 0x5D; 0x0964, 0x0965; 0x2010, 0x201F ]
      1, [ 0x41, 0x5A; 0x61, 0x7A; 0xE0, 0xFF; 0x0300, 0x0301 ]
      1, [ 0x25CC, 0x25CC; 0x2044, 0x2044; 0xFE0F, 0xFE0F; 0x2000, 0x206F ] ]

/// <summary>A writing.</summary>
/// <param name="title">Its name.</param>
/// <param name="script">Its script.</param>
/// <param name="iso">The ISO tag of the script.</param>
/// <param name="tags">The tags of the script in the layout tables.</param>
/// <param name="benchmarked">The font of the benchmark and its text, where it has one.</param>
/// <param name="words">Words of the text, a space between two.</param>
/// <returns>The writing.</returns>
let private writing title script iso (tags: string list) (benchmarked: (string * string) option) (words: string) =
    let own = charactersOf script
    let marks, letters = own |> Array.partition (fun codepoint -> UnicodeProps.isMark (Unicode.generalCategory codepoint))
    let forward = Script.horizontalDirection script <> Rtl
    { Writing =
        { Title = title
          Tag = tags.Head
          FurtherTags = tags.Tail
          IsoScript = iso
          Script = script
          Direction = (match forward with | true -> Ltr | false -> Rtl)
          DirectionName = (match forward with | true -> "ltr" | false -> "rtl")
          Pools = poolsOf letters marks
          Benchmarked = benchmarked |> Option.map fst |> Option.toList
          Texts = benchmarked |> Option.map (fun (_, text) -> text, 200) |> Option.toList
          FurtherFonts = [] }
      Words = words.Split(' ', StringSplitOptions.RemoveEmptyEntries) |> Array.map (fun word -> word.EnumerateRunes() |> Seq.map (fun rune -> uint32 rune.Value) |> Seq.toArray)
      Letters = letters
      Marks = marks }

/// <summary>The syllabic writings of the East: those with a text of the benchmark first, then those without one, whose lines are made of random syllables.</summary>
let eastern =
    [
      writing "Devanagari" Scripts.Devanagari "Deva" [ "dev2"; "deva"; "dev3" ] (Some ("NotoSansDevanagari-Regular.ttf", "hi-udhr.txt"))
          ("प्रभावोत्पादक परिस्थितियों अन्याययुक्त सर्वसाधारण सहिष्णुता वैज्ञानिक यूनाइटेड असेम्बली अविच्छिन्न "
           + "ग़ुलामी दण्डनीय मिलेगी वृद्घि सुनवाई छोड़नो सीमाओं जाएंगे मज़दूरी बुढापे उपलब्ध आकांक्षा श्रमजीवी "
           + "उल्लिखित घोषणा विशेषतः बेहतर अदालतों नज़रबन्द बदलने उनमें ऐतिहासिक राजनैतिक फलस्वरूप दृष्टि")
      writing "Bengali" Scripts.Bengali "Beng" [ "bng2"; "beng"; "bng3" ] (Some ("NotoSansBengali-Regular.ttf", "bn-udhr.txt"))
          ("প্রত্যাবর্তনের অধিকারসম্বলিত বিবাহবন্ধনজাত খেয়ালখুশীমত চাকুরীবেছে পরিমণ্ডলে সহিষ্ণুতা আ\u200Cইনানুসারে "
           + "যুক্তিসঙ্গত চৌহদ্দির শিল্পকলা নিশ্চিতকরণের সমাজব্যবস্থায় ভিন্নদেশে যেহেতু অবজ্ঞা কোনরূপ সুদৃঢ় "
           + "অংশগ্রহণ গণশৃংখলা ঘোষণাপত্র যথেচ্ছভাবে প্রয়োজনবোধে পৃথিবীর উদ্ভবকে উত্\u200Dপীড়নের গোপনীয়তা সংগঠন "
           + "বাধ্যতামূলক উপভোগ পাঠদান সচেষ্ট এগিয়ে একটি")
      writing "Gurmukhi" Scripts.Gurmukhi "Guru" [ "gur2"; "guru"; "gur3" ] (Some ("NotoSansGurmukhi-Regular.ttf", "pa-udhr.txt"))
          ("ਜਿ਼ੰਮੇਵਾਰੀਆਂ ਟਿ੍ਰਬਿਊਨਲਾਂ ਮਹੱਤਵਪੂਰਣ ਦਜ਼ਲਅੰਦਾਜ਼ੀ ਸ਼ਾਨੋਸ਼ੌਕਤ ਅਣਮਨੁੱਖੀ ਪਹੁੰਚਾਇਆ ਗੈਰਰਾਜਸੀ ਪੁਨਰਵਿਸ਼ਵਾਸ ਅਸੈਂਬਲੀ "
           + "ਸੰਬੰਧਿਤ ਮੁਕੱਦਮਾ ਪੰਜਾਬੀ ਭੇਦਭਾਵ ਨਿਕਲਿਆ ਸਹਿਯੋਗ ਸਿਖਿਅਤ ਸਾਹਮਣੇ ਮਿਲੇਗਾ ਉਲੰਘਣਾ ਸੁਤੰਤਰ ਖੁਲ੍ਹੇ ਕੁਦਰਤੀ ਚੰਗੇਰੇ "
           + "ਬੁਢੇਪਾ ਤਕਨੀਕੀ ਸਰਗਰਮੀ ਇਤਿਹਾਸਕ ਆਜ਼ਾਦੀ ਆਉਂਦੇ ਟਰੱਸਟ ਪ੍ਰਭੂਸੱਤਾ ਕਿਸੇੇ ਚਿੱਠੀ")
      writing "Gujarati" Scripts.Gujarati "Gujr" [ "gjr2"; "gujr"; "gjr3" ] (Some ("NotoSansGujarati-Regular.ttf", "gu-udhr.txt"))
          ("મૈત્રીસંબંધોનો વિશ્વવ્યાપી વૃદ્ધાવસ્થા અંતઃકરણમાં આપખુદીપણે બીનરાજકીય નિયતકાલિક સહિષ્ણુતા પ્રતિજ્ઞાની "
           + "અનુચ્છેદ ઉપેક્ષા વર્તવું ગુનેગાર સરહદોથી ચૂંટેલા લોકશાહી ભોગવશે મૂળભૂત હેઠળના તપાસણી ઘોષણા જંગલી "
           + "મુકિત હકુમત દૃષ્ટિએ દખલગીરી મિલકત મંડળી ફાયદાકારક તંદુરસ્તી સેવાઓ બાળકો જરૂરિયાતો જુલ્મમાંથી")
      writing "Tamil" Scripts.Tamil "Taml" [ "tml2"; "taml"; "tml3" ] (Some ("NotoSansTamil-Regular.ttf", "ta-udhr.txt"))
          ("முக்கியத்துவம் நிலைப்பாட்டின் மனிதவுரிமைகள் எதிரெழுச்சி அவ்விசாரணையில் குற்றவாளிகளென இலவசமானதா வேறேதேனும் "
           + "தடைசெய்யப்ப மூலமாகவோ சுயமரியாதை சேர்ந்தவரா உறுதிமொழி சகோதர பொருட்படு பிரகடனம் பெண்ணின் புகலிடம் "
           + "மீறிப் அங்கீகரித்தலே பேணுவதற்காக ல்லாவகையி எவ்வூடகம் யைவுள்ள செயலெதனையும் ஆகியனவற்றை அரசினாலும் "
           + "உலகப் பயணம் தோழமை பொதுநலன் என்பவை தெரிவு உடையோராயி")
      writing "Telugu" Scripts.Telugu "Telu" [ "tel2"; "telu"; "tel3" ] (Some ("NotoSansTelugu-Regular.ttf", "te-udhr.txt"))
          ("అభికాంక్షయనియు పెంపొందించుటకు మానవులెల్లరును ఆజన్మసిద్ధమైన భ్రాతృభావముతో ఆవశ్యకమయినచో స్వేఛ్ఛాపూర్వక "
           + "దోషారోపణయొక్క నిష్ఠురపాలనా తిరుగుబాటు అంగీకరింపబడు ఆచరణలచే లోకసేవలలో తత్ఫలితము అవజ్ఞా యెట్టి సతీపతులు "
           + "బిడ్డలకు వివాహవిశ్లేష ఏర్పడకుండ ఉపదేశ గౌరవప్రతి తొడనే సంసూచనలను ఎన్నుకొనబడిన అనుచ్ఛేదము శాస్తికంటే "
           + "సమర్థమగు యోగ్యత అవసరమో సహభాగి సాధన సౌహార్దబా సంరక్షణకై")
      writing "Kannada" Scripts.Kannada "Knda" [ "knd2"; "knda"; "knd3" ] (Some ("NotoSansKannada-Regular.ttf", "kn-udhr.txt"))
          ("ಹಕ್ಕುಗಳಲ್ಲಿರುವ ಸ್ವತಂತ್ರರಾಗಿಯೇ ಸಹಿಷ್ಣುತೆಯನ್ನೂ ನಿಶ್ಚಿತವಾದಂಥ ಅನುಸಂಧಾನಗೊ ಭಿವೃದ್ಧಿಗೂ ಅಂಗೀಕರಿಸುವುದು ಕಾಪಾಡಿಕೊಳ್ಳಲು "
           + "ಮಹದಾಶಯವೆಂ ಗಾಂಭೀರ್ಯಗ ಒಮ್ಮತದಿಂದ ಉಚ್ಚಾರಣೆಗೈವ ಭೇದಭಾವವೂ ಅವಲಂಬನೆ ಆರೋಪಿಸಲ್ಪಟ್ಟ ಉಪಜೀವನದ ಕಲಾಕೌಶಲ ಪ್ರತಿಜ್ಞೆ "
           + "ಪುರವಣಿ ಸಾಮಾಜಿಕ ತಾನೊಬ್ಬ ಕೆಳಗೆ ಜಾತೀಯ ಸಂರಕ್ಷಣೆಪಡೆಯಲು ಇತರರೊಡಗೂಡಿಯೂ ಡಬೇಕಾದರೆ ಸಮೇತನಾಗಿ ಕಠಿಣವೂ ಉದ್ದೇಶ ವಧೂವರರ "
           + "ಮೂಲಕವೂ ಹೊಂದಲೂ ಇವೆರಡೂ ಮನಸ್ಸಿನಲ್ಲಿ")
      writing "Malayalam" Scripts.Malayalam "Mlym" [ "mlm2"; "mlym"; "mlm3" ] (Some ("NotoSansMalayalam-Regular.ttf", "ml-udhr.txt"))
          ("പൊതുപ്രഖ്യാപനം സമുദായത്തിന്റെ ഹിംസാമാര്\u200Dഗ്ഗം മതവിശ്വാസങ്ങളെ തടസ്സവുംകൂടാതെ കൊടുക്കേണ്ട നിരപരാധിയെന്നു "
           + "സംഘടനയിലെ അംഗീകരിപ്പി പാടുള്ളതല്ല വകവെച്ചു ഉടമസ്ഥനാകു ഏതൊരാളുടേയും വൈവാഹികജീവിതം സൌഹൃദം രക്ഷതേടി "
           + "പെരുമാറുവാ എലിമെണ്ടറി ദേശീയ സഹിഷ്ണുതയും ജന്മസിദ്ധമായ മേല്\u200Dപ്പറഞ്ഞ അവകാശമുണ്ട്\u200C ഭരണത്താലും ശേഷം മറ്റേതെങ്കി "
           + "പുരോഗമിപ്പി സര്\u200Dവ്വതോ ഭ്രാതൃഭാവ മടങ്ങിവരു അടിസ്ഥാനപ മനുഷ്യരെല്ലാ പൌരത്വം യോജിച്ച")
      writing "Sinhala" Scripts.Sinhala "Sinh" [ "sinh" ] (Some ("NotoSansSinhala-Regular.ttf", "si-udhr.txt"))
          ("ව්\u200Dයවස්ථාවලින් අයිතිවාසිකමක් පුද්ගලයෙකුටම සැළකිල්ලකට පැමිණීමටත් අධිෂ්ඨානය පරිපූර්ණව දේශපාලනමය යොමුකරවිය "
           + "අසාධාරණයන්ට කණ්ඩායම් පෞරුෂත්වයේ පිළිබඳව අඩංගුවට කෙරෙහිම ප්\u200Dරකාශයට දෙනාගේ කෝලාහල අවබෝධය වෙළඳාම පටහැනි "
           + "කළයුතු සමාජයක පවුලේ නොතැකීම අනුගමනය වැටුපක් වෘත්තීය යහපතට හෘදසාක්ෂිය තවදුරටත් පදිංචියට කිරීමේදී "
           + "නිශ්චය")
      writing "Lao" Scripts.Lao "Laoo" [ "lao " ] (Some ("NotoSansLao-Regular.ttf", "lo-udhr.txt"))
          ("ບໍ່ມີອິດສະຫຼະ ມາດາຜູ້ຄອດບຸດ ຖືຊື່ງຈະພົ້ ນຳຈົດໝາຍທີ່ ຫງົບເກີດຂື້ ຫວັດການນີ້ າຊິກທຸກໆທ່ ກຽດຕິສັກອັ "
           + "ນທຳຂອງມະນຸ ນກ່ຽວກັບສິ ດເສລີພາບຢ່ ກວ່າຄວາມຜິ ຄົນໂດຍລຳພັ າໄດ້ປະລະເ ເປັນຂ້ອຍເ ວຄູ່ສົມລົ ຳເພີງໃຈຕາ ກ່ໂທດທາງກົ "
           + "ອາຍຸລຸ້ນບ່ ໃນວົງສະກຸ ຮັດໃຫ້ແຄ້ ຂຽນໄປມາຫາ ລ້ຽງຊີບຂອ າສຳລັບມູນ ບຮົມສຶກສາ ຮ່ວມມືຈັດ ດິນແດນ ບແຈກຈ່າຍອ່ "
           + "ເທົ່າທຽມກັ ທີ່ຕັ້ງໄວ້ ເພື່ອເຜີຍ ະແຫຼງຂ່າວ ອງຕົນອີກໃ ອກໜ້າ")
      writing "Khmer" Scripts.Khmer "Khmr" [ "khmr" ] (Some ("NotoSansKhmer-Regular.ttf", "km-udhr.txt"))
          ("អាស្រ័យហេតុនេះ ទាំងក្នុងចំណោម ឬទណ្ឌកម្មឃោរឃៅ ឬជំនឿរបស់ខ្លួន មតិណាមួយក៏ដោយ។ និងលំហែកំសាន្ដ ខាងបច្ចេកទេស "
           + "ឌ្ឍនភាពសង្គ ឬការធ្វើឱ្យ លើសិទ្ធិមូ ដែលពិតជាកើ សមិនមែននយោ ក់បៀវត្សតា ឬនៅពេលបាត់ បូរណ៍នូវបុ មាថមើលងាយ "
           + "ងទល់នឹងអំ ពលរដ្ឋនៃរ ប់ចោទពីបទ ហើយប្ដេជ្ញា រញុះញង់ សដទៃទៀត សៈផុតពីឆន្ទៈ ងសីលធម៌ ដើម្បីជៀស ពោះគ្នាទៅ "
           + "លិកលក្ខណៈ កហូតសញ្ជា រអប់រំបឋម នបំពេញបន្ថែ ររើសអើង។ តែប្រសើរឡើ ប៉ះពាល់ដល់ កសេចក្ដីថ្លៃ")
      writing "Myanmar" Scripts.Myanmar "Mymr" [ "mym2"; "mym3" ] (Some ("NotoSansMyanmar-Regular.ttf", "my-udhr.txt"))
          ("သိမှတ်ကျင့်သုံး တော်လှန်ခြင်း၊ အစေအပါးအဖြစ်၊ ထိုမိသားစုသည် အဓိပ္ပာယ်ရှ ဟုကုလသမဂ္ဂတွင် ရေးကြေညာစာ "
           + "မူလလူ့အခွ သန္နိဋ္ဌာ ကမ္ဘာ့တဝှ သီး၏ဖွဲ့စ အယှက်မရှိဘဲ မေတ္တာထား၍ တူညီစွာ သယံဇာတအင်အား မ့်သောငှာ တစိတ်တဒေသ "
           + "ချုပ်နှော ယခုထုတ်ပြန် ဂုဏ်သိက္ခာကို တရားမျှတမှု၊ ဤညီလာခံအစ မလွှဲသာ တို့၏အာဏာ နေစဉ် ပူပေါင်းဆော နိုင်ငံတကာ "
           + "ဒီဇင်ဘာလ ပြုရမည်။ အစာအဟာရ၊ ဖီဆန်၍ ၁၉၄၈ အကူအညီနှင့် လူမျိုးနွ")
      writing "Tibetan" Scripts.Tibetan "Tibt" [ "tibt" ] (Some ("NotoSerifTibetan-Regular.ttf", "bo-udhr.txt"))
          ("པར་བྱེད་པ་ནི། ཚོས་མཉམ་སྦྲེ ལ་གཏོང་རྒྱུ ་འདི་དག་ཀུ ཡིན་ཞིང༌། ་ཐོག་ཏུ་ཁྱ དམའ་འབེབས སྒྲུབ་པའི དེ་ཡང་ཕྱོ "
           + "དཔྱད་ཤེས། སྔོན་བརྗོད། ཁྲིམས་དབང། སྤྱིར་བཏང ནས་ཚད་ལེག གྲོ་བམིའི དྲ་མཚུངས་ རང་ཉིད་འཇི མཛའ་མཐུན་ སློབ་སྟོན "
           + "་བཙན་ཤུགས ར་རྐྱང་ངམ ་ཆ་ཤས་ཤིག ཤ་མདོག། བཅས་སམ། སྡེ་ཚན་གཅི ༄༅༎ འཛམ་གླིང་ དྲང་བདེན། བཟང་པོ་དང གཉའ་གནོན་ "
           + "མས་ཐགགཙང་ ཕོ་མོ། བྲན་གཡོག་ ཀགབ")
      writing "Javanese" Scripts.Javanese "Java" [ "java" ] (Some ("NotoSansJavanese-Regular.ttf", "jv-java-udhr.txt"))
          ("ꦭꦤ꧀ꦥꦤꦼꦩꦸꦭꦶꦪꦤꦺ꧈ ꦩ꧀ꦫꦥ꧀ꦧꦺꦧꦱ꧀ꦱꦶꦁ ꦠ꧀ꦩꦤꦸꦁꦱꦭꦲꦶꦂ ꦏꦥꦿꦠꦺꦭ꧀ꦭꦏ꧀ꦏ ꦗꦶꦮꦲꦺꦲꦸꦮꦺꦴꦁ ꦱꦸꦥꦪꦏꦱꦼꦁꦏꦸ ꦥꦩꦼꦂꦢꦶꦥꦁꦒꦸ ꦱꦚ꧀ꦗꦭꦂꦫꦶꦠ "
           + "ꦗꦸꦢ꧀ꦠꦏꦺꦏꦤ꧀ꦛꦶ ꦫꦱꦧꦶꦱꦔꦗꦺꦤ꧀ꦤꦶ ꦝꦩꦫꦁꦠꦸꦩꦶꦤ꧀ꦢ ꦲꦝꦼꦝꦱꦂꦥꦶꦭꦶꦃ ꦧꦧ꧀꧇꧑꧐꧇ ꦮꦂꦒꦤꦒꦫ꧉ ꦒꦪꦸꦃꦏꦁꦱꦪꦩ ꦏꦸꦂꦏꦫꦺꦩꦺꦃ ꦤꦤ꧀ꦝꦁꦭꦫ꧈ ꦥꦼꦂꦭꦸꦧꦔꦼꦠ꧀ "
           + "ꦫꦧꦁꦱꦱꦢꦺꦴꦚ ꦚꦠꦢꦢꦶꦢꦂꦧꦺ ꦔꦃꦲꦶꦁꦧꦼꦧꦿ ꧋ꦲꦺꦴꦫꦏꦼꦤꦱ ꦢꦸꦫꦸꦁꦔꦺꦲꦁ ꦏꦶꦏꦊꦧꦸꦲꦏ꧀ꦧꦺ ꦤꦭ꧀ꦲꦸꦠꦮꦏꦂ ꦏꦢꦪꦥꦿꦺꦴꦒꦿꦺ ꦄꦒꦩ꧈ ꦏꦤ꧀ꦛꦶꦕꦫꦔ꧀ꦒꦼ "
           + "ꦗꦧ꧀ꦥꦱꦿꦮꦸꦁ ꦏꦪꦠꦧꦺꦢꦧꦺꦢ ꦱꦤꦢꦾꦤ꧀ꦱꦏꦤ ꦭꦭꦢ꧀ꦢꦤ꧀ꦮꦼ ꦔꦠꦱ꧀ꦱꦺꦗꦩꦶ ꦏꦔꦭꦩ꧀ꦩꦶꦔꦁ")
      writing "Tai Tham" Scripts.TaiTham "Lana" [ "lana" ] (Some ("NotoSansTaiTham-Regular.ttf", "kkh-lana-udhr.txt"))
          ("ᨠᨲᩥᨠᩣᩅᩤ᩵ᨯ᩠ᩅ᩠ᨿᩢ ᨻᩮ᩠ᩋᩨ᩵ᨷᩕᨿᩰᨩ᩠ᨶ᩼ ᨲᩕᩣ᩠ᨷᨲᩳ᩵ᨴᩮᩢᩢᩣ ᨿᩫ᩠ᩈᩈ᩠ᨠᩢᨷᩢᨯᩱᩢ ᩉ᩠ᨾᩪ᩵ᨩᩩᨾᨴᩤ᩠ᨦ ᨴᩩᨠᨹᩪᩢᨾᩦᨴ᩠ᨵᩥ ᨧ᩵ᩴᩣᨠ᩠ᨯᩢᩅᩮ ᨴᩦ᩵ᨠᩮ᩵ᨣᩢᨶᩱ "
           + "ᨶᩦ᩶ᩀ᩵ᩣᩉᩨ᩶ ᨷᩁᩥᨷᩩᨱ᩠ᨱᩣ ᨾᩯ᩵ᩓᩢᩃᩪᨠ ᨷᩥᨲᩣᨾᩣᨯᩣ ᨡ᩠ᩋᨦᨾᨶᩩᩔᨩᩣ᩠ᨲᩱ ᩉᩕᩨᩈᨳᩣᨶᩋ᩠ᨶᩨ᩵ᪧ ᩈᩣᨵᩤᩁᨱᨴ᩠ᩅᩫ᩵ᨻᩱ ᨾᩦᨧᩮᨲᨶᩣᨤᩱ᩵ ᨦᩃᩢᩴᩣᨡᩳ᩶ᨠ "
           + "ᨧᩢᩈᩯ᩠ᩅᨦᩉᩣ ᨻᩥᨵᩦᨠᨾ᩠ᨾ᩼ ᨶᩱᨷᨭᩥᨬ᩠ᨬᩣ ᨤ᩠ᨶᩫᩋᩣᩈᩱ᩠ᨿ ᨿ᩠ᩋᨾᩁᩢ᩠ᨷᨳᩨ ᨦᨷᨩᩣᨣ᩠ᨾᩫᨯᩰ᩠ᨿ ᨹ᩠ᨿ᩵ᨦᨻ᩠ᨿᨦ ᨲ᩠ᨦᩢᩢᨧᩱᩈᩪ ᩓᩢᨸ᩠ᨯᩨᨹᩮᩨ᩠ᨿ "
           + "ᨸᩮ᩠ᨶᩉᩖᩢᨠᨵ ᨶᩱᩁᨭᩛᨷᩣ᩠ᩃ ᨦᨶᩱᨲᩯ᩵ᩃᩡᨾᩮ᩠ᨦᩨ ᩀᩪ᩵ᩁ᩠ᩅ᩵ᨾᨠ᩠ᨶᩢ ᨾᩦᩈᩮᩁᩦᨽᩣ᩠ᨷ ᨻᩕ᩠ᩋᩢᨾᨷᩕᨪᩩ ᩈᨶ᩠ᨲᩥᩈᩩᨡ ᨣᩭᨯᩴ᩠ᨿ")
      writing "Tai Viet" Scripts.TaiViet "Tavt" [ "tavt" ] (Some ("NotoSansTaiViet-Regular.ttf", "blt-udhr.txt"))
          ("ꪁꪫꪱꪣ ꪹꪕꪸꪉ ꪹꪭꪷꪚ ꪀꪫꪸꪒ ꪁꪱꪫꪣ ꪹꪜꪸꪙ ꪹꪋꪷꪉ ꪹꪤꪷꪙ ꪀꪨꪰꪒ ꪹꪀꪷꪣ ꪹꪩꪷꪥ ꪹꪊꪸꪚ ꪹꪯꪸꪣ ꪵꪠꪙ ꪒꪲꪙ ꪶꪔꪙ ꪄꪮꪉ ꪀꪺꪀ ꪜꪱꪉ ꪶꪭꪥ ꪵꪀꪉ "
           + "ꪵꪔꪉ ꪮꪮꪀ ꪕꪮꪥ ꪹꪚꪙ ꪵꪊꪉ ꪩꪾꪣ ꪝꪳꪉ ꪀꪾꪚ ꪭꪱꪙ ꪩꪳꪚ ꪉꪱꪥ ꪭꪮꪒ ꪶꪏꪥ")
      writing "Chakma" Scripts.Chakma "Cakm" [ "cakm" ] (Some ("NotoSansChakma-Regular.ttf", "ccp-udhr.txt"))
          ("𑄃𑄧𑄁𑄥𑄩𑄘𑄢𑄨𑄖𑄳𑄠𑄬𑄢𑄴 𑄟𑄧𑄚𑄳𑄢𑄧𑄧𑄇𑄉𑄮𑄌𑄴 𑄥𑄧𑄟𑄴𑄛𑄧𑄖𑄨𑄨𑄪𑄚𑄴 𑄟𑄚𑄬𑄭𑄃𑄇𑄴𑄇𑄥𑄁 𑄞𑄩𑄙𑄬𑄅𑄫𑄚𑄮𑄖𑄴 𑄃𑄪𑄉𑄪𑄢𑄬𑄛𑄧𑄣𑄳𑄦𑄴 𑄥𑄨𑄊𑄬𑄚𑄣𑄰𑄱 𑄝𑄬𑄉𑄧𑄗𑄪𑄟𑄮𑄢𑄴 "
           + "𑄟𑄘𑄨𑄞𑄨𑄘𑄬 𑄥𑄙𑄩𑄚𑄧𑄖𑄃𑄚𑄩 𑄃𑄨𑄏𑄬𑄞𑄬 𑄟𑄪𑄎𑄨𑄟𑄬 𑄣𑄨𑄛𑄴𑄖𑄧 𑄃𑄬𑄘𑄮𑄇𑄳𑄠𑄴 𑄝𑄧𑄠𑄧𑄎𑄧𑄢𑄴 𑄚𑄨𑄢𑄧𑄛𑄬𑄇𑄴𑄈𑄧 𑄈𑄟𑄇𑄭𑄭 𑄃𑄘𑄣𑄧𑄘𑄧𑄖𑄴𑄅𑄚𑄴 𑄥𑄧𑄝𑄪𑄢𑄳𑄦𑄧𑄱𑄱 "
           + "𑄟𑄨𑄣𑄴𑄟𑄨𑄌𑄳𑄠𑄬 𑄝𑄎𑄨𑄗𑄬𑄝𑄢𑄴 𑄎𑄩𑄁𑄇𑄚𑄩𑄖𑄴 𑄇𑄧𑄙𑄊𑄚𑄴 𑄢𑄮𑄡𑄬𑄠𑄬 𑄈𑄪𑄙𑄨 𑄣𑄬𑄊𑄨 𑄛𑄣𑄚𑅁 𑄇𑄨𑄁𑄝 𑄍𑄪𑄑𑄨 𑄥𑄢𑄚𑄘 𑄝𑄌𑄴𑄝𑄨𑄎𑄬𑄢𑄴 𑄉𑄬𑄌𑄴𑄥𑄨𑄠𑄇𑄴 𑄝𑄳𑄠𑄝𑄧𑄌𑄴𑄗𑄭 "
           + "𑄅𑄪𑄌𑄨𑄖𑄴𑅁")
      writing "Thaana" Scripts.Thaana "Thaa" [ "thaa" ] (Some ("NotoSansThaana-Regular.ttf", "dv-udhr.txt"))
          ("ޤަޢުމުތަކުގައި ޞުލްޙަވެރިކަން ހެޔޮބުއްދިއަށް ސެޕްޓެމްބަރ ޚިލާފުނުވާ ތިމާއާމެދު ޠަބީޢަތް، ލިބިދެނީ، "
           + "ކުރެވޭނަމަ، ޚިޔާލުފާޅު ބޭރުކޮށްގެ ރަސްމީ ދީބާޖާ އެފަދަ ވީހިނދު؛ ގުޅޭގޮތުން ނުފޫޒެއްނެތި، މަޖުބޫރު "
           + "ޤާނޫނު ނުޖެހޭ ސިޓީގެ ކަހަލަ ޝަޚްސް ވަޒިފާ ބޮޑު ފޯރާ ވޯޓު އިޤްތިޞާދީ، ކަމޭހިތެވި އުޞޫލުތަކާ ފެށިގެން "
           + "މަޙްދޫދު އަސާސީން އެކަނޑައެޅި")
      writing "Oriya" Scripts.Oriya "Orya" [ "ory2"; "orya"; "ory3" ] None ""
      writing "Balinese" Scripts.Balinese "Bali" [ "bali" ] None ""
      writing "Sundanese" Scripts.Sundanese "Sund" [ "sund" ] None ""
      writing "Cham" Scripts.Cham "Cham" [ "cham" ] None ""
      writing "Meetei Mayek" Scripts.MeeteiMayek "Mtei" [ "mtei" ] None ""
      writing "Mongolian" Scripts.Mongolian "Mong" [ "mong" ] None ""
      writing "Newa" Scripts.Newa "Newa" [ "newa" ] None "" ]
