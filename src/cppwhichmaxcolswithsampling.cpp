#include <Rcpp.h>
#include <vector>
using namespace Rcpp;
//' Output row indices of column maxima, sample to tie-break
//' @param m A numeric matrix.
//' @returns An integer vector.
//' @keywords internal
//' @noRd
//[[Rcpp::export]]
std::vector<int> cppwhichmaxcolswithsampling(NumericMatrix m){
    int nrow=m.nrow(),ncol=m.ncol();
    std::vector<int>indiceslargest;
    std::vector<int>indicesequal;
    IntegerVector sugarindicesequal;
    IntegerVector sugarindexlargest;
    std::vector<int>indexlargestvec;
    for(int j=0;j<ncol;j++){
        double largest=m(0,j);
        int indexlargest=0;
        indicesequal.clear();
        indicesequal.push_back(indexlargest);
        for(int i=1;i<nrow;i++){
            if(m(i,j)>largest){
                largest=m(i,j);
                indexlargest=i;
                indicesequal.clear();
                indicesequal.push_back(indexlargest);
            }else if(m(i,j)==largest){
                indicesequal.push_back(i);
            }
        }
        int length=indicesequal.size();
        if(length>1){
            sugarindicesequal=wrap(indicesequal);
            sugarindexlargest=sample(sugarindicesequal,1);
            indexlargestvec=
                as<std::vector<int>>(sugarindexlargest);
            indiceslargest.push_back(indexlargestvec[0]);
        }else if(length==1){
            indiceslargest.push_back(indexlargest);
        }
    }
    for(int k=0;k<ncol;k++){
        indiceslargest[k]+=1;
    }
    return indiceslargest;
}
